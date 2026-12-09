# funciones/validacion.R
# Validación de origen móvil del acumulado a h = 3 y h = 6 meses:
#   SARIMA(0,1,1)(1,1,1)[12] con sorteos y pulsos de 2020 (M6)
#   frente a ingenuo estacional y ETS seleccionado por AICc.
# Incluye: métricas (MASE, RMSE, MAPE), cobertura empírica al 80 y 95 %,
# Diebold-Mariano unilateral corregida por horizonte (Harvey et al., 1997),
# fragilidad de la prueba y escenarios de sensibilidad.
#
# Requiere: forecast, dplyr, lubridate, ggplot2
# Convención: las ventas están en millones de pesos corrientes.

library(forecast)
library(dplyr)
library(lubridate)
library(ggplot2)

HORIZONTES <- c(3, 6)
H_MAX      <- max(HORIZONTES)

# 1. Piezas del SARIMA: pesos psi y simulación exacta de trayectorias

polymul <- function(a, b) {
  r <- numeric(length(a) + length(b) - 1)
  for (i in seq_along(a)) {
    pos <- i:(i + length(b) - 1)
    r[pos] <- r[pos] + a[i] * b
  }
  r
}

# Pesos psi_0, ..., psi_{h-1} del proceso integrado (Proposición 2 y 3).
# phi y theta de fit$model ya traen los polinomios estacionales expandidos;
# Delta trae los coeficientes de la diferenciación: (1 - sum Delta_i B^i).
psi_sarima <- function(fit, h) {
  m  <- fit$model
  ar <- c(1, -m$phi)
  if (length(m$Delta) > 0) ar <- polymul(ar, c(1, -m$Delta))
  psi <- if (h > 1) ARMAtoMA(ar = -ar[-1], ma = m$theta, lag.max = h - 1) else numeric(0)
  c(1, psi)
}

# Matriz triangular inferior: fila i = error a i pasos en función de las
# innovaciones eps_{T+1}, ..., eps_{T+h}.
matriz_psi <- function(psi) {
  h <- length(psi)
  P <- matrix(0, h, h)
  for (i in seq_len(h)) for (k in seq_len(i)) P[i, k] <- psi[i - k + 1]
  P
}

# Trayectorias futuras del SARIMA en la escala original (matriz H_MAX x M).
# Se simulan los errores como Psi %*% eps (innovaciones normales o remuestreadas
# de los residuos centrados). Los parámetros se toman como verdaderos.
# Se verifica que la desviación implícita coincida con el error estándar de
# predict(); si no coincide, se cae a simulate() con una advertencia.
sim_sarima <- function(P, idx, T, M, bootstrap = FALSE, ytr = NULL) {
  fut <- (T + 1):(T + H_MAX)
  f1  <- P$fechas[idx[1]]
  ys  <- P$y_sarima[idx]
  # modo "interpolar": los meses excluidos entran al SARIMA con el valor
  # interpolado solo con el entrenamiento del origen (abril de 2020 sigue NA)
  if (isTRUE(P$interp_sarima) && !is.null(ytr)) {
    rellenar <- is.na(ys) & P$excl[idx]
    ys[rellenar] <- ytr[rellenar]
  }
  w <- ts(BoxCox(ys, P$lambda) * P$escala,
          start = c(year(f1), month(f1)), frequency = 12)
  
  Xtr <- P$X[idx, , drop = FALSE]
  # un regresor sin información en las filas observadas no se puede estimar
  usa <- colSums(abs(Xtr[!is.na(w), , drop = FALSE])) > 0
  Xtr  <- Xtr[, usa, drop = FALSE]
  Xfut <- P$X[fut, usa, drop = FALSE]
  
  fit <- tryCatch(
    Arima(w, order = P$orden, seasonal = P$estacional, xreg = Xtr, method = "ML"),
    error = function(e)
      Arima(w, order = P$orden, seasonal = P$estacional, xreg = Xtr, method = "CSS-ML")
  )
  
  pr  <- predict(fit, n.ahead = H_MAX, newxreg = Xfut)
  mu  <- as.numeric(pr$pred)
  Psi <- matriz_psi(psi_sarima(fit, H_MAX))
  se_propio <- sqrt(fit$sigma2) * sqrt(rowSums(Psi^2))
  coincide  <- isTRUE(all.equal(se_propio, as.numeric(pr$se), tolerance = 1e-4))
  
  if (coincide) {
    eps <- if (bootstrap) {
      r <- as.numeric(residuals(fit))
      r <- tail(r, -13)                      # sin los primeros d + D*m residuos
      r <- r[!is.na(r)]
      r <- r - mean(r)
      matrix(sample(r, H_MAX * M, replace = TRUE), H_MAX, M)
    } else {
      matrix(rnorm(H_MAX * M, 0, sqrt(fit$sigma2)), H_MAX, M)
    }
    sims <- mu + Psi %*% eps
  } else {
    warning("psi_sarima no reproduce predict()$se en T = ", T,
            ": se usa simulate() (más lento).")
    sims <- vapply(seq_len(M), function(i)
      as.numeric(simulate(fit, nsim = H_MAX, xreg = Xfut, future = TRUE,
                          bootstrap = bootstrap)), numeric(H_MAX))
  }
  
  cf <- coef(fit)
  list(paths = InvBoxCox(sims / P$escala, P$lambda),
       par   = cf[intersect(names(cf), c("ma1", "sar1", "sma1", "sorteos", "tendencia"))])
}

# 2. Referentes

# ETS sobre la serie + 1 millón de pesos (positividad; conserva el cero de abril
# de 2020). El millón se resta de cada trayectoria antes de acumular.
sim_ets <- function(ytr, f1, M, bootstrap = FALSE) {
  yy  <- ts(ytr + 1, start = c(year(f1), month(f1)), frequency = 12)
  fit <- ets(yy, model = "ZZZ", ic = "aicc")
  sims <- vapply(seq_len(M), function(i)
    as.numeric(simulate(fit, nsim = H_MAX, future = TRUE, bootstrap = bootstrap)),
    numeric(H_MAX))
  list(paths = sims - 1, spec = fit$method)
}

# Ingenuo estacional: y_{T+j} = y_{T+j-12} + eps, con eps normal de varianza
# igual al promedio de las diferencias estacionales al cuadrado del entrenamiento.
# Como h <= 6 < 12, los errores de los h meses son independientes.
sim_snaive <- function(ytr, M) {
  n    <- length(ytr)
  base <- ytr[n + seq_len(H_MAX) - 12]
  d12  <- ytr[13:n] - ytr[1:(n - 12)]
  s    <- sqrt(mean(d12^2))
  list(paths = base + matrix(rnorm(H_MAX * M, 0, s), H_MAX, M),
       base = base, sigma = s)
}

# Escalador del MASE para el acumulado: error absoluto medio del ingenuo
# estacional del acumulado dentro del entrenamiento (solo datos hasta T).
escalador_mase <- function(ytr, h, m = 12) {
  n <- length(ytr)
  S <- as.numeric(stats::filter(ytr, rep(1, h), sides = 1))   # S_h(t)
  mean(abs(S[(h + m):n] - S[h:(n - m)]))
}

# Interpolación estacional solo con el entrenamiento del origen (sin mirar al futuro).
interp_tr <- function(y_tr, f1) {
  if (!anyNA(y_tr)) return(y_tr)
  as.numeric(na.interp(ts(y_tr, start = c(year(f1), month(f1)), frequency = 12)))
}

# 3. Escenarios y validación de origen móvil

# datos: data.frame(fecha = Date, y0) con abril de 2020 = 0 (valor observado).
# X: matriz de regresores de TODOS los meses (sorteos y pulsos), conocida a futuro.
# W         : ancho de ventana deslizante (NULL = ventana creciente).
# excluir   : fechas (Date) que se tratan como ausentes en el entrenamiento; los
#             pares (origen, h) cuyo acumulado las contiene salen de la evaluación.
# N         : truncar la serie en los primeros N meses.
# deflactar : list(ipc = vector alineado con datos, base = valor del IPC base).
# dummies_mensuales: agrega al SARIMA 11 indicadoras de mes (enero es la base),
#             para la estacionalidad determinística (se usa con D = 0).
# drift     : agrega una tendencia lineal t como regresor; con d = 1 equivale a la
#             constante (drift) de Arima(include.drift = TRUE).
preparar_escenario <- function(nombre, datos, X, W = NULL, excluir = NULL, N = NULL,
                               deflactar = NULL, lambda = 0,
                               orden = c(0, 1, 1), estacional = c(1, 1, 1), R = 25,
                               excluir_sarima = c("ausente", "pulso", "interpolar"),
                               dummies_mensuales = FALSE, drift = FALSE) {
  excluir_sarima <- match.arg(excluir_sarima)
  N      <- if (is.null(N)) nrow(datos) else N
  fechas <- datos$fecha[1:N]
  y      <- datos$y0[1:N]
  if (!is.null(deflactar)) y <- y * deflactar$base / deflactar$ipc[1:N]
  excl <- if (is.null(excluir)) rep(FALSE, N) else fechas %in% excluir
  
  y_ref <- y;     y_ref[excl] <- NA                       # ETS, ingenuo y escalador
  y_sar <- y_ref
  Xs <- X[1:N, , drop = FALSE]
  # "ausente": el mes excluido entra como NA al SARIMA (como abril de 2020).
  # "pulso": el mes se conserva y se neutraliza con un regresor indicador propio,
  #   igual que los pulsos de 2020. Se usa cuando el mes excluido queda al final
  #   del entrenamiento (un NA en la última observación puede dejar degenerado
  #   el ajuste). El indicador solo se estima en los orígenes que ya incluyen el mes.
  if (excluir_sarima == "pulso" && any(excl)) {
    y_sar[excl] <- y[excl]
    Xp <- matrix(vapply(which(excl), function(i) as.numeric(seq_len(N) == i), numeric(N)),
                 nrow = N)
    colnames(Xp) <- paste0("pulso_excl_", format(fechas[excl], "%Y_%m"))
    Xs <- cbind(Xs, Xp)
  }
  if (dummies_mensuales) {
    Dm <- vapply(2:12, function(m) as.numeric(month(fechas) == m), numeric(N))
    colnames(Dm) <- paste0("mes", sprintf("%02d", 2:12))
    Xs <- cbind(Xs, Dm)
  }
  if (drift) Xs <- cbind(Xs, tendencia = seq_len(N))
  # "interpolar": el mes excluido se rellena en cada origen con la interpolación
  #   estacional del entrenamiento (ver sim_sarima). No agrega regresores ni deja
  #   NA al final de la serie: el SARIMA conserva la estructura del escenario base.
  y_sar[fechas == as.Date("2020-04-01")] <- NA   # SARIMA (log)
  
  list(nombre = nombre, N = N, fechas = fechas, y_eval = y, y_ref = y_ref,
       y_sarima = y_sar, excl = excl, X = Xs, W = W,
       interp_sarima = (excluir_sarima == "interpolar"),
       lambda = lambda, escala = if (lambda == 0) 1 else 1000,
       orden = orden, estacional = estacional, R = R,
       T1 = N - (R + H_MAX - 1))      # R orígenes y H_MAX meses al final
}

correr_validacion <- function(P, M = 5000, bootstrap = FALSE, semilla = 2026,
                              modelos = c("sarima", "ets", "snaive"), verbose = TRUE) {
  origenes <- P$T1 + seq_len(P$R) - 1
  filas <- list(); specs <- list(); pars <- list()
  
  for (k in seq_along(origenes)) {
    T   <- origenes[k]
    idx <- if (is.null(P$W)) seq_len(T) else seq(T - P$W + 1, T)
    stopifnot(max(idx) == T)                 # nada posterior al origen entra al ajuste
    if (verbose) message(sprintf("[%s] origen %d de %d (T = %d, %s)",
                                 P$nombre, k, length(origenes), T,
                                 format(P$fechas[T], "%Y-%m")))
    set.seed(semilla + T)
    f1  <- P$fechas[idx[1]]
    ytr <- interp_tr(P$y_ref[idx], f1)
    
    tr <- tryCatch({
      out <- list()
      if ("sarima" %in% modelos) {
        s <- sim_sarima(P, idx, T, M, bootstrap, ytr = ytr)
        out$sarima <- s$paths
        pars[[k]]  <- data.frame(origen = T, t(s$par))
      }
      if ("ets" %in% modelos) {
        e <- sim_ets(ytr, f1, M, bootstrap)
        out$ets <- e$paths
        specs[[k]] <- data.frame(origen = T, spec = e$spec)
      }
      if ("snaive" %in% modelos) {
        n <- sim_snaive(ytr, M)
        out$snaive <- n$paths
        base_sn <- n$base
      }
      out
    }, error = function(e)
      stop(sprintf("Falló el origen T = %d (%s): %s", T, P$nombre, conditionMessage(e))))
    
    for (h in HORIZONTES) {
      real   <- sum(P$y_eval[(T + 1):(T + h)])
      valido <- !any(P$excl[(T + 1):(T + h)])
      q      <- escalador_mase(ytr, h)
      for (mod in names(tr)) {
        # trayectorias con NaN/Inf (p. ej. ETS multiplicativo que diverge o
        # transformación inversa fuera de dominio) se descartan y se cuentan
        buenas <- colSums(!is.finite(tr[[mod]][1:h, , drop = FALSE])) == 0
        n_sim  <- sum(buenas)
        if (n_sim < 0.5 * M)
          stop(sprintf("Menos de la mitad de las trayectorias son finitas (%d de %d): modelo %s, h = %d",
                       n_sim, M, mod, h))
        if (n_sim < M)
          message(sprintf("  aviso [%s] T = %d, %s, h = %d: %d trayectorias no finitas descartadas",
                          P$nombre, T, mod, h, M - n_sim))
        A    <- colSums(tr[[mod]][1:h, buenas, drop = FALSE])
        pron <- if (mod == "snaive") sum(base_sn[1:h]) else mean(A)
        qs   <- quantile(A, c(0.025, 0.10, 0.90, 0.975), names = FALSE)
        filas[[length(filas) + 1]] <- data.frame(
          escenario = P$nombre, origen = T, fecha_origen = P$fechas[T], h = h,
          modelo = mod, real = real, pron = pron,
          l95 = qs[1], l80 = qs[2], u80 = qs[3], u95 = qs[4],
          q = q, valido = valido, n_sim = n_sim)
      }
    }
  }
  list(res = bind_rows(filas), ets_spec = bind_rows(specs), parametros = bind_rows(pars),
       T1 = P$T1, R = P$R)
}

# Corre varios escenarios; cada uno es una lista de argumentos de preparar_escenario.
correr_escenarios <- function(escenarios, datos, X, M, ...) {
  setNames(lapply(names(escenarios), function(nm) {
    P <- do.call(preparar_escenario,
                 c(list(nombre = nm, datos = datos, X = X), escenarios[[nm]]))
    tryCatch(correr_validacion(P, M = M, ...),
             error = function(e) {
               message(sprintf("*** Escenario '%s' fallido: %s", nm, conditionMessage(e)))
               list(error = conditionMessage(e))
             })
  }), names(escenarios))
}

escenario_fallido <- function(x) !is.null(x$error)

# 4. Métricas y cobertura

tabla_metricas <- function(res) {
  res |>
    filter(valido) |>
    group_by(modelo, h) |>
    summarise(R = n(),
              MASE = mean(abs(real - pron) / q),
              RMSE = sqrt(mean((real - pron)^2)),
              MAPE = 100 * mean(abs(real - pron) / real),
              .groups = "drop") |>
    arrange(h, match(modelo, c("sarima", "ets", "snaive")))
}

# Cobertura empírica con intervalo exacto (Clopper-Pearson). Los acumulados de
# orígenes consecutivos se traslapan: el intervalo es solo orientativo.
tabla_cobertura <- function(res) {
  res |>
    filter(valido) |>
    group_by(modelo, h) |>
    summarise(R = n(),
              k80 = sum(real >= l80 & real <= u80),
              k95 = sum(real >= l95 & real <= u95), .groups = "drop") |>
    rowwise() |>
    mutate(cob80 = k80 / R, cob95 = k95 / R,
           lo80 = binom.test(k80, R)$conf.int[1], hi80 = binom.test(k80, R)$conf.int[2],
           lo95 = binom.test(k95, R)$conf.int[1], hi95 = binom.test(k95, R)$conf.int[2]) |>
    ungroup() |>
    arrange(h, match(modelo, c("sarima", "ets", "snaive")))
}

# 5. Diebold y Mariano (pérdida absoluta, alternativa: menor pérdida del SARIMA)

# Diferencias de pérdida d_T = |e_SARIMA| - |e_ref|, ordenadas por origen.
diferencias_perdida <- function(res, hh, ref) {
  tomar <- function(m) {
    x <- res[res$modelo == m & res$h == hh, ]
    x[order(x$origen), ]
  }
  s <- tomar("sarima"); r <- tomar(ref)
  stopifnot(identical(s$origen, r$origen))
  a_s <- abs(s$real - s$pron); a_r <- abs(r$real - r$pron)
  ok  <- s$valido
  d   <- a_s - a_r; d[!ok] <- NA
  list(origen = s$origen, d = d, a_s = a_s, a_r = a_r, q = s$q, ok = ok,
       e_s = s$real - s$pron, e_r = r$real - r$pron)
}

# DM* de Harvey, Leybourne y Newbold (1997) contra t con R - 1 g.l. (cola izquierda).
# Acepta NA en d (orígenes retirados): las autocovarianzas usan pares completos.
dm_hln <- function(d, h) {
  ok <- !is.na(d); R <- sum(ok)
  if (R < h + 2) return(list(stat = NA_real_, p = NA_real_, R = R))
  dbar <- mean(d[ok]); n <- length(d)
  g <- function(k) {
    a <- d[1:(n - k)] - dbar; b <- d[(1 + k):n] - dbar
    sum(a * b, na.rm = TRUE) / R
  }
  V <- (g(0) + 2 * sum(vapply(seq_len(h - 1), g, numeric(1)))) / R
  if (!is.finite(V) || V <= 0) return(list(stat = NA_real_, p = NA_real_, R = R))
  DM   <- dbar / sqrt(V)
  corr <- sqrt((R + 1 - 2 * h + h * (h - 1) / R) / R)
  DMs  <- corr * DM
  list(stat = DMs, p = pt(DMs, df = R - 1), R = R)
}

# Regla de la pregunta: el SARIMA mejora al referente en un horizonte si su MASE es
# menor Y la DM unilateral corregida rechaza al 5 %.
tabla_dm <- function(res, referentes = c("snaive", "ets"), alfa = 0.05) {
  filas <- list()
  for (hh in HORIZONTES) for (r in referentes) {
    z  <- diferencias_perdida(res, hh, r)
    ok <- z$ok
    ms <- mean((z$a_s / z$q)[ok]); mr <- mean((z$a_r / z$q)[ok])
    dm <- dm_hln(z$d, hh)
    filas[[length(filas) + 1]] <- data.frame(
      h = hh, referente = r, R = dm$R,
      MASE_sarima = ms, MASE_ref = mr, razon_MASE = ms / mr,
      DM = dm$stat, p = dm$p,
      mejora = isTRUE(ms < mr) && isTRUE(dm$p < alfa))
  }
  do.call(rbind, filas)
}

# Comprueba la DM propia contra forecast::dm.test (power = 1 = pérdida absoluta).
chequeo_dm <- function(res) {
  filas <- list()
  for (hh in HORIZONTES) for (r in c("snaive", "ets")) {
    z <- diferencias_perdida(res, hh, r)
    ref <- tryCatch(forecast::dm.test(z$e_s, z$e_r, alternative = "less",
                                      h = hh, power = 1)$p.value,
                    error = function(e) NA_real_)
    filas[[length(filas) + 1]] <- data.frame(h = hh, referente = r,
                                             p_propia = dm_hln(z$d, hh)$p,
                                             p_forecast = ref)
  }
  do.call(rbind, filas)
}

# Fragilidad: se retiran los k orígenes donde el SARIMA más gana y se repite la prueba.
fragilidad_dm <- function(res, k = 3) {
  filas <- list()
  for (hh in HORIZONTES) for (r in c("snaive", "ets")) {
    z <- diferencias_perdida(res, hh, r)
    quitar <- order(z$d)[seq_len(k)]            # los NA quedan al final
    d2 <- z$d; d2[quitar] <- NA
    ok2 <- z$ok; ok2[quitar] <- FALSE
    filas[[length(filas) + 1]] <- data.frame(
      h = hh, referente = r, k = k,
      p_completo = dm_hln(z$d, hh)$p, p_sin_k = dm_hln(d2, hh)$p,
      razon_MASE_completo = mean((z$a_s / z$q)[z$ok]) / mean((z$a_r / z$q)[z$ok]),
      razon_MASE_sin_k = mean((z$a_s / z$q)[ok2]) / mean((z$a_r / z$q)[ok2]))
  }
  do.call(rbind, filas)
}

# 6. Sensibilidad

resumen_sensibilidad <- function(lista, base = "base") {
  lista <- lista[!vapply(lista, escenario_fallido, logical(1))]   # solo los que corrieron
  filas <- lapply(names(lista), function(nm) {
    res <- lista[[nm]]$res
    cob <- res[res$modelo == "sarima" & res$valido, ] |>
      group_by(h) |>
      summarise(cob95_sarima = mean(real >= l95 & real <= u95), .groups = "drop")
    cbind(escenario = nm, merge(tabla_dm(res), cob, by = "h"))
  })
  out <- do.call(rbind, filas)
  b <- out[out$escenario == base, c("h", "referente", "mejora")]
  names(b)[3] <- "mejora_base"
  out <- merge(out, b, by = c("h", "referente"))
  out$cambia <- out$mejora != out$mejora_base
  out[order(match(out$escenario, names(lista)), out$h, out$referente), ]
}

# 7. Gráficos

etiquetas_modelo <- c(sarima = "SARIMA con sorteos", ets = "ETS (AICc)",
                      snaive = "Ingenuo estacional")

grafico_acumulados <- function(res) {
  df <- res |>
    filter(valido) |>
    mutate(modelo = factor(etiquetas_modelo[modelo], levels = etiquetas_modelo),
           horizonte = factor(paste("h =", h, "meses"), levels = paste("h =", HORIZONTES, "meses")))
  ggplot(df, aes(fecha_origen)) +
    geom_ribbon(aes(ymin = l95, ymax = u95), fill = "purple", alpha = 0.12) +
    geom_ribbon(aes(ymin = l80, ymax = u80), fill = "purple", alpha = 0.20) +
    geom_line(aes(y = pron), color = "purple4") +
    geom_line(aes(y = real), color = "grey25") +
    geom_point(aes(y = real), size = 0.9, color = "grey25") +
    facet_grid(horizonte ~ modelo, scales = "free_y") +
    labs(x = "Origen del pronóstico (último mes usado en la estimación)",
         y = "Ventas acumuladas (millones de pesos corrientes)") +
    theme_minimal(base_size = 10)
}

grafico_error_origen <- function(res) {
  df <- res |>
    filter(valido) |>
    mutate(modelo = factor(etiquetas_modelo[modelo], levels = etiquetas_modelo),
           horizonte = factor(paste("h =", h, "meses"), levels = paste("h =", HORIZONTES, "meses")),
           error_esc = abs(real - pron) / q)
  ggplot(df, aes(fecha_origen, error_esc, color = modelo)) +
    geom_line() + geom_point(size = 0.9) +
    scale_color_manual(values = c("purple4", "plum3", "grey40")) +
    facet_wrap(~ horizonte, ncol = 1) +
    labs(x = "Origen del pronóstico", y = "Error absoluto escalado (|e| / q)", color = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom")
}

con_cache <- function(ruta, expr, valido = function(x) TRUE) {
  if (file.exists(ruta)) return(readRDS(ruta))
  r <- expr
  if (!valido(r)) return(r)          # un escenario fallido no se guarda en caché
  dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
  saveRDS(r, ruta)
  r
}

# 8. IPC para el escenario deflactado

# Lee un CSV con columnas anio, mes, ipc y lo alinea con `fechas`.
# Debe ser UNA serie continua (empalmada) en una sola base: de 2012 a 2018 el DANE
# publicó el IPC con base dic-2008 = 100 y desde 2019 con base dic-2018 = 100;
# pegar los dos tramos sin empalmar produce un salto en enero de 2019.
validar_ipc <- function(ruta, fechas) {
  ipc_df <- read.csv(ruta)
  stopifnot(all(c("anio", "mes", "ipc") %in% names(ipc_df)))
  ipc <- ipc_df$ipc[match(paste(year(fechas), month(fechas)),
                          paste(ipc_df$anio, ipc_df$mes))]
  if (anyNA(ipc))
    stop(sprintf("Faltan %d meses de IPC (el primero: %s).", sum(is.na(ipc)),
                 format(fechas[is.na(ipc)][1], "%Y-%m")))
  if (any(ipc <= 0)) stop("Hay valores de IPC no positivos.")
  va <- 100 * (ipc[-(1:12)] / ipc[seq_len(length(ipc) - 12)] - 1)   # variación anual
  fuera <- which(va < -1 | va > 25)
  if (length(fuera))
    warning("Variación anual del IPC fuera de [-1 %, 25 %] en: ",
            paste(format(fechas[fuera + 12], "%Y-%m"), collapse = ", "),
            ". Revisar empalme de bases o errores de digitación.")
  i <- which(fechas == as.Date("2018-12-01"))
  if (length(i) && abs(ipc[i] - 100) > 0.5)
    warning("El IPC de dic-2018 no es 100: la serie está en otra base. ",
            "No afecta la razón de MASE ni la DM, pero decláralo.")
  ipc
}
