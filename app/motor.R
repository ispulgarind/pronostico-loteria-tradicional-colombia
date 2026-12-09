# =============================================================================
# app/R/motor.R
# Motor de cálculo de la app. Las funciones sim_sarima, sim_ets, sim_snaive e
# interp_tr son COPIA de funciones/validacion.R (la app debe ser autocontenida
# para poder desplegarse). Si cambia una allí, cámbiela también aquí.
# Convención: ventas en millones de pesos corrientes.
# =============================================================================

H_MAX <- 6

# --- Copia de funciones/validacion.R ------------------------------------------

sim_sarima <- function(P, idx, T, M, bootstrap = FALSE, ytr = NULL) {
  fut <- (T + 1):(T + H_MAX)
  f1  <- P$fechas[idx[1]]
  ys  <- P$y_sarima[idx]
  if (isTRUE(P$interp_sarima) && !is.null(ytr)) {
    rellenar <- is.na(ys) & P$excl[idx]
    ys[rellenar] <- ytr[rellenar]
  }
  w <- ts(BoxCox(ys, P$lambda) * P$escala,
          start = c(year(f1), month(f1)), frequency = 12)

  Xtr <- P$X[idx, , drop = FALSE]
  usa <- colSums(abs(Xtr[!is.na(w), , drop = FALSE])) > 0
  Xtr  <- Xtr[, usa, drop = FALSE]
  Xfut <- P$X[fut, usa, drop = FALSE]

  fit <- tryCatch(
    Arima(w, order = P$orden, seasonal = P$estacional, xreg = Xtr, method = "ML"),
    error = function(e)
      Arima(w, order = P$orden, seasonal = P$estacional, xreg = Xtr, method = "CSS-ML")
  )

  sims <- vapply(seq_len(M), function(i)
    as.numeric(simulate(fit, nsim = H_MAX, xreg = Xfut, future = TRUE,
                        bootstrap = bootstrap)), numeric(H_MAX))

  cf <- coef(fit)
  list(paths = InvBoxCox(sims / P$escala, P$lambda),
       par   = cf[intersect(names(cf), c("ma1", "sar1", "sma1", "sorteos"))])
}

sim_ets <- function(ytr, f1, M, bootstrap = FALSE) {
  yy  <- ts(ytr + 1, start = c(year(f1), month(f1)), frequency = 12)
  fit <- ets(yy, model = "ZZZ", ic = "aicc")
  sims <- vapply(seq_len(M), function(i)
    as.numeric(simulate(fit, nsim = H_MAX, future = TRUE, bootstrap = bootstrap)),
    numeric(H_MAX))
  list(paths = sims - 1, spec = fit$method)
}

# (La app ya no usa sim_snaive: el intervalo del ingenuo sale de ingenuo_acumulado(),
#  más abajo, igual que en el informe. Se deja por coincidir con funciones/validacion.R.)
sim_snaive <- function(ytr, M) {
  n    <- length(ytr)
  base <- ytr[n + seq_len(H_MAX) - 12]
  d12  <- ytr[13:n] - ytr[1:(n - 12)]
  s    <- sqrt(mean(d12^2))
  list(paths = base + matrix(rnorm(H_MAX * M, 0, s), H_MAX, M),
       base = base, sigma = s)
}

interp_tr <- function(y_tr, f1) {
  if (!anyNA(y_tr)) return(y_tr)
  as.numeric(na.interp(ts(y_tr, start = c(year(f1), month(f1)), frequency = 12)))
}

# --- Lo propio de la app ------------------------------------------------------

# Lee los CSV de app/datos y arma el objeto P que esperan las funciones de arriba.
cargar_datos_app <- function(dir = "datos") {
  serie <- read.csv(file.path(dir, "serie_app.csv"), stringsAsFactors = FALSE)
  reg   <- read.csv(file.path(dir, "regresores_app.csv"), stringsAsFactors = FALSE)
  serie$fecha <- as.Date(serie$fecha)
  reg$fecha   <- as.Date(reg$fecha)
  N <- nrow(serie)
  stopifnot(nrow(reg) >= N + H_MAX, all(reg$fecha[1:N] == serie$fecha))

  X     <- as.matrix(reg[, setdiff(names(reg), "fecha"), drop = FALSE])
  y_all <- c(serie$ventas_mill, rep(NA_real_, nrow(reg) - N))
  y_sar <- y_all
  y_sar[reg$fecha == as.Date("2020-04-01")] <- NA     # abril de 2020: dato faltante

  P <- list(fechas = reg$fecha, y_ref = y_all, y_sarima = y_sar, X = X,
            lambda = 0, escala = 1,
            orden = c(0, 1, 1), estacional = c(1, 1, 1),     # M6: SARIMA(0,1,1)(1,1,1)[12]
            excl = rep(FALSE, nrow(reg)), interp_sarima = FALSE)
  list(P = P, y_all = y_all, N = N, fechas = reg$fecha)
}

# Ingenuo estacional del acumulado a h meses con el mismo intervalo del informe:
# gaussiano, con la desviación estándar de los errores del ingenuo SOBRE EL ACUMULADO
# en el entrenamiento, S_h(t) - S_h(t-12), sin los que tocan marzo a agosto de 2020.
# Los errores se calculan sobre el acumulado y no se suman mes a mes, porque las
# diferencias estacionales de meses consecutivos están correlacionadas.
# y: ventas con abril de 2020 = 0; fechas: Date del mismo largo; T: mes de corte.
ingenuo_acumulado <- function(y, fechas, T, h) {
  yT    <- y[1:T]
  fT    <- fechas[1:T]
  afect <- fT >= as.Date("2020-03-01") & fT <= as.Date("2020-08-01")
  S <- as.numeric(stats::filter(yT, rep(1, h), sides = 1))
  A <- as.numeric(stats::filter(as.numeric(afect), rep(1, h), sides = 1)) > 0
  t <- (h + 12):T
  e <- S[t] - S[t - 12]
  ok <- !is.na(e) & !(A[t] | A[t - 12])
  s  <- sd(e[ok])
  punto <- sum(yT[(T - 12 + 1):(T - 12 + h)])      # lo vendido en los mismos h meses del año anterior
  list(punto = punto, s = s, n_err = sum(ok),
       l95 = punto + qnorm(0.025) * s, l80 = punto + qnorm(0.10) * s,
       u80 = punto + qnorm(0.90) * s,  u95 = punto + qnorm(0.975) * s)
}

# Simula el SARIMA y el ETS con los datos hasta el mes T (índice del mes de corte).
# Una sola simulación de 6 meses sirve para los horizontes de 3 y de 6.
simular_modelos <- function(T, P, M = 1000, paso = function(v, d) NULL) {
  idx <- seq_len(T)
  f1  <- P$fechas[1]
  set.seed(2026 + T)
  ytr <- interp_tr(P$y_ref[idx], f1)

  paso(0.10, "SARIMA con sorteos (ajuste y simulación)...")
  s <- sim_sarima(P, idx, T, M)
  paso(0.55, "ETS (selección por AICc y simulación)...")
  e <- sim_ets(ytr, f1, M)
  paso(0.95, "Terminando...")

  list(T = T, fecha_corte = P$fechas[T],
       paths = list(sarima = s$paths, ets = e$paths),
       ets_spec = e$spec)
}

# Acumulado a h meses: punto e intervalos al 80 y 95 % para cada método.
# SARIMA y ETS: por simulación. Ingenuo: intervalo gaussiano del informe.
resumir_acumulado <- function(sim, h, y_all, N, fechas) {
  filas <- lapply(names(sim$paths), function(m) {
    tr <- sim$paths[[m]][1:h, , drop = FALSE]
    ok <- colSums(!is.finite(tr)) == 0              # descarta trayectorias con NaN/Inf
    A  <- colSums(tr[, ok, drop = FALSE])
    qs <- quantile(A, c(0.025, 0.10, 0.90, 0.975), names = FALSE)
    data.frame(modelo = m, punto = mean(A), l95 = qs[1], l80 = qs[2],
               u80 = qs[3], u95 = qs[4], n_sim = sum(ok))
  })
  T   <- sim$T
  ing <- ingenuo_acumulado(y_all, fechas, T, h)
  fila_ing <- data.frame(modelo = "snaive", punto = ing$punto, l95 = ing$l95, l80 = ing$l80,
                         u80 = ing$u80, u95 = ing$u95, n_sim = NA_integer_)
  obs <- if (T + h <= N) sum(y_all[(T + 1):(T + h)]) else NA_real_
  list(tabla = rbind(do.call(rbind, filas), fila_ing), obs = obs,
       ing = list(s = ing$s, n_err = ing$n_err))
}
