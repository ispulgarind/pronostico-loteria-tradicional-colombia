# app/R/motor.R
# Motor de cálculo de la app. Las funciones sim_sarima, sim_ets, sim_snaive e
# interp_tr 
# Convención: ventas en millones de pesos corrientes.

H_MAX <- 6

# Copia validacion.R 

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

# Lo propio de la app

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

# Simula los tres modelos con los datos hasta el mes T (índice del mes de corte).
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
  paso(0.95, "Ingenuo estacional...")
  n <- sim_snaive(ytr, M)

  list(T = T, fecha_corte = P$fechas[T],
       paths = list(sarima = s$paths, ets = e$paths, snaive = n$paths),
       base_sn = n$base, ets_spec = e$spec)
}

# Acumulado a h meses: punto e intervalos al 80 y 95 % para cada método.
resumir_acumulado <- function(sim, h, y_all, N) {
  filas <- lapply(names(sim$paths), function(m) {
    tr <- sim$paths[[m]][1:h, , drop = FALSE]
    ok <- colSums(!is.finite(tr)) == 0              # descarta trayectorias con NaN/Inf
    A  <- colSums(tr[, ok, drop = FALSE])
    qs <- quantile(A, c(0.025, 0.10, 0.90, 0.975), names = FALSE)
    punto <- if (m == "snaive") sum(sim$base_sn[1:h]) else mean(A)
    data.frame(modelo = m, punto = punto, l95 = qs[1], l80 = qs[2],
               u80 = qs[3], u95 = qs[4], n_sim = sum(ok))
  })
  T <- sim$T
  obs <- if (T + h <= N) sum(y_all[(T + 1):(T + h)]) else NA_real_
  list(tabla = do.call(rbind, filas), obs = obs)
}
