# Intervalo de confianza al 95 % para lambda (verosimilitud perfilada)
# La rejilla va redondeada a 2 decimales para que el 0 sea exactamente 0
ic_lambda <- function(y, g = round(seq(-1.5, 1.5, 0.05), 2)) {
  y <- ts(y, frequency = 12); n <- length(y); t <- seq_len(n); m <- factor(cycle(y))
  ll <- sapply(g, function(l) {
    z <- if (abs(l) < 1e-8) log(y) else (y^l - 1) / l
    -n / 2 * log(sum(resid(lm(z ~ t + m))^2) / n) + (l - 1) * sum(log(y))
  })
  ok <- g[ll >= max(ll) - qchisq(0.95, 1) / 2]
  c(lambda = g[which.max(ll)], inf = min(ok), sup = max(ok))
}

# Criterio de la Clase 16
aplicar_criterio <- function(lambda_hat, inf, sup) {
  if (inf <= 1   && sup >= 1)   return(1)    # sin transformación
  if (inf <= 0.5 && sup >= 0.5) return(0.5)  # raíz cuadrada
  if (inf <= 0   && sup >= 0)   return(0)    # logaritmo
  lambda_hat                                  # Box-Cox con lambda estimado
}

# Intervalo para lambda con el SARIMA
ic_lambda_sarima <- function(y, xreg, orden = c(0, 1, 1), estacional = c(0, 1, 1),
                             g = round(seq(-1.5, 1.5, 0.05), 2)) {
  y <- stats::ts(as.numeric(y), frequency = 12)
  usados <- seq_along(y) > orden[2] + 12 * estacional[2] & !is.na(y)
  media_geo <- exp(mean(log(y[usados])))
  ll <- sapply(g, function(l) {
    z <- if (abs(l) < 1e-8) log(y) else (y^l - 1) / l
    z <- z / media_geo^(l - 1)
    f <- forecast::Arima(z, order = orden, seasonal = estacional,
                         xreg = xreg, method = "ML")
    f$loglik
  })
  ok <- g[ll >= max(ll) - qchisq(0.95, 1) / 2]
  list(
    intervalo = c(lambda = g[which.max(ll)], inf = min(ok), sup = max(ok)),
    perfil = data.frame(lambda = g, logver = ll - max(ll))
  )
}