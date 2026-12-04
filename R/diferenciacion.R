# DIFERENCIAR SERIE
diferenciar_serie <- function(datos, D = 1, d = 1, frecuencia = 12) {
  y <- datos$y
  if (D > 0) y <- diff(y, lag = frecuencia, differences = D)
  if (d > 0) y <- diff(y, differences = d)
  
  # Cada diferencia "gasta" las primeras observaciones
  perdidas <- length(datos$y) - length(y)
  
  resultado <- tibble::tibble(
    t = seq_along(y),
    fecha = datos$fecha[(perdidas + 1):length(datos$y)],
    y = y
  )
  attr(resultado, "frecuencia") <- attr(datos, "frecuencia")
  attr(resultado, "fuente") <- attr(datos, "fuente")
  attr(resultado, "unidad") <- paste(attr(datos, "unidad"), "diferenciada")
  resultado
}

crear_etapas <- function(datos) {
  list(
    "Original"                          = datos,
    "Estacional (D=1)"                  = diferenciar_serie(datos, D = 1, d = 0),
    "Estacional + ordinaria (D=1, d=1)" = diferenciar_serie(datos, D = 1, d = 1)
  )
}


# Panel completo: serie + ACF + PACF 
panel_serie_completo <- function(datos, titulo, m = 24) {
  grafico <- graficar_serie(datos, titulo)
  resultado_cor <- graficar_correlaciones(datos$y, m = m)
  panel_diagnostico(grafico, resultado_cor)
}

# Dickey-Fuller
prueba_df <- function(y, tipo, rezagos = 0, seleccion = "Fixed") {
  prueba <- urca::ur.df(y, type = tipo, lags = rezagos, selectlags = seleccion)
  tau <- c(none = "tau1", drift = "tau2", trend = "tau3")[[tipo]]
  list(
    estadistico = prueba@teststat[1, tau],
    critico     = prueba@cval[tau, "5pct"],
    rezagos     = prueba@lags
  )
}


# H0: hay raíz unitaria. Se rechaza H0 cuando el estadístico es MENOR
diagnostico_df <- function(y, tipo, max_rezagos = 12) {
  df  <- prueba_df(y, tipo, rezagos = 0)
  adf <- prueba_df(y, tipo, rezagos = max_rezagos, seleccion = "AIC")
  data.frame(
    tipo        = tipo,
    DF_tau      = df$estadistico,
    DF_crit     = df$critico,
    ADF_tau     = adf$estadistico,
    ADF_crit    = adf$critico,
    ADF_rezagos = adf$rezagos,
    DF_rechaza  = df$estadistico  < df$critico,
    ADF_rechaza = adf$estadistico < adf$critico
  )
}


# KPSS. H0: la serie es estacionaria
diagnostico_kpss <- function(y, tipo) {
  prueba <- urca::ur.kpss(y, type = tipo, lags = "short")
  data.frame(
    KPSS        = prueba@teststat[1],
    KPSS_crit   = prueba@cval[1, "5pct"],
    KPSS_rechaza = prueba@teststat[1] > prueba@cval[1, "5pct"]
  )
}

pruebas_estacionales <- function(y, max_rezagos = 12) {
  y <- stats::ts(as.numeric(y), frequency = 12)
  hegy <- uroot::hegy.test(y, deterministic = c(1, 1, 0),
                           lag.method = "AIC", maxlag = max_rezagos)
  ch <- uroot::ch.test(y, type = "trigonometric", pvalue = "RS")
  data.frame(
    Prueba = c("HEGY (frecuencia cero)", "HEGY (frecuencias estacionales)",
               "Canova-Hansen"),
    H0 = c("Raíz unitaria regular", "Raíces unitarias estacionales",
           "Estacionalidad estable"),
    Estadistico = c(hegy$statistics[["t_1"]], hegy$statistics[["F_2:12"]],
                    ch$statistics[["joint"]]),
    Valor_p = c(hegy$pvalues[["t_1"]], hegy$pvalues[["F_2:12"]],
                ch$pvalues[["joint"]])
  )
}


# Errores de la regresión diferenciados
errores_regresion <- function(w, xreg, D = 1, d = 0) {
  dif <- function(z) {
    z <- stats::ts(as.numeric(z), frequency = 12)
    if (D > 0) z <- diff(z, lag = 12, differences = D)
    if (d > 0) z <- diff(z, differences = d)
    as.numeric(z)
  }
  dw <- dif(w)
  dx <- apply(xreg, 2, dif)
  ok <- stats::complete.cases(dw, dx)
  activos <- colSums(abs(dx[ok, , drop = FALSE])) > 0
  b <- stats::coef(stats::lm(dw[ok] ~ dx[ok, activos]))
  e <- dw - b[1] - dx[, activos, drop = FALSE] %*% b[-1]
  as.numeric(e)
}
