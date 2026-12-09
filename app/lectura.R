# =============================================================================
# app/R/lectura.R
# Redacta la "lectura" del pronóstico a partir de los resultados de la
# validación (datos/validacion_base.rds). Sigue la regla definida de antemano
# en el proyecto: el SARIMA mejora a un referente en un horizonte si su MASE es
# menor y la prueba de Diebold y Mariano corregida rechaza al 5 %.
# =============================================================================

etiquetas_modelo <- c(sarima = "SARIMA con sorteos", ets = "ETS (AICc)",
                      snaive = "Ingenuo estacional")

fmt <- function(x, d = 0)
  formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")

fmt_p <- function(p)
  ifelse(is.na(p), "no calculable",
         ifelse(p < 0.0001, "< 0,0001", fmt(p, 4)))

# Caso del proyecto (sección 4, "Qué cambia según la respuesta") y método recomendado.
decision_horizonte <- function(val, h) {
  d  <- val$dm[val$dm$h == h, ]
  mi <- isTRUE(d$mejora[d$referente == "snaive"])
  me <- isTRUE(d$mejora[d$referente == "ets"])
  caso <- if (mi && me) "ambos" else if (mi) "solo_ing" else if (me) "solo_ets" else "ninguno"
  recomendado <- switch(caso, ambos = "sarima", solo_ing = "ets",
                        solo_ets = "snaive", ninguno = "snaive")
  list(caso = caso, recomendado = recomendado, dm = d)
}

redactar_lectura <- function(h, val, dec) {
  d   <- dec$dm
  ing <- d[d$referente == "snaive", ]
  ets <- d[d$referente == "ets", ]
  rec <- dec$recomendado

  titulo <- switch(dec$caso,
    ambos    = sprintf("A %d meses el SARIMA con sorteos mejora al ingenuo estacional y al ETS: se recomienda usar su pronóstico.", h),
    solo_ing = sprintf("A %d meses el SARIMA con sorteos mejora al ingenuo estacional pero no al ETS: se recomienda el pronóstico del ETS.", h),
    solo_ets = sprintf("A %d meses el SARIMA con sorteos mejora al ETS pero no al ingenuo estacional: se recomienda el ingenuo estacional, que es más simple.", h),
    ninguno  = sprintf("A %d meses el SARIMA con sorteos no mejora a ninguno de los dos referentes: no hay razón para cambiar de método. Se recomienda el ingenuo estacional como cifra de referencia (repetir lo vendido en los mismos meses del año anterior).", h))

  evidencia <- sprintf(
    "Evidencia de la validación de origen móvil (25 orígenes): frente al ingenuo estacional, MASE del SARIMA %s contra %s (razón %s, valor p %s); frente al ETS, MASE %s contra %s (razón %s, valor p %s). Según la regla definida de antemano, mejorar a un referente exige MASE menor y valor p menor que 0,05.",
    fmt(ing$MASE_sarima, 3), fmt(ing$MASE_ref, 3), fmt(ing$razon_MASE, 2), fmt_p(ing$p),
    fmt(ets$MASE_sarima, 3), fmt(ets$MASE_ref, 3), fmt(ets$razon_MASE, 2), fmt_p(ets$p))

  s  <- val$sens
  si <- s[s$h == h & s$referente == "snaive", ]
  se <- s[s$h == h & s$referente == "ets", ]
  robustez <- sprintf(
    "Robustez: en el análisis de sensibilidad (%d escenarios, incluido el base) el SARIMA mejoró al ingenuo estacional en %d y al ETS en %d.",
    nrow(si), sum(si$mejora), sum(se$mejora))

  ses <- val$sesgo[val$sesgo$modelo == rec & val$sesgo$h == h, ]
  nombre_rec <- tolower(etiquetas_modelo[[rec]])

  # Cobertura del método recomendado. Para el ingenuo, el intervalo es el del informe
  # (errores del acumulado), cuya cobertura se calcula aparte (val$cob_ing); la cobertura
  # de val$cobertura corresponde a otro intervalo del ingenuo y no se usa aquí.
  cob <- if (rec == "snaive") {
    if (!is.null(val$cob_ing)) val$cob_ing[val$cob_ing$h == h, ] else NULL
  } else {
    val$cobertura[val$cobertura$modelo == rec & val$cobertura$h == h, ]
  }
  sesgo_txt <- sprintf("en promedio %s en %s %%",
                       ifelse(ses$sesgo_pct >= 0, "subestimó el valor observado", "sobreestimó el valor observado"),
                       fmt(abs(ses$sesgo_pct), 1))
  calibracion <- if (!is.null(cob) && nrow(cob) == 1) {
    sprintf("Calibración del método recomendado (%s) en la validación: sus intervalos contuvieron el valor observado en el %s %% de los orígenes al 80 %% y en el %s %% al 95 %%; %s.",
            nombre_rec, fmt(100 * cob$cob80, 0), fmt(100 * cob$cob95, 0), sesgo_txt)
  } else {
    sprintf("Sesgo del método recomendado (%s) en la validación: %s.", nombre_rec, sesgo_txt)
  }

  extra <- if (rec == "snaive")
    "El ingenuo estacional repite las cifras en pesos corrientes y no incorpora la inflación: en la validación subestimó, en promedio, lo vendido, y sus intervalos no corrigen ese sesgo; conviene tenerlo presente al programar el gasto."
  else NULL

  cautelas <- if (rec == "snaive")
    "Con 25 orígenes la prueba tiene poca potencia: no rechazar la igualdad no es evidencia de que los métodos sean iguales. El intervalo del ingenuo supone errores normales y de varianza constante, supuestos que no se cumplen del todo; es una aproximación de la incertidumbre."
  else
    "Con 25 orígenes la prueba tiene poca potencia: no rechazar la igualdad no es evidencia de que los métodos sean iguales. Los intervalos suponen innovaciones normales y parámetros conocidos."

  list(titulo = titulo, cuerpo = c(evidencia, robustez, calibracion, extra, cautelas))
}
