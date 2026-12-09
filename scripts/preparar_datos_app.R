# scripts/preparar_datos_app.R
# Exporta lo que necesita la app Shiny, para que app/ sea autocontenida
# (shinyapps.io solo sube la carpeta app/, no el resto del proyecto).
#
# CÓMO USARLO: abra el proyecto en RStudio, renderice o corra los chunks de
# qmd/validacion.qmd hasta tener en la sesión los objetos que se verifican abajo
# y luego ejecute este script con Source (o línea por línea). Detecta sola la carpeta
# app/, tanto si R está en la raíz del proyecto como si está en qmd/.
#
# Genera:
#   app/datos/serie_app.csv             ventas mensuales observadas (millones de pesos)
#   app/datos/regresores_app.csv    sorteos y pulsos, de ene-2012 a 18 meses después
#                                       del último dato (el calendario es conocido)
#   app/datos/validacion_base.rds   resultados de la validación que alimentan la lectura

library(lubridate)
library(dplyr)

# 1. Verificar que la sesión tiene lo necesario 
necesarios <- c("datos", "X_full", "res", "dmt", "met", "cob", "rs")
faltan <- necesarios[!vapply(necesarios, exists, logical(1))]
if (length(faltan))
  stop("Faltan estos objetos en la sesión: ", paste(faltan, collapse = ", "),
       ". Corra primero los chunks de validacion.qmd (setup, datos, base y sensibilidad).")
stopifnot(exists("contar_sorteos"))

# Ubicar la carpeta app/ sin depender de dónde esté parado R:
# funciona si el directorio de trabajo es la raíz del proyecto o la carpeta qmd/.
# Ubicar la raíz del proyecto
DIR_PROYECTO <- if (dir.exists("datos")) {
  "."
} else if (dir.exists("../datos")) {
  ".."
} else {
  stop("No encuentro la carpeta datos/.")
}

dir_datos <- file.path(DIR_PROYECTO, "app", "datos")
dir.create(dir_datos, recursive = TRUE, showWarnings = FALSE)

cat("Se escribirá en:", normalizePath(dir_datos), "\n")

# 2. Serie observada 
# datos$y0 ya trae abril de 2020 = 0 (valor observado, sin sorteos)
serie_app <- data.frame(fecha = format(datos$fecha, "%Y-%m-%d"),
                        ventas_mill = datos$y0)
write.csv(serie_app, file.path(dir_datos, "serie_app.csv"), row.names = FALSE)

# 3. Regresores: históricos y futuros 
# Futuro: el número de sorteos sale del calendario (contar_sorteos); los pulsos
# de 2020 valen 0.
n_futuro   <- 18
fechas_fut <- seq(max(datos$fecha) %m+% months(1), by = "month", length.out = n_futuro)

X_fut <- matrix(0, n_futuro, ncol(X_full), dimnames = list(NULL, colnames(X_full)))
stopifnot("sorteos" %in% colnames(X_full))
X_fut[, "sorteos"] <- contar_sorteos(year(fechas_fut), month(fechas_fut))

# Comprobación: contar_sorteos reproduce el regresor histórico
chk <- all.equal(as.numeric(contar_sorteos(year(datos$fecha), month(datos$fecha))),
                 as.numeric(X_full[, "sorteos"]))
if (!isTRUE(chk)) warning("contar_sorteos NO reproduce X_full[, 'sorteos']: ", chk[1])

reg_app <- data.frame(fecha = format(c(datos$fecha, fechas_fut), "%Y-%m-%d"),
                      rbind(X_full, X_fut), check.names = FALSE)
write.csv(reg_app, file.path(dir_datos, "regresores_app.csv"), row.names = FALSE)

# 4. Resultados de la validación para la lectura 
sesgo <- res |>
  filter(valido) |>
  group_by(modelo, h) |>
  summarise(sesgo_pct = 100 * mean((real - pron) / real), .groups = "drop")

# Cobertura del intervalo del ingenuo estacional tal como lo construye el informe y la app
# (gaussiano, con los errores del acumulado en el entrenamiento, sin marzo a agosto de 2020),
# evaluada en los mismos 25 orígenes de la validación. La cobertura de `cob` para el ingenuo
# corresponde a otro intervalo (simulación mensual) y no sirve para este.
env_app <- new.env()
source(file.path(DIR_PROYECTO, "app", "motor.R"), local = env_app)

origenes <- sort(unique(res$origen))
cob_ing <- do.call(rbind, lapply(c(3, 6), function(h) {
  r <- do.call(rbind, lapply(origenes, function(T) {
    ing  <- env_app$ingenuo_acumulado(datos$y0, datos$fecha, T, h)
    real <- sum(datos$y0[(T + 1):(T + h)])
    data.frame(h = h, origen = T, real = real, punto = ing$punto,
               l80 = ing$l80, u80 = ing$u80, l95 = ing$l95, u95 = ing$u95)
  }))
  data.frame(h = h, R = nrow(r),
             cob80 = mean(r$real >= r$l80 & r$real <= r$u80),
             cob95 = mean(r$real >= r$l95 & r$real <= r$u95),
             ancho95_rel = 100 * mean((r$u95 - r$l95) / r$punto))
}))
cat("\nCobertura del ingenuo con el intervalo del informe (", length(origenes), " orígenes):\n", sep = "")
print(cob_ing)

saveRDS(list(dm = dmt, metricas = met, cobertura = cob, sesgo = sesgo, sens = rs,
             cob_ing = cob_ing),
        file.path(dir_datos, "validacion_base.rds"))

# 5. Resumen para revisar 
cat("\nSerie:", nrow(serie_app), "meses,", serie_app$fecha[1], "a",
    serie_app$fecha[nrow(serie_app)], "\n")
cat("Regresores:", nrow(reg_app), "filas; columnas:", paste(colnames(X_full), collapse = ", "), "\n")
cat("Sorteos de los primeros meses futuros:",
    paste(X_fut[1:6, "sorteos"], collapse = " "), "\n")
cat("Archivos escritos en", normalizePath(dir_datos), "\n")
print(list.files(dir_datos))
