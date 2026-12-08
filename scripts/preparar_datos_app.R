# scripts/preparar_datos_app.R
# Exporta lo que necesita la app Shiny, para que app/ sea autocontenida
# (shinyapps.io solo sube la carpeta app/, no el resto del proyecto).
#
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
DIR_APP <- if (dir.exists("app")) "app" else if (dir.exists("../app")) "../app" else
  stop("No encuentro la carpeta app/. Fije el directorio de trabajo en la raíz del proyecto ",
       "con setwd(), o cree la carpeta app/ antes de ejecutar este script.")
dir_datos <- file.path(DIR_APP, "datos")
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

saveRDS(list(dm = dmt, metricas = met, cobertura = cob, sesgo = sesgo, sens = rs),
        file.path(dir_datos, "validacion_base.rds"))

# 5. Resumen para revisar 
cat("\nSerie:", nrow(serie_app), "meses,", serie_app$fecha[1], "a",
    serie_app$fecha[nrow(serie_app)], "\n")
cat("Regresores:", nrow(reg_app), "filas; columnas:", paste(colnames(X_full), collapse = ", "), "\n")
cat("Sorteos de los primeros meses futuros:",
    paste(X_fut[1:6, "sorteos"], collapse = " "), "\n")
cat("Archivos escritos en", normalizePath(dir_datos), "\n")
print(list.files(dir_datos))
