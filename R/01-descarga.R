# 01-descarga.R
# Fuente: [Coljuegos - Portal de datos abiertos / https://www.datos.gov.co/Hacienda-y-Cr-dito-P-blico/Ventas-del-Juego-de-Loter-a-Tradicional/2zg4-ahca/about_data]
# Fecha de descarga: 15-10-2026
# Nota: Archivo descargado manualmente y guardado sin modificaciones en crudos/.

archivo <- "Ventas_del_Juego_de_Lotería_Tradicional_20261015.csv"

rutas_posibles <- c(
  file.path("datos", "crudos", archivo),
  file.path("..", "datos", "crudos", archivo)
)

ruta_crudo <- rutas_posibles[file.exists(rutas_posibles)][1]

if (is.na(ruta_crudo)) {
  stop("No se encontró el archivo en datos/crudos/.")
}

# Lectura inicial de verificación (sin transformar)
datos_crudos <- readr::read_csv(ruta_crudo, show_col_types = FALSE)