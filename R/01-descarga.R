# 01-descarga.R
# Fuente: [Coljuegos - Portal de datos abiertos / https://www.datos.gov.co/Hacienda-y-Cr-dito-P-blico/Ventas-del-Juego-de-Loter-a-Tradicional/2zg4-ahca/about_data]
# Fecha de descarga: 15-10-2026
# Nota: Archivo descargado manualmente y guardado sin modificaciones en crudos/.

ruta_crudo <- file.path(
  "..",
  "datos",
  "crudos",
  "Ventas_del_Juego_de_Lotería_Tradicional_20261015.csv"
)

if (!file.exists(ruta_crudo)) {
  stop("No se encontró el archivo en crudos/. Colócalo ahí antes de continuar.")
}

# Lectura inicial de verificación (sin transformar)
datos_crudos <- readr::read_csv(ruta_crudo, show_col_types = FALSE)