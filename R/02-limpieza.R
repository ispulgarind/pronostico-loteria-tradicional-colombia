# Para la limpieza de la base de datos no se utilizaron funciones predefinidas, sino que se desarrolló código desde cero. A continuación, se presenta el código implementado para realizar este proceso.

#Limpieza

# Lectura y preparación de los datos

datos <- read.csv(
  file.path("..", "datos", "crudos",
            "Ventas_del_Juego_de_Lotería_Tradicional_20261015.csv"),
  header = TRUE,
  sep = ","
)

head(datos)      # Primeras 6 filas
View(datos)      # Abrir tabla
str(datos)       # Estructura de los datos

# Revisión de digitación

# BLOQUE 1. Toma las 4 primeras columnas de `datos`, arregla el año (2020 se leía como 202),
# y deja el nombre de la lotería en minúscula y sin tildes.
d <- datos |>
  as_tibble() |>
  select(1:4) |>
  set_names(c("anio", "mes", "loteria_orig", "ventas_txt")) |>
  mutate(
    anio = as.integer(str_remove_all(as.character(anio), "[.,]")),
    anio = if_else(anio == 202L, 2020L, anio),
    mes = as.integer(mes),
    ventas_txt = str_trim(as.character(ventas_txt)),
    loteria = loteria_orig |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |> str_squish()
  )

d |> count(anio) |> print(n = Inf)

# BLOQUE 2. Pasa las ventas de texto a número. Solo hay un formato (comas de miles),
# así que basta quitar "$", comas y espacios. El guion "-" queda como NA (mes sin sorteo).
d <- d |>
  mutate(ventas = suppressWarnings(as.numeric(str_remove_all(ventas_txt, "[$,\\s]"))))

d |> filter(is.na(ventas), !ventas_txt %in% c("-", "")) |> distinct(ventas_txt) 

# BLOQUE 3. Unifica los nombres que se escriben distinto entre años y deja solo las
# 14 loterías ordinarias. Los sorteos extraordinarios se excluyen de la serie principal.
d <- d |> mutate(loteria = case_when(
  str_detect(loteria, "cundinamarca") ~ "loteria de cundinamarca",
  str_detect(loteria, "manizales")    ~ "loteria de manizales",
  str_detect(loteria, "valle")        ~ "loteria del valle",
  str_detect(loteria, "cruz roja")    ~ "loteria de la cruz roja",
  str_detect(loteria, "santander")    ~ "loteria de santander",
  TRUE ~ loteria))

d <- d |> filter(!str_detect(loteria, "sorteo|extra|consorcio|union"))

n_distinct(d$loteria)   # debe dar 14

# BLOQUE 4. Aplica las correcciones ya decididas. Cada una va a la tabla de depuración.
# Se corre UNA sola vez sobre una `d` recién creada (bloques 1 a 3).

# 4a. Enero de 2012: la fila de 1.593 millones puesta como Medellín es de Cauca.
fila_cauca <- which(d$anio == 2012 & d$mes == 1 & d$loteria == "loteria de medellin" & d$ventas < 2e9)
if (length(fila_cauca) == 1) d$loteria[fila_cauca] <- "loteria del cauca"

d |> filter(anio == 2012, mes == 1, loteria %in% c("loteria del cauca", "loteria de medellin")) |>
  select(loteria, ventas)   # deben salir Cauca (1.593 millones) y Medellín (5.994 millones)

# 4b. Cuatro valores con tres ceros de más (Cundinamarca 2017 x2 y 2019, Santander mar-2020):
# se dividen entre 1000. La mediana de cada lotería se calcula sin julio de 2025.
# Se puede repetir sin riesgo: si ya están corregidos, no detecta ninguno y no cambia nada.
d <- d |>
  group_by(loteria) |>
  mutate(mediana = median(ventas[!(anio == 2025 & mes == 7)], na.rm = TRUE),
         tres_ceros = !is.na(ventas) & ventas / mediana > 100) |>
  ungroup()

sum(d$tres_ceros)   # 4 la primera vez; 0 si ya estaban corregidos

d <- d |> mutate(ventas = if_else(tres_ceros, ventas / 1000, ventas)) |>
  select(-mediana, -tres_ceros)

# Unificación del mes de julio de 2025

# BLOQUE 5. Deja una fila por año, mes y lotería. Julio de 2025 trae ~33 filas por lotería
# y se suman; en los demás meses ya había una sola fila.
mensual <- d |>
  group_by(anio, mes, loteria) |>
  summarise(ventas = if (all(is.na(ventas))) NA_real_ else sum(ventas, na.rm = TRUE),
            .groups = "drop")

d |> count(anio, mes, loteria) |> filter(n > 1, !(anio == 2025 & mes == 7))  # debe salir vacío
max(mensual$ventas, na.rm = TRUE)    # debe ser menor de 3e10 (30.000 millones)

# Preparación Total Nacional

# BLOQUE 6. Suma las 14 loterías por mes, en millones de pesos corrientes.
# Abril de 2020 (sin sorteos) queda como NA y no como cero. `incompleto` marca los meses
# con menos de 14 loterías (se espera mayo y junio de 2026, sin el Quindío).
fechas <- tibble(fecha = seq(ymd("2012-01-01"), ymd("2026-06-01"), by = "month")) |>
  mutate(anio = year(fecha), mes = month(fecha))

nacional <- mensual |>
  group_by(anio, mes) |>
  summarise(total = sum(ventas, na.rm = TRUE),
            n_loterias = sum(!is.na(ventas) & ventas > 0), .groups = "drop") |>
  right_join(fechas, by = c("anio", "mes")) |>
  arrange(fecha) |>
  mutate(faltante = is.na(total) | total == 0,
         incompleto = !faltante & n_loterias < 14,
         ventas_mill = if_else(faltante, NA_real_, total / 1e6))

nrow(nacional)                 # debe dar 174
filter(nacional, faltante)     # debe salir solo abril de 2020
filter(nacional, incompleto)   # debe salir mayo y junio de 2026

## Datos finales

# BLOQUE 7. Guarda la serie y la tabla de decisiones (producto del objetivo 1).
# Completen la columna "razon" con la evidencia que consulten.
bitacora <- tribble(
  ~hallazgo, ~donde, ~decision, ~razon,
  "Formato numérico", "toda la base", "Un solo formato; conversión directa", "Verificado por año: todos con comas de miles",
  "Nombres con escritura distinta", "34 nombres -> 14 loterías", "Unificados", "[completar]",
  "Sorteos extraordinarios", "6 nombres", "Excluidos de la serie principal; sensibilidad", "Calendario irregular y operadores cambiantes; pesan 2,9 % a 8,1 % de las ventas anuales",
  "Fila de Medellín con 1.593 millones", "enero de 2012", "Reasignada a Cauca", "Magnitud coherente con Cauca (1.185 a 2.042 millones) y no con Medellín (5.426 a 7.439)",
  "Valores con tres ceros de más", "Cundinamarca 2017 (x2) y 2019; Santander mar-2020", "Se dividen entre 1000", "Quedan en la escala de los meses vecinos; no confirmado con la fuente",
  "Julio de 2025 con ~33 filas por lotería", "julio de 2025", "Se suman las filas", "[completar: evidencia del calendario y sensibilidad excluyéndolo]",
  "Sin sorteos por el aislamiento", "abril de 2020", "NA en la serie e intervención en el modelo", "Cero estructural; con cero no se toma logaritmo",
  "Quindío sin datos", "mayo y junio de 2026", "Se mantienen 174 meses con 13 loterías", "Pesa 2,5 % del total; posible rezago; sensibilidad terminando en abril de 2026"
)

write_csv(nacional, "serie_nacional_mensual.csv")
write_csv(mensual, "ventas_por_loteria_mes.csv")
write_csv(bitacora, "tabla_depuracion.csv")

# BLOQUE 8. Mide si la participación de cada lotería es estable (corrección 2 del H2).
# Usa solo años completos y sin meses faltantes (2020 y 2026 quedan fuera solos).
# El umbral se fija ANTES de ver el resultado.
umbral <- 0.10

anios_ok <- nacional |> group_by(anio) |>
  summarise(ok = n() == 12 & all(!faltante)) |>
  filter(ok) |> pull(anio)
anios_ok

part <- mensual |>
  filter(anio %in% anios_ok) |>
  group_by(anio, loteria) |>
  summarise(ventas = sum(ventas, na.rm = TRUE), .groups = "drop") |>
  group_by(anio) |>
  mutate(part = ventas / sum(ventas)) |>
  ungroup()

resumen <- part |>
  group_by(loteria) |>
  summarise(media = mean(part), cv = sd(part) / mean(part)) |>
  arrange(desc(media)) |>
  mutate(acum = cumsum(media) / sum(media))

principales <- resumen |> filter(lag(acum, default = 0) < 0.80) |> pull(loteria)
resumen |> filter(loteria %in% principales)

# Error de usar la participación del año anterior
part |>
  filter(loteria %in% principales) |>
  arrange(loteria, anio) |>
  group_by(loteria) |>
  mutate(prev = lag(part), consecutivo = anio - lag(anio) == 1, ape = abs(part - prev) / part) |>
  ungroup() |>
  filter(consecutivo) |>
  group_by(loteria) |>
  summarise(mape = mean(ape)) |>
  arrange(desc(mape))

## Verificación de los meses

# D1. Meses con menos de 14 loterías (esperado: solo mayo y junio de 2026 tras el bloque 4a)
mensual |> filter(!is.na(ventas), ventas > 0) |>
  group_by(anio, mes) |> summarise(n = n_distinct(loteria), .groups = "drop") |>
  filter(n < 14)

# D2. Peso de cada lotería en 2025, sin julio
mensual |> filter(anio == 2025, mes != 7) |>
  group_by(loteria) |> summarise(total = sum(ventas, na.rm = TRUE)) |>
  mutate(pct = round(100 * total / sum(total), 1)) |> arrange(pct)

# D3. Julio de 2025 frente a sus meses vecinos, comparado con la variación normal
v <- nacional$ventas_mill
nacional$razon_vecinos <- v / ((lag(v) + lead(v)) / 2)
nacional |> filter(anio %in% 2013:2024, anio != 2020) |>
  summarise(p05 = quantile(razon_vecinos, 0.05, na.rm = TRUE),
            p95 = quantile(razon_vecinos, 0.95, na.rm = TRUE))
nacional |> filter(anio == 2025, mes == 7) |> select(anio, mes, razon_vecinos)

nacional |> filter(mes == 7, anio %in% 2013:2024, anio != 2020) |> select(anio, razon_vecinos)

# Crear una copia de la base de datos original
base_copia <- read.csv("serie_nacional_mensual.csv",
                       header = TRUE,
                       sep = ",")

# Conservar únicamente las columnas necesarias
base_copia <- base_copia %>%
  select(anio, mes, total, ventas_mill)

# Guardar la nueva base de datos como CSV
write.csv(base_copia, "base_filtrada.csv", row.names = FALSE)

# Contar cuántos registros hay por lotería

# Cargar la base de datos
ventas_por_loteria_mes <- read.csv(
  "ventas_por_loteria_mes.csv",
  stringsAsFactors = FALSE
)

# Verificar que se haya cargado correctamente
class(ventas_por_loteria_mes)

# Contar registros por lotería
registros_por_loteria <- as.data.frame(
  table(ventas_por_loteria_mes$loteria)
)

names(registros_por_loteria) <- c("loteria", "cantidad_registros")

print(registros_por_loteria)








