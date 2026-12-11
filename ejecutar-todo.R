# Preparación del entorno

#| message: false
#| warning: false

# Crear carpeta para guardar las figuras
if (!dir.exists("salida")) {
  dir.create("salida")
}

# Guardar las figuras generadas en la carpeta salida
knitr::opts_chunk$set(
  fig.path = "salida/"
)

# Cargar librerias
library(dplyr)
library(lubridate)
library(tidyverse)
library(stringi)
library(forecast)
library(patchwork)
library(ggplot2)
library(readr)
library(stringr)
library(tsibble)
library(tibble)
library(tsibble)
library(fable)
library(fabletools)
library(feasts)
library(knitr)
library(readxl)

options(OutDec = ",", knitr.kable.NA = "")

num <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",",
                                  big.mark = ".")
valor_p <- function(p) ifelse(p < 0.0001, "< 0,0001", num(p, 4))
tabla_coef <- function(fit) {
  tc <- tabla_coeficientes(fit)
  tc$Valor_p <- valor_p(tc$Valor_p)
  tc
}
mes_texto <- function(f) {
  meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
             "agosto", "septiembre", "octubre", "noviembre", "diciembre")
  paste(meses[month(f)], "de", year(f))
}

nombres_loteria <- c(
  "loteria de bogota" = "Bogotá", "loteria de boyaca" = "Boyacá",
  "loteria de cundinamarca" = "Cundinamarca", "loteria de la cruz roja" = "Cruz Roja",
  "loteria de manizales" = "Manizales", "loteria de medellin" = "Medellín",
  "loteria de santander" = "Santander", "loteria del cauca" = "Cauca",
  "loteria del huila" = "Huila", "loteria del meta" = "Meta",
  "loteria del quindio" = "Quindío", "loteria del risaralda" = "Risaralda",
  "loteria del tolima" = "Tolima", "loteria del valle" = "Valle"
)

# Cargar funciones
source("R/00-lectura.R")
source("R/01-descarga.R")
source("R/03-modelos.R")
source("R/04-validacion.R")
source("R/diferenciacion.R")
source("R/division.R")
source("R/graficos.R")
source("R/interpolacion.R")
source("R/residuos.R")
source("R/transformacion.R")

# Análisis descriptivo

# Copiar la base original
venta_loteria_mes <- read.csv("datos/procesados/ventas_por_loteria_mes.csv")
datos <- venta_loteria_mes

# Convertir ventas a millones de pesos
datos$ventas <- datos$ventas / 1000000

# Crear variable de fecha
datos$fecha <- as.Date(
  paste(datos$anio, datos$mes, "01", sep = "-")
)

# Ordenar los datos
datos <- datos[order(datos$loteria, datos$fecha), ]

# Consultar las loterías
unique(datos$loteria)

# Separar las loterías
loterias <- unique(datos$loteria)

# Crear tabla vacía
tabla_descriptiva <- data.frame()

# Calcular estadísticos
for (l in loterias) {
  
  x <- datos$ventas[datos$loteria == l]
  
  fila <- data.frame(
    Loteria = l,
    Media = mean(x, na.rm = TRUE),
    Mediana = median(x, na.rm = TRUE),
    Desviacion = sd(x, na.rm = TRUE),
    Minimo = min(x, na.rm = TRUE),
    Q1 = as.numeric(quantile(x, 0.25, na.rm = TRUE)),
    Q3 = as.numeric(quantile(x, 0.75, na.rm = TRUE)),
    Maximo = max(x, na.rm = TRUE),
    CV = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100
  )
  
  tabla_descriptiva <- rbind(tabla_descriptiva, fila)
}

# Mostrar tabla
rownames(tabla_descriptiva) <- NULL
tabla_descriptiva

# Calcular ventas nacionales por mes
nacional <- aggregate(
  ventas ~ anio + mes + fecha,
  data = datos,
  FUN = sum
)

# Unir las ventas nacionales con las individuales
datos <- merge(
  datos,
  nacional[, c("anio", "mes", "ventas")],
  by = c("anio", "mes"),
  suffixes = c("_loteria", "_nacional")
)

# Calcular participación mensual
datos$participacion <- (
  datos$ventas_loteria / datos$ventas_nacional
) * 100

# Participación promedio y variabilidad
tabla_participacion <- aggregate(
  participacion ~ loteria,
  data = datos,
  FUN = function(x) c(
    Media = mean(x),
    Mediana = median(x),
    Desviacion = sd(x),
    Minimo = min(x),
    Maximo = max(x),
    CV = sd(x) / mean(x) * 100
  )
)

# Organizar tabla
tabla_participacion_final <- data.frame(
  Loteria = tabla_participacion$loteria,
  tabla_participacion$participacion
)

tabla_participacion_final

# Calcular la participación
ventas_por_loteria_mes <- venta_loteria_mes
participacion <- ventas_por_loteria_mes %>%
  group_by(loteria) %>%
  summarise(
    Ventas_totales = sum(ventas, na.rm = TRUE)
  ) %>%
  mutate(
    Participacion = Ventas_totales / sum(Ventas_totales) * 100
  ) %>%
  arrange(desc(Participacion))

# Mostrar resultados
participacion

# Gráfico de barras
ggplot(participacion,
       aes(x = reorder(loteria, Participacion),
           y = Participacion)) +
  geom_col(fill = "purple") +
  geom_text(aes(label = round(Participacion, 1)),
            hjust = -0.2, size = 3.5) +
  coord_flip() +
  labs(
    title = "Participación de las loterías en las ventas nacionales",
    x = "Lotería",
    y = "Participación (%)"
  ) +
  theme_minimal() +
  expand_limits(y = max(participacion$Participacion) * 1.12)

# Cargar la base nacional
nacional <- read.csv("datos/procesados/base_filtrada.csv")

# Extraer la variable de ventas
x <- nacional$ventas_mill

# Calcular estadísticos descriptivos
tabla_descriptiva <- data.frame(
  Media = mean(x, na.rm = TRUE),
  Mediana = median(x, na.rm = TRUE),
  Desviacion = sd(x, na.rm = TRUE),
  Minimo = min(x, na.rm = TRUE),
  Q1 = as.numeric(quantile(x, 0.25, na.rm = TRUE)),
  Q3 = as.numeric(quantile(x, 0.75, na.rm = TRUE)),
  Maximo = max(x, na.rm = TRUE),
  CV = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100
)

# Mostrar tabla
tabla_descriptiva

## Relación entre ventas y números de sorteos

# Cargar las bases
lot <- read_csv("datos/procesados/ventas_por_loteria_mes.csv", show_col_types = FALSE)  # anio, mes, loteria, ventas
nac <- read_csv("datos/procesados/base_filtrada.csv", show_col_types = FALSE)           # anio, mes, total, ventas_mill
nrow(nac)   # debe dar 174

# Construir el numero de sorteos
dias_sorteo <- tribble(
  ~loteria,                  ~dia,
  "loteria de bogota",        4,   # jueves
  "loteria de boyaca",        6,   # sábado
  "loteria de cundinamarca",  1,   # lunes
  "loteria de la cruz roja",  2,   # martes
  "loteria de manizales",     3,   # miércoles
  "loteria de medellin",      5,   # viernes
  "loteria de santander",     5,   # viernes
  "loteria del cauca",        6,   # sábado
  "loteria del huila",        2,   # martes
  "loteria del meta",         3,   # miércoles
  "loteria del quindio",      4,   # jueves
  "loteria del risaralda",    5,   # viernes
  "loteria del tolima",       1,   # lunes
  "loteria del valle",        3    # miércoles
)
stopifnot(!anyNA(dias_sorteo$dia))

dias_sorteo |> count(dia)   # esperado: lunes 2, martes 2, miércoles 3, jueves 2, viernes 3, sábado 2

n_dia <- function(anio, mes, dia) {
  f1 <- make_date(anio, mes, 1)
  f  <- seq(f1, by = "day", length.out = days_in_month(f1))
  sum(wday(f, week_start = 1) == dia)
}

serie <- nac |>
  rowwise() |>
  mutate(n_sorteos = sum(map_dbl(dias_sorteo$dia, ~ n_dia(anio, mes, .x)))) |>
  ungroup() |>
  mutate(mes_ts = yearmonth(make_date(anio, mes, 1)),
         n_prom = n_sorteos / nrow(dias_sorteo)) |>   # sorteos por lotería, en promedio
  as_tsibble(index = mes_ts)

summary(serie$n_sorteos)

## Muestra para la prueba

lambda <- 0   # λ elegido con Guerrero

datos_t <- serie |>
  mutate(
    afectado = mes_ts >= yearmonth("2020-03") &
      mes_ts <= yearmonth("2020-12"),
    y_pos = if_else(
      ventas_mill > 0 & !afectado,
      ventas_mill,
      NA_real_
    ),
    w = BoxCox(y_pos, lambda)
  )

# Modelo sin la covariable y ordenes
sin <- datos_t |> model(sin = ARIMA(w ~ pdq() + PDQ()))
report(sin)    # anoten los órdenes: ARIMA(p,d,q)(P,D,Q)[12]

o  <- c(1, 0, 2)
so <- c(2, 1, 0)  # ESCRIBIR (P, D, Q)

ajustes <- datos_t |> model(
  sin = ARIMA(w ~ pdq(o[1], o[2], o[3]) + PDQ(so[1], so[2], so[3])),
  con = ARIMA(w ~ n_sorteos + pdq(o[1], o[2], o[3]) + PDQ(so[1], so[2], so[3]))
)

# significancia y tamaño del efecto
# Estadístico del coeficiente
tidy(ajustes) |> filter(.model == "con", term == "n_prom")

# Razón de verosimilitud (1 grado de libertad)
g   <- glance(ajustes)
ll0 <- g$log_lik[g$.model == "sin"]
ll1 <- g$log_lik[g$.model == "con"]
LR  <- 2 * (ll1 - ll0)
c(LR = LR, p = pchisq(LR, df = 1, lower.tail = FALSE))

g |> select(.model, log_lik, AICc, sigma2)

# Efecto en porcentaje (válido si λ = 0): mes con 5 sorteos por lotería frente a uno con 4
b  <- tidy(ajustes) |> filter(.model == "con", term == "n_prom")
100 * (exp(c(estimado = b$estimate,
             inferior = b$estimate - 1.96 * b$std.error,
             superior = b$estimate + 1.96 * b$std.error)) - 1)

tidy(ajustes) |>
  filter(.model == "con", term == "n_sorteos")

#Ventas mensuales nacionales por periodo

base <- read.csv("datos/procesados/base_filtrada_ajustada.csv")          # anio, mes, total, ventas_mill
base$periodo <- cut(base$anio, c(2011, 2019, 2020, 2026),
                    labels = c("2012-2019", "2020", "2021-2026"))

nac$periodo <- cut(base$anio, c(2011, 2019, 2020, 2026),
                   labels = c("2012-2019", "2020", "2021-2026"))

# 1. Descriptivos por periodo
desc <- do.call(rbind, lapply(split(base$ventas_mill, base$periodo), function(x)
  data.frame(n = length(x), media = mean(x), mediana = median(x),
             sd = sd(x), min = min(x), max = max(x))))
knitr::kable(desc, digits = 0)

# 2. Boxplot (con los puntos, para que se vean los 12 meses de 2020)
g <- ggplot(base, aes(periodo, ventas_mill)) +
  geom_boxplot(fill = "purple", alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 1, color = "purple") +
  labs(x = "Periodo", y = "Ventas mensuales (millones de pesos corrientes)",
       title = "Ventas nacionales por periodo") +
  theme_minimal()

ggsave("boxplot_periodos.png", g, width = 6, height = 4.5, dpi = 300)

#Comparaciones por pares de las ventas mensuales entre periodos

# Kruskal-Wallis y tamaño del efecto
kw <- kruskal.test(ventas_mill ~ periodo, data = base)
kw
epsilon2 <- unname(kw$statistic) / (nrow(base) - 1)   
epsilon2

# Comparaciones por pares (Wilcoxon con corrección de Holm)
pairwise.wilcox.test(base$ventas_mill, base$periodo,
                     p.adjust.method = "holm", exact = FALSE)

# División de los datos

## Entrenamiento y validación

base_filtrada <- read.csv("datos/procesados/base_filtrada.csv")

obs <- base_filtrada |>
  mutate(fecha = yearmonth(make_date(anio, mes, 1)))
div <- dividir_datos(obs)

entrenamiento_nacional <- as.data.frame(div$entren)
validacion_nacional <- div$serie |> filter(fecha > div$t1_mes)

fecha_ent <- as.Date(entrenamiento_nacional$fecha)

# Covariable: número de sorteos

entrenamiento_nacional$sorteos <- contar_sorteos(entrenamiento_nacional$anio,
                                                 entrenamiento_nacional$mes)
frecuencia_sorteos <- as.data.frame(table(entrenamiento_nacional$sorteos))

#| label: tbl-sorteos
#| tbl-cap: "Número de meses del entrenamiento según el número de sorteos ordinarios."
kable(t(setNames(frecuencia_sorteos$Freq, frecuencia_sorteos$Var1)), align = "r")

# Tratamiento de marzo a agosto de 2020

# Periodo afectado

y_obs <- entrenamiento_nacional$ventas_mill

razon <- data.frame(
  Mes = c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct",
          "nov", "dic"),
  Razon = y_obs[year(fecha_ent) == 2020] / y_obs[year(fecha_ent) == 2019]
)

#| label: tbl-razon
#| tbl-cap: "Ventas nacionales de 2020 frente al mismo mes de 2019."
kable(t(setNames(round(razon$Razon, 2), razon$Mes)), align = "r")

# Variables de intervención y matriz de regresores

meses_2020 <- as.Date(c("2020-03-01", "2020-05-01", "2020-06-01",
                        "2020-07-01", "2020-08-01"))

X <- construir_regresores(fecha_ent, entrenamiento_nacional$sorteos, meses_2020)

#| label: tbl-regresores
#| tbl-cap: "Matriz de regresores $X$ entre febrero y septiembre de 2020."
filas_2020 <- fecha_ent >= as.Date("2020-02-01") & fecha_ent <= as.Date("2020-09-01")
kable(data.frame(Mes = sapply(fecha_ent[filas_2020], mes_texto),
                 Ventas = y_obs[filas_2020], X[filas_2020, ], check.names = FALSE),
      row.names = FALSE, digits = 1)

## Serie auxiliar para gráficos y pruebas

afectados <- which(fecha_ent >= as.Date("2020-03-01") &
                     fecha_ent <= as.Date("2020-08-01"))

y_aux <- preparar_diagnostico(y_obs, afectados)

# Paso 1: Graficar la serie, ACF y PACF

#| label: fig-paso1
#| fig-cap: "Ventas mensuales nacionales en el entrenamiento (la franja marca marzo a agosto de 2020) y ACF y PACF de la serie auxiliar."
#| fig-width: 10
#| fig-height: 5
serie_nacional <- leer_serie(
  entrenamiento_nacional,
  fuente = "Coljuegos",
  unidad = "millones de pesos",
  permitir_na = TRUE
)

serie_aux <- serie_nacional
serie_aux$y <- as.numeric(y_aux)

tramo <- (min(afectados) - 1):(max(afectados) + 1)   # febrero a septiembre de 2020

grafico_nal <- graficar_serie(serie_aux, "Ventas mensuales de lotería") +
  geom_line(data = serie_aux[tramo, ], aes(x = fecha, y = y),
            color = "purple", linewidth = 0.7) +
  annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2020-08-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15)

resultado_cor_nal <- graficar_correlaciones(y_aux, m = 36)

panel_diagnostico(grafico_nal, resultado_cor_nal)

# Paso 2: Transformación

## Estimación de $\lambda$

ic_auxiliar <- ic_lambda(y_aux)
g_nac <- BoxCox.lambda(ts(y_aux, frequency = 12), method = "guerrero")

ic_modelo <- ic_lambda_sarima(y_obs, X, orden = c(0, 1, 1), estacional = c(0, 1, 1))

lambda_nacional <- aplicar_criterio(ic_modelo$intervalo["lambda"],
                                    ic_modelo$intervalo["inf"],
                                    ic_modelo$intervalo["sup"])

prima_diciembre <- sapply(c(2013, 2016), function(a) {
  y_aux[year(fecha_ent) == a & month(fecha_ent) == 12] /
    mean(y_aux[year(fecha_ent) == a & month(fecha_ent) < 12])
})

#| label: tbl-lambda
#| tbl-cap: "Estimaciones de $\\lambda$ con el entrenamiento."
tabla_lambda <- data.frame(
  Metodo = c("Guerrero (serie auxiliar)",
             "Verosimilitud perfilada: tendencia lineal y meses (serie auxiliar)",
             "Verosimilitud perfilada: SARIMA(0,1,1)(0,1,1)[12] con sorteos y pulsos"),
  Lambda = c(g_nac, ic_auxiliar["lambda"], ic_modelo$intervalo["lambda"]),
  Inferior = c(NA, ic_auxiliar["inf"], ic_modelo$intervalo["inf"]),
  Superior = c(NA, ic_auxiliar["sup"], ic_modelo$intervalo["sup"])
)
kable(tabla_lambda, digits = 2, row.names = FALSE,
      col.names = c("Método", "λ̂", "Límite inf.", "Límite sup."))

#| label: fig-perfil
#| fig-cap: "Log-verosimilitud perfilada de $\\lambda$ bajo el SARIMA con regresores. La línea discontinua marca el corte del intervalo al 95 %."
#| fig-width: 7
#| fig-height: 3.5
ggplot(ic_modelo$perfil, aes(lambda, logver)) +
  geom_line(color = "purple") +
  geom_hline(yintercept = -qchisq(0.95, 1) / 2, linetype = "dashed", color = "grey40") +
  geom_vline(xintercept = c(0, 0.5, 1), linetype = "dotted", color = "grey50") +
  coord_cartesian(ylim = c(-15, 0.5)) +
  labs(x = expression(lambda), y = "Log-verosimilitud relativa") +
  theme_minimal()

## Transformación Box-Cox

#| label: fig-log
#| fig-cap: "Logaritmo de las ventas nacionales en el entrenamiento."
#| fig-width: 9
#| fig-height: 3.5
serie_nacional_bc <- serie_nacional
serie_nacional_bc$y <- BoxCox(serie_nacional$y, lambda = lambda_nacional)

serie_aux_bc <- serie_nacional
serie_aux_bc$y <- BoxCox(y_aux, lambda = lambda_nacional)

graficar_serie(serie_aux_bc, "Logaritmo de las ventas mensuales de lotería") +
  geom_line(data = serie_aux_bc[tramo, ], aes(x = fecha, y = y),
            color = "purple", linewidth = 0.7) +
  annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2020-08-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15)

## Descomposición

#| label: fig-stl
#| fig-cap: "Descomposición STL del logaritmo de la serie auxiliar."
#| fig-width: 9
#| fig-height: 6
stl_resultado <- stl(ts(serie_aux_bc$y, start = c(2012, 1), frequency = 12),
                     s.window = 13)

componentes <- data.frame(
  fecha = serie_aux_bc$fecha,
  Serie = serie_aux_bc$y,
  Tendencia = as.numeric(stl_resultado$time.series[, "trend"]),
  Estacionalidad = as.numeric(stl_resultado$time.series[, "seasonal"]),
  Residuo = as.numeric(stl_resultado$time.series[, "remainder"])
) |>
  tidyr::pivot_longer(cols = -fecha, names_to = "componente", values_to = "valor") |>
  mutate(componente = factor(componente,
                             levels = c("Serie", "Tendencia", "Estacionalidad", "Residuo")))

ggplot(componentes, aes(x = fecha, y = valor)) +
  geom_line(color = "purple", linewidth = 0.6) +
  facet_grid(componente ~ ., scales = "free_y") +
  labs(x = "Fecha", y = "Valor") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

#| include: false
estacional_dic <- stl_resultado$time.series[, "seasonal"][cycle(stl_resultado$time.series) == 12]

# Paso 3: Diferenciación

#| label: tbl-diferencias
#| tbl-cap: "Desviación estándar y autocorrelación en el rezago 1 del logaritmo de la serie auxiliar."
etapas_nac <- crear_etapas(serie_aux_bc)

tabla_dif <- data.frame(
  Etapa = names(etapas_nac),
  n = sapply(etapas_nac, function(e) length(e$y)),
  Desv = sapply(etapas_nac, function(e) sd(e$y)),
  rho1 = sapply(etapas_nac, function(e) acf(e$y, plot = FALSE)$acf[2])
)
kable(tabla_dif, row.names = FALSE, digits = c(0, 0, 4, 3),
      col.names = c("Etapa", "n", "Desviación estándar", "ρ₁"))

#| include: false
theta_ref <- -0.6
rho_ma1 <- theta_ref / (1 + theta_ref^2)

## Pruebas para la raíz unitaria regular

#| label: tbl-adf
#| tbl-cap: "Pruebas DF, ADF y KPSS para las tres versiones del logaritmo de la serie."
tabla_nac <- NULL
for (e in names(etapas_nac)) {
  tipo <- ifelse(e == "Original", "trend", "drift")
  tipo_kpss <- ifelse(e == "Original", "tau", "mu")
  fila <- cbind(diagnostico_df(etapas_nac[[e]]$y, tipo = tipo),
                diagnostico_kpss(etapas_nac[[e]]$y, tipo = tipo_kpss))
  tabla_nac <- rbind(tabla_nac, cbind(Etapa = e, fila))
}

vista <- tabla_nac
vista$ADF_rechaza  <- ifelse(vista$ADF_rechaza, "Sí", "No")
vista$KPSS_rechaza <- ifelse(vista$KPSS_rechaza, "Sí", "No")

kable(
  vista[, c("Etapa", "DF_tau", "ADF_tau", "ADF_crit", "ADF_rezagos", "ADF_rechaza",
            "KPSS", "KPSS_crit", "KPSS_rechaza")],
  col.names = c("Etapa", "DF", "ADF", "ADF: crítico 5 %", "Rezagos ADF",
                "ADF rechaza H0", "KPSS", "KPSS: crítico 5 %", "KPSS rechaza H0"),
  digits = 3, align = "lrrrrcrrc", row.names = FALSE
)

## Pruebas para las raíces estacionales

#| label: tbl-estacional
#| tbl-cap: "Pruebas HEGY y de Canova-Hansen sobre el logaritmo de la serie."
tabla_est <- pruebas_estacionales(serie_aux_bc$y)
kable(tabla_est, digits = 3, row.names = FALSE,
      col.names = c("Prueba", "Hipótesis nula", "Estadístico", "Valor p"))

## Círculo unitario

#| label: fig-circulo
#| fig-cap: "Raíces inversas de un AR(13) ajustado por mínimos cuadrados a cada versión del logaritmo de la serie."
#| fig-width: 12
#| fig-height: 5
ang     <- seq(0, 2 * pi, length.out = 200)
circulo <- data.frame(x = cos(ang), y = sin(ang))
cruces  <- data.frame(x = cos(2 * pi * (0:11) / 12), y = sin(2 * pi * (0:11) / 12))

raices_nac <- NULL
for (e in names(etapas_nac)) {
  phi <- as.numeric(ar.ols(etapas_nac[[e]]$y, aic = FALSE,
                           order.max = 13, demean = TRUE)$ar)
  inv <- 1 / polyroot(c(1, -phi))
  raices_nac <- rbind(raices_nac,
                      data.frame(Etapa = e, re = Re(inv), im = Im(inv), modulo = Mod(inv)))
}
raices_nac$Etapa    <- factor(raices_nac$Etapa, levels = names(etapas_nac))
raices_nac$Posicion <- ifelse(raices_nac$modulo >= 0.95,
                              "Cerca o sobre el círculo", "Dentro del círculo")

ggplot(raices_nac, aes(re, im)) +
  geom_hline(yintercept = 0, color = "grey85") +
  geom_vline(xintercept = 0, color = "grey85") +
  geom_path(data = circulo, aes(x, y)) +
  geom_point(data = cruces, aes(x, y), shape = 4, color = "grey50", size = 2) +
  geom_point(aes(color = Posicion), size = 2.8) +
  scale_color_manual(values = c("Dentro del círculo" = "purple4",
                                "Cerca o sobre el círculo" = "plum3")) +
  facet_wrap(~ Etapa, ncol = 3) +
  coord_fixed() +
  labs(x = "Parte real", y = "Parte imaginaria", color = NULL,
       caption = "× = raíces unitarias de (1 - B^12); la de la derecha, (1,0), es la ordinaria") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

max_modulo <- tapply(raices_nac$modulo, raices_nac$Etapa, max)

# Paso 5: Volver a graficar (iteración 1: $D = 1$, $d = 0$)

#Errores de la regresión

w_obs <- ts(serie_nacional_bc$y, start = c(2012, 1), frequency = 12)

errores_1 <- errores_regresion(w_obs, X, D = 1, d = 0)
serie_e1 <- data.frame(t = seq_along(errores_1), fecha = fecha_ent[-(1:12)],
                       y = errores_1)
attr(serie_e1, "unidad") <- "log, D = 1"
attr(serie_e1, "fuente") <- "Coljuegos"
cor_e1 <- graficar_correlaciones(errores_1, m = 36)

#| label: fig-iter1
#| fig-cap: "Logaritmo de la serie con diferencia estacional, descontado el efecto de los sorteos y de los pulsos, con su ACF y PACF."
#| fig-width: 10
#| fig-height: 5
panel_diagnostico(graficar_serie(serie_e1, "Errores de la regresión con D = 1"), cor_e1)

## Estimación de la iteración 1

especificaciones_1 <- list(
  M1 = list(c(2, 0, 0), c(0, 1, 1)),
  M2 = list(c(3, 0, 0), c(0, 1, 1)),
  M3 = list(c(1, 0, 1), c(0, 1, 1)),
  M4 = list(c(2, 0, 0), c(1, 1, 0)),
  M5 = list(c(2, 0, 1), c(0, 1, 1))
)

fits_1 <- lapply(especificaciones_1, function(s)
  Arima(w_obs, order = s[[1]], seasonal = s[[2]], xreg = X,
        include.drift = TRUE, method = "ML"))

resumen_modelos <- function(fits, iteracion) {
  data.frame(
    Iteracion = iteracion,
    Modelo = names(fits),
    Especificacion = sapply(fits, function(f) {
      a <- f$arma
      sprintf("SARIMA(%d,%d,%d)(%d,%d,%d)[12]", a[1], a[6], a[2], a[3], a[7], a[4])
    }),
    K = sapply(fits, function(f) length(coef(f))),
    AICc = sapply(fits, function(f) f$aicc),
    BIC = sapply(fits, function(f) f$bic),
    Signif = sapply(fits, function(f) {
      tc <- tabla_coeficientes(f)[seq_len(n_arma(f)), ]
      ifelse(all(tc$Valor_p < 0.05), "Sí", "No")
    }),
    LB12 = sapply(fits, function(f) prueba_ljung_box(f, 12)$Valor_p),
    LB24 = sapply(fits, function(f) prueba_ljung_box(f, 24)$Valor_p),
    Raiz_AR = sapply(fits, function(f) {
      r <- raices_inversas(f)
      r <- r[r$Polinomio == "AR", "Modulo"]
      if (length(r) == 0) NA else max(r)
    }),
    row.names = NULL
  )
}

tabla_1 <- resumen_modelos(fits_1, 1)
tabla_1 <- tabla_1[order(tabla_1$AICc), ]
mejor_1 <- tabla_1$Modelo[1]
coef_mejor_1 <- tabla_coeficientes(fits_1[[mejor_1]])
phi_1 <- coef_mejor_1[coef_mejor_1$Termino == "ar1", ]

#| label: tbl-iter1
#| tbl-cap: "Candidatos de la iteración 1 ($d = 0$, $D = 1$, con drift, sorteos y pulsos). Raíz AR es el mayor módulo de las raíces inversas del polinomio autorregresivo regular."
kable(tabla_1[, -1], row.names = FALSE, digits = c(0, 0, 0, 1, 1, 0, 3, 3, 3),
      col.names = c("Modelo", "Especificación", "K", "AICc", "BIC", "Coef. signif.",
                    "LB(12) p", "LB(24) p", "Raíz AR"))
# Paso 5: Volver a graficar (iteración 2: $D = 1$, $d = 1$)

#Errores de la regresión

errores_2 <- errores_regresion(w_obs, X, D = 1, d = 1)
serie_e2 <- data.frame(t = seq_along(errores_2), fecha = fecha_ent[-(1:13)],
                       y = errores_2)
attr(serie_e2, "unidad") <- "log, D = 1, d = 1"
attr(serie_e2, "fuente") <- "Coljuegos"
cor_e2 <- graficar_correlaciones(errores_2, m = 36)
fuera_e2 <- which(abs(cor_e2$acf) > cor_e2$banda)

#| label: fig-iter2
#| fig-cap: "Logaritmo de la serie con diferencia estacional y ordinaria, descontado el efecto de los sorteos y de los pulsos, con su ACF y PACF."
#| fig-width: 10
#| fig-height: 5
panel_diagnostico(graficar_serie(serie_e2, "Errores de la regresión con D = 1, d = 1"),
                  cor_e2)
## Estimación de la iteración 2

especificaciones_2 <- list(
  M1 = list(c(0, 1, 1), c(0, 1, 1)),
  M2 = list(c(0, 1, 1), c(0, 1, 0)),
  M3 = list(c(1, 1, 1), c(0, 1, 1)),
  M4 = list(c(3, 1, 0), c(0, 1, 1)),
  M5 = list(c(0, 1, 1), c(1, 1, 0))
)

fits_2 <- lapply(especificaciones_2, function(s)
  Arima(w_obs, order = s[[1]], seasonal = s[[2]], xreg = X, method = "ML"))

tabla_2 <- resumen_modelos(fits_2, 2)
tabla_2 <- tabla_2[order(tabla_2$AICc), ]
tabla_2$Delta <- tabla_2$AICc - min(tabla_2$AICc)
mejor_2 <- tabla_2$Modelo[1]

#| label: tbl-iter2
#| tbl-cap: "Candidatos de la iteración 2 ($d = 1$, $D = 1$, con sorteos y pulsos). Δ es la diferencia de AICc frente al mejor."
kable(tabla_2[, c("Modelo", "Especificacion", "K", "AICc", "Delta", "BIC", "Signif",
                  "LB12", "LB24")],
      row.names = FALSE, digits = c(0, 0, 0, 1, 1, 1, 0, 3, 3),
      col.names = c("Modelo", "Especificación", "K", "AICc", "Δ", "BIC",
                    "Coef. signif.", "LB(12) p", "LB(24) p"))

coef_m1 <- tabla_coeficientes(fits_2$M1)
coef_m3 <- tabla_coeficientes(fits_2$M3)
coef_m4 <- tabla_coeficientes(fits_2$M4)

#| label: tbl-m1
#| tbl-cap: "Coeficientes de M1, SARIMA(0,1,1)(0,1,1)$_{12}$ con regresores."
kable(tabla_coef(fits_2$M1), digits = 4, row.names = FALSE,
      col.names = c("Término", "Estimación", "EE", "z", "Valor p", "Lím. inf. 95 %",
                    "Lím. sup. 95 %"))

# Diagnóstico de M1

lb_m1 <- prueba_ljung_box(fits_2$M1)
e_m1 <- na.omit(residuos_modelo(fits_2$M1))
jb_m1 <- tseries::jarque.bera.test(e_m1)

#| label: tbl-lb-m1
#| tbl-cap: "Prueba de Ljung-Box para los residuos de M1. Los grados de libertad descuentan los dos parámetros ARMA."
kable(lb_m1, digits = 3, row.names = FALSE,
      col.names = c("Rezagos", "Estadístico", "gl", "Valor p"))

# Iteración 3

fit_m6 <- Arima(w_obs, order = c(0, 1, 1), seasonal = c(1, 1, 1), xreg = X,
                method = "ML")
fits_3 <- list(M6 = fit_m6)
tabla_3 <- resumen_modelos(fits_3, 3)
coef_m6 <- tabla_coeficientes(fit_m6)
raices_m6 <- raices_inversas(fit_m6)
delta_m6 <- fits_2$M1$aicc - fit_m6$aicc

#| label: tbl-m6
#| tbl-cap: "Coeficientes de M6, SARIMA(0,1,1)(1,1,1)$_{12}$ con regresores."
kable(tabla_coef(fit_m6), digits = 4, row.names = FALSE,
      col.names = c("Término", "Estimación", "EE", "z", "Valor p", "Lím. inf. 95 %",
                    "Lím. sup. 95 %"))

# Diagnóstico de M6

lb_m6 <- prueba_ljung_box(fit_m6)
e_m6 <- na.omit(residuos_modelo(fit_m6))
jb_m6 <- tseries::jarque.bera.test(e_m6)
sw_m6 <- shapiro.test(e_m6)

z_m6 <- residuos_modelo(fit_m6) / sqrt(fit_m6$sigma2)
atipicos_m6 <- data.frame(Mes = fecha_ent, z = z_m6) |>
  filter(!is.na(z), abs(z) > 2.5)

#| label: fig-residuos
#| fig-cap: "Residuos estandarizados de M6, su ACF y su gráfico cuantil-cuantil."
#| fig-width: 10
#| fig-height: 7
datos_res <- data.frame(fecha = fecha_ent, z = z_m6)
g_res <- ggplot(datos_res, aes(fecha, z)) +
  geom_hline(yintercept = c(-2.5, 0, 2.5), linetype = c("dashed", "solid", "dashed"),
             color = "grey50") +
  geom_line(color = "purple", na.rm = TRUE) +
  geom_point(color = "purple", size = 0.8, na.rm = TRUE) +
  labs(x = "Fecha", y = "Residuo estandarizado") +
  theme_minimal()
cor_res <- graficar_correlaciones(z_m6, m = 36)
g_qq <- ggplot(data.frame(z = as.numeric(na.omit(z_m6))), aes(sample = z)) +
  stat_qq(color = "purple") +
  stat_qq_line(color = "grey40") +
  labs(x = "Cuantil teórico", y = "Cuantil muestral") +
  theme_minimal()
g_res / (cor_res$grafico[[1]] | g_qq)

#| label: tbl-lb-m6
#| tbl-cap: "Pruebas sobre los residuos de M6."
tabla_diag <- rbind(
  data.frame(Prueba = paste0("Ljung-Box, ", lb_m6$Rezagos, " rezagos"),
             Estadistico = lb_m6$Estadistico, gl = lb_m6$gl, Valor_p = lb_m6$Valor_p),
  data.frame(Prueba = "Jarque-Bera", Estadistico = unname(jb_m6$statistic), gl = 2,
             Valor_p = jb_m6$p.value),
  data.frame(Prueba = "Shapiro-Wilk", Estadistico = unname(sw_m6$statistic), gl = NA,
             Valor_p = sw_m6$p.value)
)
kable(tabla_diag, digits = 3, row.names = FALSE,
      col.names = c("Prueba", "Estadístico", "gl", "Valor p"))

# Modelo final

b <- setNames(coef_m6$Estimacion, coef_m6$Termino)
efecto_pct <- function(x) 100 * (exp(x) - 1)
pulsos_pct <- efecto_pct(b[grepl("^pulso", names(b))])
sorteo_ic <- efecto_pct(c(coef_m6$Li[coef_m6$Termino == "sorteos"],
                          coef_m6$Ls[coef_m6$Termino == "sorteos"]))

ic_final <- ic_lambda_sarima(y_obs, X, orden = c(0, 1, 1), estacional = c(1, 1, 1))
ll_cero <- ic_final$perfil$logver[ic_final$perfil$lambda == 0]

w_alt <- ts(1000 * BoxCox(y_obs, lambda = ic_final$intervalo[["lambda"]]),
            start = c(2012, 1), frequency = 12)
fit_m6_alt <- Arima(w_alt, order = c(0, 1, 1), seasonal = c(1, 1, 1), xreg = X,
                    method = "ML")
fit_m1_alt <- Arima(w_alt, order = c(0, 1, 1), seasonal = c(0, 1, 1), xreg = X,
                    method = "ML")
sma_alt <- tabla_coeficientes(fit_m6_alt)
sma_alt <- sma_alt[sma_alt$Termino == "sma1", ]
lb_m1_alt <- prueba_ljung_box(fit_m1_alt)

especificaciones <- rbind(tabla_1, resumen_modelos(fits_2, 2), tabla_3)
especificaciones$Decision <- "Descartado"
especificaciones$Decision[especificaciones$Iteracion == 1 &
                            especificaciones$Modelo == mejor_1] <- "Mejor de la iteración; raíz AR cercana a 1"
especificaciones$Decision[especificaciones$Iteracion == 2 &
                            especificaciones$Modelo == "M1"] <- "Elegido; falla Ljung-Box en 36 rezagos"
especificaciones$Decision[especificaciones$Iteracion == 3] <- "Modelo final"

# Especificaciones exploradas

#| label: tbl-especificaciones
#| tbl-cap: "Especificaciones exploradas en las tres iteraciones."
kable(especificaciones[, c("Iteracion", "Modelo", "Especificacion", "K", "AICc",
                           "LB12", "LB24", "Decision")],
      row.names = FALSE, digits = c(0, 0, 0, 0, 1, 3, 3, 0),
      col.names = c("Iteración", "Modelo", "Especificación", "K", "AICc",
                    "LB(12) p", "LB(24) p", "Decisión"))
# Validación

options(OutDec = ",", knitr.kable.NA = "")
num <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",",
                                  big.mark = ".")
valor_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.0001, "< 0,0001", num(p, 4)))

# Parámetros de la validación (se declaran aquí y no se tocan después)

M_BASE <- 5000      # trayectorias simuladas en el análisis principal
M_SENS <- 1000      # trayectorias en los escenarios de sensibilidad

# Datos y regresores

#| label: datos
base_filtrada <- read.csv("datos/procesados/base_filtrada.csv")
obs <- base_filtrada |> mutate(fecha = yearmonth(make_date(anio, mes, 1)))
div <- dividir_datos(obs)

fechas <- as.Date(div$serie$fecha)
y0 <- div$serie$ventas_mill
y0[fechas == as.Date("2020-04-01")] <- 0     # abril de 2020: cero observado (sin sorteos)
stopifnot(!anyNA(y0), length(y0) == 174, div$t1 == 144)
datos <- data.frame(fecha = fechas, y0 = y0)

sorteos <- contar_sorteos(year(fechas), month(fechas))
meses_2020 <- as.Date(c("2020-03-01", "2020-05-01", "2020-06-01",
                        "2020-07-01", "2020-08-01"))
X_full <- as.matrix(construir_regresores(fechas, sorteos, meses_2020))
stopifnot(nrow(X_full) == 174, ncol(X_full) == 6)
colnames(X_full)

#| label: base
#| message: false
#| warning: false
P_base <- preparar_escenario("base", datos, X_full)
stopifnot(P_base$T1 == div$t1)          # mismo punto de partida que el entrenamiento
val <- con_cache("resultados/val_base.rds",
                 correr_validacion(P_base, M = M_BASE, verbose = FALSE))
res <- val$res
met <- tabla_metricas(res)
cob <- tabla_cobertura(res)
dmt <- tabla_dm(res)

# Conclusión

#| label: conclusion
#| results: asis
nom_ref <- c(snaive = "el ingenuo estacional", ets = "el ETS")
frases <- vapply(seq_len(nrow(dmt)), function(i) {
  d <- dmt[i, ]
  sprintf("A %d meses el SARIMA con sorteos %s a %s (MASE %s frente a %s, razón %s; DM* = %s, valor p %s).",
          d$h, ifelse(d$mejora, "mejora", "no mejora"), nom_ref[d$referente],
          num(d$MASE_sarima, 3), num(d$MASE_ref, 3), num(d$razon_MASE, 2),
          num(d$DM, 2), valor_p(d$p))
}, character(1))
cat(paste(frases, collapse = " "))

# Origen móvil

#| label: tbl-metricas
#| tbl-cap: "MASE, RMSE (millones de pesos) y MAPE (%) del acumulado, sobre los 25 orígenes."
tm <- met |> mutate(modelo = etiquetas_modelo[modelo])
kable(tm, digits = c(0, 0, 0, 3, 0, 2), format.args = list(decimal.mark = ",", big.mark = "."),
      col.names = c("Modelo", "h", "R", "MASE", "RMSE", "MAPE (%)"))

#| label: fig-acumulados
#| fig-cap: "Acumulado observado (gris) y pronosticado (morado) por origen, con intervalos al 80 y 95 %."
#| fig-height: 6
#| fig-width: 10
grafico_acumulados(res)

#| label: fig-error
#| fig-cap: "Error absoluto escalado por el escalador del MASE, por origen."
#| fig-height: 5
grafico_error_origen(res)

#| label: ets-spec
#| tbl-cap: "Especificaciones ETS elegidas por AICc en los 25 orígenes."
kable(as.data.frame(table(ETS = val$ets_spec$spec)), col.names = c("ETS", "Orígenes"))

#| label: parametros
#| tbl-cap: "Estabilidad de los parámetros del SARIMA entre orígenes."
par_res <- val$parametros |>
  tidyr::pivot_longer(-origen, names_to = "parametro", values_to = "valor") |>
  group_by(parametro) |>
  summarise(minimo = min(valor), mediana = median(valor), maximo = max(valor), .groups = "drop")
kable(par_res, digits = 3)

# Cobertura empírica

#| label: tbl-cobertura
#| tbl-cap: "Cobertura empírica de los intervalos de predicción del acumulado. Entre paréntesis, intervalo exacto al 95 % para la proporción."
tc <- cob |>
  mutate(modelo = etiquetas_modelo[modelo],
         c80 = sprintf("%s (%s; %s)", num(cob80, 2), num(lo80, 2), num(hi80, 2)),
         c95 = sprintf("%s (%s; %s)", num(cob95, 2), num(lo95, 2), num(hi95, 2))) |>
  select(modelo, h, R, c80, c95)
kable(tc, col.names = c("Modelo", "h", "R", "Cobertura al 80 %", "Cobertura al 95 %"),
      align = "lrrrr")

## Contraste con bootstrap de residuos

#| label: bootstrap
#| message: false
#| warning: false
val_boot <- con_cache("resultados/val_boot.rds",
                      correr_validacion(P_base, M = M_BASE, bootstrap = TRUE,
                                        modelos = "sarima", verbose = FALSE))
cob_boot <- tabla_cobertura(val_boot$res)
kable(data.frame(h = cob$h[cob$modelo == "sarima"],
                 `Normal 80` = cob$cob80[cob$modelo == "sarima"],
                 `Bootstrap 80` = cob_boot$cob80,
                 `Normal 95` = cob$cob95[cob$modelo == "sarima"],
                 `Bootstrap 95` = cob_boot$cob95, check.names = FALSE),
      digits = 2, caption = "Cobertura del SARIMA con innovaciones normales y remuestreadas.")

# Prueba de Diebold y Mariano

#| label: tbl-dm
#| tbl-cap: "Diebold y Mariano corregida por horizonte. La columna final aplica la regla de decisión del proyecto."
td <- dmt |>
  mutate(referente = c(snaive = "Ingenuo estacional", ets = "ETS (AICc)")[referente],
         p = valor_p(p), mejora = ifelse(mejora, "Mejora", "No mejora"))
kable(td, digits = c(0, 0, 0, 3, 3, 2, 2, 0, 0), row.names = FALSE,
      col.names = c("h", "Referente", "R", "MASE SARIMA", "MASE referente", "Razón",
                    "DM*", "Valor p", "Decisión"))

#| label: chequeo-dm
#| tbl-cap: "Comprobación: valor p propio frente a forecast::dm.test (power = 1)."
kable(chequeo_dm(res), digits = 4)

## Fragilidad: ¿depende de tres orígenes?

#| label: tbl-fragilidad
#| tbl-cap: "Se retiran los 3 orígenes en que el SARIMA más gana y se repite la prueba."
fr <- fragilidad_dm(res, k = 3) |>
  mutate(referente = c(snaive = "Ingenuo estacional", ets = "ETS (AICc)")[referente],
         p_completo = valor_p(p_completo), p_sin_k = valor_p(p_sin_k))
kable(fr, digits = 3, col.names = c("h", "Referente", "Retirados", "Valor p (completo)",
                                    "Valor p (sin ellos)", "Razón MASE (completo)",
                                    "Razón MASE (sin ellos)"))

# Análisis de sensibilidad

# Cargar la base de IPC DANE
ipc_ancho <- read_excel("datos/crudos/anex-IPC-Indices-oct2026.xlsx")
meses <- c("Enero","Febrero","Marzo","Abril","Mayo","Junio","Julio","Agosto",
           "Septiembre","Octubre","Noviembre","Diciembre")

ipc_largo <- ipc_ancho |>
  pivot_longer(-Mes, names_to = "anio", values_to = "ipc") |>
  mutate(anio = as.integer(anio),
         mes  = match(trimws(Mes), meses),
         ipc  = as.numeric(gsub(",", ".", as.character(ipc)))) |>
  filter(!is.na(ipc)) |>
  select(anio, mes, ipc) |>
  arrange(anio, mes)

nrow(ipc_largo)        
anyNA(ipc_largo$mes)   
write.csv(ipc_largo, "datos/ipc.csv", row.names = FALSE)

ipc <- validar_ipc("datos/ipc.csv", fechas)
length(ipc)                                    # 174
ipc[fechas == as.Date("2023-12-01")]           # base del deflactor: 137,72

#| label: escenarios
#| message: false
#| warning: false
escenarios <- list(
  base         = list(),
  ventana_96   = list(W = 96),
  sin_2020     = list(excluir = seq(as.Date("2020-03-01"), as.Date("2020-08-01"), by = "month")),
  sin_jul_2025 = list(excluir = as.Date("2025-07-01"), excluir_sarima = "interpolar"),
  hasta_abr_26 = list(N = 172),
  lambda_m05   = list(lambda = -0.5),
  seas_det     = list(estacional = c(1, 0, 1), dummies_mensuales = TRUE)
)

# IPC (columnas: anio, mes, ipc), serie empalmada en base dic-2018 = 100.
# Si el archivo no está, se omite el escenario (y el informe debe decirlo).
ruta_ipc <- "datos/ipc.csv"
if (file.exists(ruta_ipc)) {
  ipc <- validar_ipc(ruta_ipc, fechas)
  escenarios$deflactado <- list(deflactar = list(ipc = ipc,
                                                 base = ipc[fechas == as.Date("2023-12-01")]))
} else {
  message("No hay datos/ipc.csv: se omite el escenario deflactado.")
}

# Un archivo de caché por escenario; los escenarios fallidos no se guardan.
esc_run <- escenarios[names(escenarios) != "base"]
sens <- lapply(setNames(names(esc_run), names(esc_run)), function(nm)
  con_cache(sprintf("resultados/val_%s.rds", nm),
            correr_escenarios(esc_run[nm], datos, X_full, M = M_SENS)[[nm]],
            valido = function(x) is.null(x$error)))
sens$base <- val                       # el escenario base ya se corrió con M_BASE trayectorias
sens <- sens[names(escenarios)]
fallidos <- names(sens)[vapply(sens, escenario_fallido, logical(1))]
if (length(fallidos)) for (nm in fallidos) message(nm, ": ", sens[[nm]]$error)
rs <- resumen_sensibilidad(sens)

P <- preparar_escenario("sin_jul_2025", datos, X_full,
                        excluir = as.Date("2025-07-01"), excluir_sarima = "interpolar")
for (T in P$T1 + 0:24) {
  idx <- seq_len(T)
  ytr <- interp_tr(P$y_ref[idx], P$fechas[1])
  s <- tryCatch(sim_sarima(P, idx, T, 200, ytr = ytr), error = function(e) NULL)
  cat(T, format(P$fechas[T], "%Y-%m"),
      if (is.null(s)) "ERROR" else sprintf("%.0f%% finitas", 100 * mean(is.finite(s$paths[1:3, ]))), "\n")
}

r_jul <- correr_escenarios(escenarios["sin_jul_2025"], datos, X_full, M = M_SENS)
r_jul$sin_jul_2025$error          # NULL = corrió bien

sens$sin_jul_2025 <- r_jul$sin_jul_2025
rs <- resumen_sensibilidad(sens)
unique(rs$escenario)

rs |> dplyr::filter(escenario %in% c("base", "sin_jul_2025", "deflactado"))

#| label: tbl-sensibilidad
#| tbl-cap: "Sensibilidad de la comparación SARIMA frente a cada referente. La última columna marca si la decisión difiere de la del escenario base."
ts_ <- rs |>
  mutate(referente = c(snaive = "Ingenuo estacional", ets = "ETS (AICc)")[referente],
         p = valor_p(p),
         mejora = ifelse(mejora, "Mejora", "No mejora"),
         cambia = ifelse(cambia, "Sí", "No")) |>
  select(escenario, h, referente, R, razon_MASE, p, mejora, cob95_sarima, cambia)
kable(ts_, digits = c(0, 0, 0, 0, 3, 0, 0, 2, 0), row.names = FALSE,
      col.names = c("Escenario", "h", "Referente", "R", "Razón MASE", "Valor p",
                    "Decisión", "Cobertura 95 % SARIMA", "¿Cambia?"))

#| label: resumen-cambios
#| results: asis
n_cambia <- sum(rs$cambia)
cat(sprintf("En %d de %d comparaciones (escenario, horizonte, referente) la decisión difiere de la del escenario base.",
            n_cambia, nrow(rs)))

#| label: tbl-sesgo
#| tbl-cap: "Sesgo medio del acumulado, 100 × (real − pronóstico) / real, en pesos corrientes (base) y constantes (deflactado). Un valor positivo indica que el método subestima."
sesgo <- bind_rows(lapply(c("base", "deflactado"), function(nm)
  sens[[nm]]$res |>
    filter(valido) |>
    group_by(modelo, h) |>
    summarise(sesgo = 100 * mean((real - pron) / real), .groups = "drop") |>
    mutate(escenario = nm)))
sesgo_de <- function(esc, mod, hh) sesgo$sesgo[sesgo$escenario == esc & sesgo$modelo == mod & sesgo$h == hh]

kable(tidyr::pivot_wider(sesgo |> mutate(modelo = etiquetas_modelo[modelo]),
                         names_from = escenario, values_from = sesgo),
      digits = 1, row.names = FALSE, col.names = c("Modelo", "h", "Base (%)", "Deflactado (%)"))

# Paso exploratorio

# Iteración 4: $D = 0$, $d = 1$ con variables mensuales

# Matriz de regresores con variables mensuales

mes_ent <- month(fecha_ent)
D_mes <- sapply(2:12, function(m) as.numeric(mes_ent == m))
colnames(D_mes) <- paste0("mes", sprintf("%02d", 2:12))

X4 <- cbind(as.matrix(X), D_mes)

# Errores de la regresión

errores_4 <- errores_regresion(w_obs, X4, D = 0, d = 1)
serie_e4 <- data.frame(t = seq_along(errores_4), fecha = fecha_ent[-1],
                       y = errores_4)
attr(serie_e4, "unidad") <- "log, D = 0, d = 1"
attr(serie_e4, "fuente") <- "Coljuegos"
cor_e4 <- graficar_correlaciones(errores_4, m = 36)
fuera_e4 <- which(abs(cor_e4$acf) > cor_e4$banda)

#| label: fig-iter4
#| fig-cap: "Logaritmo de la serie con diferencia ordinaria, descontado el efecto de los sorteos, de los pulsos y de las variables mensuales, con su ACF y PACF."
#| fig-width: 10
#| fig-height: 5
panel_diagnostico(graficar_serie(serie_e4, "Errores de la regresión con D = 0, d = 1"),
                  cor_e4)

# Estimación de la iteración 4

especificaciones_4 <- list(
  M1 = list(c(0, 1, 1), c(0, 0, 1)),
  M2 = list(c(0, 1, 1), c(1, 0, 0)),
  M3 = list(c(0, 1, 1), c(1, 0, 1)),
  M4 = list(c(0, 1, 2), c(0, 0, 1)),
  M5 = list(c(0, 1, 1), c(0, 0, 0))
)

fits_4 <- lapply(especificaciones_4, function(s)
  Arima(w_obs, order = s[[1]], seasonal = s[[2]], xreg = X4,
        include.drift = TRUE, method = "ML"))

tabla_4 <- resumen_modelos(fits_4, 4)
tabla_4$Raiz_MA <- sapply(fits_4, function(f) {
  r <- raices_inversas(f)
  r <- r[r$Polinomio %in% c("MA", "SMA"), "Modulo"]
  if (length(r) == 0) NA else max(r)
})
tabla_4 <- tabla_4[order(tabla_4$AICc), ]
tabla_4$Delta <- tabla_4$AICc - min(tabla_4$AICc)
mejor_4 <- tabla_4$Modelo[1]
fit_m4 <- fits_4[[mejor_4]]

#| label: tbl-iter4
#| tbl-cap: "Candidatos de la iteración 4 ($d = 1$, $D = 0$, con drift, sorteos, pulsos y variables mensuales). Δ es la diferencia de AICc frente al mejor. Raíz MA es el mayor módulo de las raíces inversas de los polinomios de media móvil."
kable(tabla_4[, c("Modelo", "Especificacion", "K", "AICc", "Delta", "BIC", "Signif",
                  "LB12", "LB24", "Raiz_MA")],
      row.names = FALSE, digits = c(0, 0, 0, 1, 1, 1, 0, 3, 3, 3),
      col.names = c("Modelo", "Especificación", "K", "AICc", "Δ", "BIC",
                    "Coef. signif.", "LB(12) p", "LB(24) p", "Raíz MA"))

coef_i4 <- tabla_coeficientes(fit_m4)
raices_m4 <- raices_inversas(fit_m4)
b4 <- coef(fit_m4)
V4 <- vcov(fit_m4)
idx_mes <- grep("^mes", names(b4))
wald_mes <- as.numeric(t(b4[idx_mes]) %*% solve(V4[idx_mes, idx_mes]) %*% b4[idx_mes])
p_wald_mes <- pchisq(wald_mes, df = length(idx_mes), lower.tail = FALSE)

#| label: tbl-m4
#| tbl-cap: "Coeficientes del mejor candidato de la iteración 4, con sorteos, pulsos y variables mensuales."
kable(tabla_coef(fit_m4), digits = 4, row.names = FALSE,
      col.names = c("Término", "Estimación", "EE", "z", "Valor p", "Lím. inf. 95 %",
                    "Lím. sup. 95 %"))

#Diagnóstico del mejor modelo de la iteración 4

lb_m4 <- prueba_ljung_box(fit_m4)
e_m4 <- na.omit(residuos_modelo(fit_m4))
jb_m4 <- tseries::jarque.bera.test(e_m4)
sw_m4 <- shapiro.test(e_m4)

z_m4 <- residuos_modelo(fit_m4) / sqrt(fit_m4$sigma2)
atipicos_m4 <- data.frame(Mes = fecha_ent, z = z_m4) |>
  filter(!is.na(z), abs(z) > 2.5)

#| label: fig-residuos-m4
#| fig-cap: "Residuos estandarizados del mejor modelo de la iteración 4, su ACF y su gráfico cuantil-cuantil."
#| fig-width: 10
#| fig-height: 7
datos_res4 <- data.frame(fecha = fecha_ent, z = z_m4)
g_res4 <- ggplot(datos_res4, aes(fecha, z)) +
  geom_hline(yintercept = c(-2.5, 0, 2.5), linetype = c("dashed", "solid", "dashed"),
             color = "grey50") +
  geom_line(color = "purple", na.rm = TRUE) +
  geom_point(color = "purple", size = 0.8, na.rm = TRUE) +
  labs(x = "Fecha", y = "Residuo estandarizado") +
  theme_minimal()
cor_res4 <- graficar_correlaciones(z_m4, m = 36)
g_qq4 <- ggplot(data.frame(z = as.numeric(na.omit(z_m4))), aes(sample = z)) +
  stat_qq(color = "purple") +
  stat_qq_line(color = "grey40") +
  labs(x = "Cuantil teórico", y = "Cuantil muestral") +
  theme_minimal()
g_res4 / (cor_res4$grafico[[1]] | g_qq4)

#| label: tbl-lb-m4
#| tbl-cap: "Pruebas sobre los residuos del mejor modelo de la iteración 4."
tabla_diag4 <- rbind(
  data.frame(Prueba = paste0("Ljung-Box, ", lb_m4$Rezagos, " rezagos"),
             Estadistico = lb_m4$Estadistico, gl = lb_m4$gl, Valor_p = lb_m4$Valor_p),
  data.frame(Prueba = "Jarque-Bera", Estadistico = unname(jb_m4$statistic), gl = 2,
             Valor_p = jb_m4$p.value),
  data.frame(Prueba = "Shapiro-Wilk", Estadistico = unname(sw_m4$statistic), gl = NA,
             Valor_p = sw_m4$p.value)
)
kable(tabla_diag4, digits = 3, row.names = FALSE,
      col.names = c("Prueba", "Estadístico", "gl", "Valor p"))

## Efecto de los pulsos

tc_p <- coef_m6[grepl("^pulso", coef_m6$Termino), ]
i_pulso <- match(meses_2020, fecha_ent)
w_p <- as.numeric(w_obs)[i_pulso]
y_p <- y_obs[i_pulso]

# Valor esperado sin la interrupción: se quita el pulso en la escala transformada
y_esp   <- InvBoxCox(w_p - tc_p$Estimacion, lambda_nacional)
y_esp_i <- InvBoxCox(w_p - tc_p$Ls, lambda_nacional)   # límite con menor pérdida
y_esp_s <- InvBoxCox(w_p - tc_p$Li, lambda_nacional)   # límite con mayor pérdida

tabla_pulsos <- data.frame(
  Mes      = sapply(meses_2020, mes_texto),
  Razon    = 100 * razon$Razon[month(meses_2020)],
  Esperado = y_esp,
  Efecto   = 100 * (y_p / y_esp - 1),
  Efecto_i = 100 * (y_p / y_esp_s - 1),
  Efecto_s = 100 * (y_p / y_esp_i - 1),
  Valor_p  = valor_p(tc_p$Valor_p)
)
perdida_pulsos <- sum(y_esp - y_p)

#| label: tbl-pulsos
#| tbl-cap: "Efecto de los pulsos de 2020 en M6. Razón es la venta del mes como porcentaje de la del mismo mes de 2019. Esperado son las ventas sin la interrupción, en millones de pesos corrientes. Efecto es la variación de las ventas frente a lo esperado, con su intervalo al 95 %."
kable(tabla_pulsos, row.names = FALSE, digits = c(0, 0, 0, 1, 1, 1, 0),
      col.names = c("Mes", "Razón (%)", "Esperado", "Efecto (%)", "Lím. inf. 95 %",
                    "Lím. sup. 95 %", "Valor p"))

## Contrafactual sin interrupción

i_int <- which(fecha_ent >= as.Date("2020-03-01") & fecha_ent <= as.Date("2020-08-01"))
i_pre <- which(fecha_ent == as.Date("2020-02-01"))

w_pre <- window(w_obs, end = c(2020, 2))
fit_pre <- Arima(w_pre, order = c(0, 1, 1), seasonal = c(1, 1, 1),
                 xreg = as.matrix(X[seq_len(i_pre), "sorteos", drop = FALSE]),
                 method = "ML")
pron_pre <- forecast(fit_pre, h = length(i_int), level = 95,
                     xreg = as.matrix(X[i_int, "sorteos", drop = FALSE]))

y_real <- ifelse(is.na(y_obs[i_int]), 0, y_obs[i_int])
cf <- data.frame(
  fecha = fecha_ent[i_int],
  real  = y_real,
  esp   = InvBoxCox(as.numeric(pron_pre$mean), lambda_nacional),
  esp_i = InvBoxCox(as.numeric(pron_pre$lower), lambda_nacional),
  esp_s = InvBoxCox(as.numeric(pron_pre$upper), lambda_nacional)
)
cf$perdida <- cf$esp - cf$real
cf$efecto  <- 100 * (cf$real / cf$esp - 1)

perdida_total <- sum(cf$perdida)
pct_total <- 100 * perdida_total / sum(cf$esp)

#| label: tbl-contrafactual
#| tbl-cap: "Ventas observadas y ventas esperadas sin la interrupción, estimadas con M6 ajustado hasta febrero de 2020, en millones de pesos corrientes. El intervalo del esperado es al 95 %. En abril no hubo sorteos y las ventas son cero."
kable(data.frame(Mes = sapply(cf$fecha, mes_texto), Real = cf$real, Esperado = cf$esp,
                 Li = cf$esp_i, Ls = cf$esp_s, Perdida = cf$perdida, Efecto = cf$efecto),
      row.names = FALSE, digits = c(0, 0, 0, 0, 0, 0, 1),
      col.names = c("Mes", "Real", "Esperado", "Lím. inf. 95 %", "Lím. sup. 95 %",
                    "Pérdida", "Efecto (%)"))

#| label: fig-contrafactual
#| fig-cap: "Ventas observadas y ventas esperadas sin la interrupción de 2020 (línea discontinua), con su intervalo al 95 %. Millones de pesos corrientes."
#| fig-width: 9
#| fig-height: 4
v_graf <- fecha_ent >= as.Date("2019-01-01") & fecha_ent <= as.Date("2021-03-01")
datos_v <- data.frame(fecha = fecha_ent[v_graf],
                      y = ifelse(is.na(y_obs[v_graf]) | y_obs[v_graf] == 0, NA, y_obs[v_graf]))
ggplot() +
  geom_ribbon(data = cf, aes(fecha, ymin = esp_i, ymax = esp_s), fill = "purple", alpha = 0.15) +
  geom_line(data = cf, aes(fecha, esp), color = "purple", linetype = "dashed") +
  geom_line(data = datos_v, aes(fecha, y), color = "grey20", na.rm = TRUE) +
  geom_point(data = datos_v, aes(fecha, y), color = "grey20", size = 1, na.rm = TRUE) +
  labs(
    title = "Ventas observadas y escenario contrafactual sin interrupción (2020)",
    x = "Fecha",
    y = "Ventas (millones de pesos corrientes)"
  )+
  theme_minimal()

# Pronóstico del acumulado con el ingenuo estacional
# Error del ingenuo y supuestos del intervalo gaussiano

M_pron <- 5000
excluir_2020 <- TRUE   # decisión declarada: no se usan errores que tocan marzo a agosto de 2020
T_ent <- length(y_obs)
afect <- fecha_ent >= as.Date("2020-03-01") & fecha_ent <= as.Date("2020-08-01")
real_n <- validacion_nacional$ventas_mill[1:6]

# Errores del ingenuo del acumulado en el entrenamiento: S_h(t) - S_h(t - 12)
errores_ing <- function(h) {
  S <- as.numeric(stats::filter(y_obs, rep(1, h), sides = 1))
  A <- as.numeric(stats::filter(as.numeric(afect), rep(1, h), sides = 1)) > 0
  t <- (h + 12):T_ent
  e <- S[t] - S[t - 12]
  ok <- !is.na(e)
  if (excluir_2020) ok <- ok & !(A[t] | A[t - 12])
  data.frame(t = t, e = e, nivel = S[t - 12])[ok, ]
}

# Pronóstico del acumulado: lo vendido en los mismos h meses del año anterior
pron_ing <- function(h) sum(y_obs[(T_ent - 12 + 1):(T_ent - 12 + h)])

e3 <- errores_ing(3); e6 <- errores_ing(6)

# Diferencias estacionales mensuales (innovaciones del ingenuo)
d_mens <- y_obs[13:T_ent] - y_obs[1:(T_ent - 12)]
ok_m <- !(afect[13:T_ent] | afect[1:(T_ent - 12)]) & !is.na(d_mens)
lb_ing <- Box.test(d_mens[ok_m], lag = 12, type = "Ljung-Box")

sw3 <- shapiro.test(e3$e);  sw6 <- shapiro.test(e6$e)
het3 <- cor.test(abs(e3$e), e3$nivel, method = "spearman", exact = FALSE)
het6 <- cor.test(abs(e6$e), e6$nivel, method = "spearman", exact = FALSE)

tabla_sup_n <- data.frame(
  Supuesto = c("Innovaciones mensuales incorrelacionadas",
               "Errores del acumulado normales (h = 3)",
               "Errores del acumulado normales (h = 6)",
               "Varianza constante (h = 3)", "Varianza constante (h = 6)"),
  Prueba = c("Ljung-Box, 12 rezagos", "Shapiro-Wilk", "Shapiro-Wilk",
             "Spearman entre el error absoluto y el nivel",
             "Spearman entre el error absoluto y el nivel"),
  Estadistico = c(unname(lb_ing$statistic), unname(sw3$statistic), unname(sw6$statistic),
                  unname(het3$estimate), unname(het6$estimate)),
  Valor_p = c(lb_ing$p.value, sw3$p.value, sw6$p.value, het3$p.value, het6$p.value)
)
tabla_sup_n$Conclusion <- ifelse(tabla_sup_n$Valor_p > 0.05, "No se rechaza", "Se rechaza")
tabla_sup_n$Valor_p <- valor_p(tabla_sup_n$Valor_p)

#| label: tbl-supuestos-ing
#| tbl-cap: "Verificación de los supuestos del intervalo gaussiano del ingenuo estacional. Los errores del acumulado se calculan en el entrenamiento como $S_h(t) - S_h(t-12)$, sin los que tocan marzo a agosto de 2020."
kable(tabla_sup_n, row.names = FALSE, digits = c(0, 0, 2, 0, 0),
      col.names = c("Supuesto", "Prueba", "Estadístico", "Valor p", "Conclusión"))

# Pronóstico del acumulado a 3 y a 6 meses

set.seed(2026)
res_ing <- do.call(rbind, lapply(c(3, 6), function(h) {
  d <- errores_ing(h)
  p <- pron_ing(h)
  s <- sd(d$e)
  eb <- sample(d$e - mean(d$e), M_pron, replace = TRUE)   # residuos centrados
  data.frame(h = h, n_err = nrow(d), Real = sum(real_n[1:h]), Pron = p,
             g80_i = p + qnorm(0.10) * s,  g80_s = p + qnorm(0.90) * s,
             g95_i = p + qnorm(0.025) * s, g95_s = p + qnorm(0.975) * s,
             b95_i = unname(quantile(p + eb, 0.025)),
             b95_s = unname(quantile(p + eb, 0.975)),
             sesgo_pct = 100 * mean(d$e) / mean(d$nivel))
}))
res_ing$razon_ancho <- (res_ing$b95_s - res_ing$b95_i) / (res_ing$g95_s - res_ing$g95_i)

#| label: tbl-pron-ing
#| tbl-cap: "Pronóstico del acumulado con el ingenuo estacional, en millones de pesos corrientes, con intervalos gaussianos al 80 y al 95 % y banda al 95 % por bootstrap de residuos. Real son las ventas observadas en los meses reservados."
kable(res_ing[, c("h", "Real", "Pron", "g80_i", "g80_s", "g95_i", "g95_s", "b95_i",
                  "b95_s", "razon_ancho")],
      row.names = FALSE, digits = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 2),
      col.names = c("h", "Real", "Pronóstico", "Gauss 80 % inf.", "Gauss 80 % sup.",
                    "Gauss 95 % inf.", "Gauss 95 % sup.", "Boot. 95 % inf.",
                    "Boot. 95 % sup.", "Razón de anchos"))

#| label: fig-pron-ing
#| fig-cap: "Pronóstico del acumulado con el ingenuo estacional (punto morado), intervalo gaussiano al 95 % (morado), banda al 95 % por bootstrap (gris) y ventas reales (punto hueco). Millones de pesos corrientes."
#| fig-width: 8
#| fig-height: 3.8
datos_f <- res_ing
datos_f$h_lab <- paste0("h = ", datos_f$h, " meses")
ggplot(datos_f) +
  geom_errorbar(aes(x = 0.9, ymin = g95_i, ymax = g95_s, color = "Gaussiano 95 %"), width = 0.08) +
  geom_errorbar(aes(x = 1.1, ymin = b95_i, ymax = b95_s, color = "Bootstrap 95 %"), width = 0.08) +
  geom_point(aes(x = 1, y = Pron), color = "purple", size = 2.5) +
  geom_point(aes(x = 1, y = Real), shape = 1, size = 3) +
  facet_wrap(~ h_lab, scales = "free_y") +
  scale_x_continuous(limits = c(0.7, 1.3), breaks = NULL) +
  scale_color_manual(values = c("Gaussiano 95 %" = "purple", "Bootstrap 95 %" = "grey40")) +
  labs(x = NULL, y = "Ventas acumuladas (millones de pesos corrientes)", color = NULL) +
  theme_minimal() + theme(legend.position = "bottom")

# Contraste con el SARIMA

tabla_acum <- val$res |>
  filter(modelo == "sarima", origen == div$t1) |>
  arrange(h) |>
  transmute(h, Real = real, Pron = pron, g_i = l95, g_s = u95)

stopifnot(identical(tabla_acum$h, res_ing$h),
          isTRUE(all.equal(tabla_acum$Real, res_ing$Real)))

#| eval: !expr exists("tabla_acum") && exists("res_ing")
#| label: tbl-contraste
#| tbl-cap: "Comparación de los pronósticos acumulados y del ancho de los intervalos al 95 % del ingenuo estacional y del SARIMA con sorteos, en millones de pesos corrientes."

kable(
  data.frame(
    Horizonte = res_ing$h,
    Real = res_ing$Real,
    Ingenuo = res_ing$Pron,
    Ancho_ingenuo = res_ing$g95_s - res_ing$g95_i,
    SARIMA = tabla_acum$Pron,
    Ancho_SARIMA = tabla_acum$g_s - tabla_acum$g_i
  ),
  row.names = FALSE,
  digits = 0,
  col.names = c(
    "Horizonte",
    "Valor real",
    "Pronóstico ingenuo",
    "Ancho intervalo ingenuo",
    "Pronóstico SARIMA",
    "Ancho intervalo SARIMA"
  )
)


#| include: false
err_ing <- res_ing$Pron - res_ing$Real
err_sar <- tabla_acum$Pron - tabla_acum$Real
ancho_ing <- res_ing$g95_s - res_ing$g95_i
ancho_sar <- tabla_acum$g_s - tabla_acum$g_i
cmp_ancho <- function(i) if (ancho_sar[i] < ancho_ing[i]) "más angosto" else "más ancho"


# Pronóstico con fecha de corte y horizonte configurables

params <- list(
  fecha_corte = as.Date("2026-06-01"),
  origen = 144,
  horizonte = 6
)

#| label: tbl-pronostico-configurable
#| tbl-cap: "Pronóstico mensual con el ingenuo estacional desde la fecha de corte, en millones de pesos corrientes, con intervalos gaussianos al 80 y al 95 %."
base_pronostico <- read.csv("datos/procesados/base_filtrada.csv") |>
  mutate(fecha = as.Date(sprintf("%04d-%02d-01", anio, mes))) |>
  arrange(fecha)

fecha_corte <- as.Date(params$fecha_corte)
horizonte <- as.integer(params$horizonte)

stopifnot(
  !is.na(fecha_corte),
  fecha_corte %in% base_pronostico$fecha,
  horizonte >= 1, horizonte <= 12
)

datos_corte <- base_pronostico |> filter(fecha <= fecha_corte)
y_c <- datos_corte$ventas_mill
y_c[datos_corte$fecha == as.Date("2020-04-01")] <- 0
n_c <- length(y_c)
fechas_futuras <- seq(fecha_corte, by = "month", length.out = horizonte + 1)[-1]

# Errores del ingenuo antes del corte, sin los que tocan marzo a agosto de 2020
afect_c <- datos_corte$fecha >= as.Date("2020-03-01") &
  datos_corte$fecha <= as.Date("2020-08-01")
d12_c <- y_c[13:n_c] - y_c[1:(n_c - 12)]
s12_c <- sd(d12_c[!(afect_c[13:n_c] | afect_c[1:(n_c - 12)])])

pron_mes <- y_c[n_c - 12 + seq_len(horizonte)]
resultados_pronostico <- data.frame(
  fecha = fechas_futuras,
  pronostico = pron_mes,
  li_80 = pron_mes + qnorm(0.10) * s12_c,
  ls_80 = pron_mes + qnorm(0.90) * s12_c,
  li_95 = pron_mes + qnorm(0.025) * s12_c,
  ls_95 = pron_mes + qnorm(0.975) * s12_c
)
real_futuro <- base_pronostico$ventas_mill[match(fechas_futuras, base_pronostico$fecha)]

tabla_pron <- data.frame(Mes = sapply(fechas_futuras, mes_texto), resultados_pronostico[, -1])
nombres_pron <- c("Mes", "Pronóstico", "LI 80 %", "LS 80 %", "LI 95 %", "LS 95 %")
if (any(!is.na(real_futuro))) {
  tabla_pron$Real <- real_futuro
  nombres_pron <- c(nombres_pron, "Real")
}
kable(tabla_pron, digits = 0, row.names = FALSE, format.args = list(big.mark = "."),
      col.names = nombres_pron)

#| label: tbl-acumulado-configurable
#| tbl-cap: "Pronóstico del acumulado con el ingenuo estacional y renta esperada para salud con la tarifa del 12 %, en millones de pesos corrientes."
S_c <- as.numeric(stats::filter(y_c, rep(1, horizonte), sides = 1))
A_c <- as.numeric(stats::filter(as.numeric(afect_c), rep(1, horizonte), sides = 1)) > 0
t_c <- (horizonte + 12):n_c
e_acum <- S_c[t_c] - S_c[t_c - 12]
s_acum <- sd(e_acum[!is.na(e_acum) & !(A_c[t_c] | A_c[t_c - 12])])

pron_acum <- sum(pron_mes)
acum <- c(pron = pron_acum,
          li_80 = pron_acum + qnorm(0.10) * s_acum, ls_80 = pron_acum + qnorm(0.90) * s_acum,
          li_95 = pron_acum + qnorm(0.025) * s_acum, ls_95 = pron_acum + qnorm(0.975) * s_acum)

kable(data.frame(Concepto = c("Ventas acumuladas", "Renta para salud (12 %)"),
                 rbind(acum, 0.12 * acum)),
      digits = 0, row.names = FALSE, format.args = list(big.mark = "."),
      col.names = c("", "Pronóstico", "LI 80 %", "LS 80 %", "LI 95 %", "LS 95 %"))

#| label: fig-pronostico-configurable
#| fig-cap: "Ventas mensuales nacionales desde 2021 (gris) y pronóstico del ingenuo estacional (morado) con sus intervalos al 80 y al 95 %. La línea discontinua marca la fecha de corte."
#| fig-width: 10
#| fig-height: 5
datos_grafico <- datos_corte |>
  filter(!is.na(ventas_mill), fecha >= as.Date("2021-01-01"))

ggplot() +
  geom_line(data = datos_grafico, aes(x = fecha, y = ventas_mill), color = "grey40") +
  geom_ribbon(data = resultados_pronostico, aes(x = fecha, ymin = li_95, ymax = ls_95),
              fill = "plum", alpha = 0.35) +
  geom_ribbon(data = resultados_pronostico, aes(x = fecha, ymin = li_80, ymax = ls_80),
              fill = "purple", alpha = 0.25) +
  geom_line(data = resultados_pronostico, aes(x = fecha, y = pronostico),
            color = "purple", linewidth = 1) +
  geom_point(data = resultados_pronostico, aes(x = fecha, y = pronostico),
             color = "purple", size = 1.5) +
  geom_vline(xintercept = fecha_corte, linetype = "dashed") +
  labs(subtitle = paste0("Fecha de corte: ", mes_texto(fecha_corte),
                         ". Horizonte: ", horizonte, " meses"),
       x = "Fecha", y = "Ventas (millones de pesos corrientes)") +
  theme_minimal()

#| include: false
i_max <- which.max(resultados_pronostico$pronostico)
i_min <- which.min(resultados_pronostico$pronostico)

# Pronóstico por lotería

#| label: tbl-reparto
#| tbl-cap: "Pronóstico del acumulado por lotería con el ingenuo estacional, en millones de pesos corrientes. El intervalo al 95 % reparte el intervalo nacional. El error de la participación es el error relativo medio de usar la participación de un año para el siguiente."
lot_mes <- read.csv("datos/procesados/ventas_por_loteria_mes.csv") |>
  mutate(fecha = as.Date(sprintf("%04d-%02d-01", anio, mes))) |>
  filter(fecha <= fecha_corte)

completos <- lot_mes |>
  group_by(fecha) |>
  summarise(n = sum(!is.na(ventas) & ventas > 0), .groups = "drop") |>
  filter(n == 14) |>
  pull(fecha)
ultimos_12 <- tail(sort(completos), 12)

part_corte <- lot_mes |>
  filter(fecha %in% ultimos_12) |>
  group_by(loteria) |>
  summarise(ventas = sum(ventas), .groups = "drop") |>
  mutate(part = ventas / sum(ventas))

# Estabilidad: participación anual en los años con los 12 meses completos
anios_ok <- lot_mes |>
  distinct(anio, fecha) |>
  group_by(anio) |>
  summarise(ok = n() == 12 & all(fecha %in% completos), .groups = "drop") |>
  filter(ok) |>
  pull(anio)

error_part <- lot_mes |>
  filter(anio %in% anios_ok) |>
  group_by(anio, loteria) |>
  summarise(ventas = sum(ventas), .groups = "drop") |>
  group_by(anio) |>
  mutate(part = ventas / sum(ventas)) |>
  group_by(loteria) |>
  arrange(anio, .by_group = TRUE) |>
  mutate(ape = abs(part - lag(part)) / part,
         seguido = anio - lag(anio) == 1) |>
  summarise(error = 100 * mean(ape[seguido %in% TRUE]), .groups = "drop")

reparto <- part_corte |>
  left_join(error_part, by = "loteria") |>
  transmute(Loteria = unname(nombres_loteria[loteria]),
            part = 100 * part,
            pron = part / 100 * pron_acum,
            li_95 = part / 100 * acum[["li_95"]],
            ls_95 = part / 100 * acum[["ls_95"]],
            salud = 0.12 * pron,
            error) |>
  arrange(desc(part))

kable(reparto, digits = c(0, 1, 0, 0, 0, 0, 1), row.names = FALSE,
      format.args = list(big.mark = "."),
      col.names = c("Lotería", "Participación (%)", "Pronóstico", "LI 95 %", "LS 95 %",
                    "Renta para salud", "Error de la participación (%)"))








