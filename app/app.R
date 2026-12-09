# app/app.R
# Aplicación Shiny del trabajo final de Series de Tiempo (UNAL Medellín).
# Recibe la fecha de corte y el horizonte, calcula el pronóstico del acumulado de
# ventas de lotería tradicional (SARIMA con sorteos, ETS por AICc e ingenuo
# estacional) con intervalos, y muestra su lectura según la regla del proyecto.
#
# Estructura de la carpeta app/:
#   app.R                      este archivo
#   R/motor.R                  cálculo (simulación de los tres modelos)
#   R/lectura.R                texto de la lectura
#   datos/serie_app.csv        ventas observadas
#   datos/regresores_app.csv   sorteos y pulsos (incluye meses futuros)
#   datos/validacion_base.rds  resultados de la validación
# Los tres últimos archivos los genera scripts/preparar_datos_app.R.

library(shiny)
library(forecast)
library(ggplot2)
library(lubridate)

source("motor.R",   local = TRUE)
source("lectura.R", local = TRUE)

M_APP         <- 1000     # trayectorias simuladas por modelo (la validación usó 5.000)
TASA_DERECHOS <- 0.12     # renta mínima en operación directa (Ley 643 de 2001, art. 6)

D   <- cargar_datos_app("datos")
VAL <- readRDS("datos/validacion_base.rds")

meses_es <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
              "agosto", "septiembre", "octubre", "noviembre", "diciembre")
etiqueta_mes <- function(f) sprintf("%s de %d", meses_es[month(f)], year(f))

# Fechas de corte permitidas: desde diciembre de 2023 (primer origen de la validación, con
# 144 meses de entrenamiento) hasta el último mes con datos. La lectura se apoya en esa validación.
cortes <- D$fechas[D$fechas >= as.Date("2023-12-01") & D$fechas <= D$fechas[D$N]]
opciones_corte <- setNames(as.character(cortes), etiqueta_mes(cortes))

#  Interfaz 
ui <- fluidPage(
  titlePanel("Pronóstico de ventas de lotería tradicional: acumulado a 3 y 6 meses"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("corte", "1. Fecha de corte (último mes con datos que se usa)",
                  choices = opciones_corte, selected = "2025-12-01"),
      radioButtons("h", "2. Horizonte", choices = c("3 meses" = "3", "6 meses" = "6"),
                   selected = "3", inline = TRUE),
      radioButtons("nivel", "3. Nivel del intervalo", choices = c("80 %" = "80", "95 %" = "95"),
                   selected = "95", inline = TRUE),
      actionButton("go", "Calcular pronóstico", class = "btn-primary"),
      hr(),
      helpText("Al cambiar la fecha de corte, pulse «Calcular pronóstico» (tarda unos segundos).",
               "El horizonte y el nivel del intervalo se actualizan al instante."),
      helpText("Datos: Coljuegos, Datos Abiertos. Ventas en millones de pesos corrientes,",
               "enero de 2012 a junio de 2026.")
    ),
    mainPanel(
      width = 9,
      uiOutput("aviso"),
      uiOutput("lectura"),
      plotOutput("grafico", height = "280px"),
      tableOutput("tabla"),
      uiOutput("notas")
    )
  )
)

# Servidor 
server <- function(input, output, session) {

  cache <- new.env()     # guarda las simulaciones por fecha de corte

  # La simulación depende solo de la fecha de corte y se recalcula al pulsar el botón.
  sims <- eventReactive(input$go, {
    i_corte <- match(as.Date(input$corte), D$fechas)
    validate(need(!is.na(i_corte), "Fecha de corte no válida."))
    clave <- as.character(i_corte)
    if (is.null(cache[[clave]])) {
      withProgress(message = "Calculando el pronóstico", value = 0, {
        cache[[clave]] <- simular_modelos(i_corte, D$P, M = M_APP,
          paso = function(v, d) setProgress(value = v, detail = d))
      })
    }
    cache[[clave]]
  }, ignoreNULL = FALSE)

  # El acumulado a h meses y el nivel se resumen al instante a partir de la simulación.
  resumen <- reactive({
    s <- sims()
    h <- as.integer(input$h)
    r <- resumir_acumulado(s, h, D$y_all, D$N, D$fechas)
    r$h        <- h
    r$sim      <- s
    r$decision <- decision_horizonte(VAL, h)
    r$periodo  <- sprintf("%s a %s", etiqueta_mes(D$fechas[s$T + 1]),
                          etiqueta_mes(D$fechas[s$T + h]))
    r
  })

  output$aviso <- renderUI({
    r <- resumen()
    avisos <- list()
    if (r$sim$fecha_corte >= as.Date("2026-05-01"))
      avisos <- c(avisos, list(div(class = "alert alert-warning",
        "Mayo y junio de 2026 no incluyen las ventas del Quindío (13 de 14 loterías): ",
        "los últimos meses de la serie están subestimados en cerca de 2,5 %, y el pronóstico también.")))
    if (is.na(r$obs))
      avisos <- c(avisos, list(div(class = "alert alert-info",
        "Los meses a pronosticar aún no tienen datos: es un pronóstico a futuro.")))
    tagList(avisos)
  })

  output$lectura <- renderUI({
    r <- resumen()
    l <- redactar_lectura(r$h, VAL, r$decision)
    tagList(
      h4(paste0("Pronóstico del acumulado de ", r$periodo,
                " (corte: ", etiqueta_mes(r$sim$fecha_corte), ")")),
      div(class = "alert alert-success", strong(l$titulo)),
      lapply(l$cuerpo, function(x) p(x))
    )
  })

  output$grafico <- renderPlot({
    r <- resumen()
    t <- r$tabla
    t$lo  <- t[[paste0("l", input$nivel)]]
    t$hi  <- t[[paste0("u", input$nivel)]]
    t$etiqueta <- factor(etiquetas_modelo[t$modelo], levels = rev(etiquetas_modelo))
    t$rec <- t$modelo == r$decision$recomendado

    p <- ggplot(t, aes(y = etiqueta)) +
      geom_linerange(aes(xmin = lo, xmax = hi, color = rec), linewidth = 4, alpha = 0.35) +
      geom_point(aes(x = punto, color = rec), size = 3.5) +
      scale_color_manual(values = c("TRUE" = "purple4", "FALSE" = "grey45"), guide = "none") +
      scale_x_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
      scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
      labs(x = "Ventas acumuladas (millones de pesos corrientes)", y = NULL,
           title = paste0("Ventas acumuladas de ", r$periodo),
           subtitle = paste0("Punto e intervalo al ", input$nivel,
                             " %. En morado, el método recomendado.")) +
      theme_minimal(base_size = 13)

    if (!is.na(r$obs))
      p <- p + geom_vline(xintercept = r$obs, linetype = "dashed") +
        annotate("text", x = r$obs, y = 3.5, label = "Observado", hjust = -0.1, size = 3.8)
    p
  })

  output$tabla <- renderTable({
    r <- resumen()
    t <- r$tabla
    lo <- t[[paste0("l", input$nivel)]]
    hi <- t[[paste0("u", input$nivel)]]
    out <- data.frame(
      "Método" = paste0(etiquetas_modelo[t$modelo],
                        ifelse(t$modelo == r$decision$recomendado, "  (recomendado)", "")),
      "Pronóstico (millones de pesos)" = fmt(t$punto),
      "Intervalo" = paste0(fmt(lo), " a ", fmt(hi)),
      "Derechos de explotación (12 %)" = fmt(TASA_DERECHOS * t$punto),
      check.names = FALSE, stringsAsFactors = FALSE)
    if (!is.na(r$obs)) {
      out[["¿Contiene el observado?"]] <- ifelse(r$obs >= lo & r$obs <= hi, "Sí", "No")
    }
    out
  }, striped = TRUE)

  output$notas <- renderUI({
    r <- resumen()
    obs_txt <- if (!is.na(r$obs))
      paste0(" Línea punteada: acumulado observado (", fmt(r$obs), " millones).") else ""
    tags$small(class = "text-muted",
      p(paste0("SARIMA y ETS: intervalos por simulación de ", fmt(M_APP), " trayectorias, con ",
               "innovaciones normales y parámetros estimados tomados como verdaderos (no incluyen ",
               "la incertidumbre de estimación). ETS seleccionado por AICc en este corte: ",
               r$sim$ets_spec, ".", obs_txt)),
      p(paste0("Ingenuo estacional: pronóstico igual a lo vendido en los mismos meses del año anterior; ",
               "intervalo gaussiano con los errores del ingenuo sobre el acumulado en el entrenamiento (",
               r$ing$n_err, " errores, sin los que tocan marzo a agosto de 2020). Supone errores normales ",
               "y de varianza constante, supuestos que la verificación en el entrenamiento no cumple del todo: ",
               "es una aproximación de la incertidumbre.")),
      p("Derechos de explotación: 12 % del pronóstico, bajo los supuestos de que los ingresos ",
        "brutos equivalen a las ventas y de que la lotería se opera directamente. La cifra es ",
        "nacional: cada secretaría recibe los derechos de su propia lotería, es decir, la ",
        "participación de esa lotería en el total (sección 3 del informe)."),
      p("Pronóstico del acumulado de ventas, no de ingresos por derechos de explotación ni de ",
        "impuestos; los excedentes y los impuestos no se modelan.")
    )
  })
}

shinyApp(ui, server)
