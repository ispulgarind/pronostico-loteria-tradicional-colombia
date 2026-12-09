# Pronóstico de ventas de lotería tradicional en Colombia

**Comparación de SARIMA con calendario de sorteos, ETS e ingenuo estacional para el acumulado de 3 y 6 meses**

Trabajo final de *Series de Tiempo Univariadas* (código 3009297), Pregrado en Estadística, Universidad Nacional de Colombia, sede Medellín. Semestre 2026-II. Profesor: Juan Pablo Valencia Arango.

---

## Introducción

Este repositorio contiene el código, los datos y los documentos de un estudio de pronóstico de las **ventas mensuales nacionales del juego de lotería tradicional en Colombia**, publicadas por Coljuegos entre enero de 2012 y junio de 2026 (174 meses).

El propósito es evaluar, con evidencia fuera de muestra, si un modelo SARIMA que incorpora el número de sorteos del mes como covariable pronostica mejor las ventas acumuladas de los próximos 3 y 6 meses que dos referentes: un modelo ETS seleccionado mediante AICc y el método ingenuo estacional. El análisis se orienta a la programación de los ingresos derivados de la renta de la lotería destinados a salud.

## Pregunta de investigación

> ¿En qué medida un modelo SARIMA con el número de sorteos mensual como covariable mejora el pronóstico de las ventas mensuales nacionales de lotería tradicional, en millones de pesos corrientes, acumuladas en los próximos 3 y 6 meses, medido con MASE y evaluando la cobertura empírica de sus intervalos al 80 y al 95 %, frente al ingenuo estacional y al modelo ETS seleccionado mediante el criterio de información AICc?

## Contexto

- **Qué es el juego.** La lotería tradicional es un arbitrio rentístico de los departamentos y del Distrito Capital, que la administran mediante empresas industriales y comerciales del Estado (Ley 643 de 2001, arts. 12 y 14). Sus recursos se destinan a la salud.
- **Qué llega a salud.** Cuando la lotería la opera directamente la empresa del Estado, la renta es el 12 % de los ingresos brutos más los excedentes de la operación (art. 6); si la opera un tercero, los derechos de explotación son como mínimo el 17 % (Decreto 1068 de 2015, art. 2.7.1.5.1). Se giran al fondo de salud dentro de los diez primeros días hábiles del mes siguiente (art. 12). A ello se suman el impuesto a los ganadores y el de las loterías foráneas (art. 48).
- **Vacío que atiende el trabajo.** Quien programa el gasto del trimestre y del semestre necesita estimar el ingreso acumulado en esos plazos y conocer la incertidumbre asociada. El trabajo evalúa los pronósticos fuera de muestra y por horizonte.
- **Alcance.** Se modela la serie nacional, construida como la suma de las 14 loterías ordinarias. El reparto a cada territorio puede aproximarse multiplicando el pronóstico nacional por la participación de su lotería, cuya estabilidad se examina en el análisis. La modelación individual de cada lotería queda fuera del alcance.

## Insumos

| Insumo | Fuente | Uso | Ubicación |
|---|---|---|---|
| Ventas mensuales por lotería | Coljuegos, *Ventas del juego de lotería tradicional*, Datos Abiertos Colombia, conjunto `2zg4-ahca` | Construcción de la serie de estudio | `datos/` |
| Cronograma anual de sorteos ordinarios | Consejo Nacional de Juegos de Suerte y Azar | Covariable: número de sorteos por mes | `datos/` |
| Índice de precios al consumidor | DANE | Análisis de sensibilidad con la serie deflactada | `datos/` |
| Normativa | Ley 643 de 2001; Decreto 1068 de 2015; Ley 819 de 2003 | Contexto y supuestos | Referencias del informe |

Enlace del conjunto de datos: <https://www.datos.gov.co/dataset/Ventas-del-Juego-de-Loter-a-Tradicional/2zg4-ahca>.

## Descripción técnica

### Datos y preparación

La base original contiene año, mes, lotería y ventas en pesos. El proceso de limpieza unifica los nombres de las loterías, conserva las 14 loterías ordinarias, revisa registros con problemas de escala, reasigna un registro de enero de 2012, agrega filas desagregadas de julio de 2025 y conserva abril de 2020 con ventas iguales a cero por la ausencia de sorteos. Las decisiones de depuración se documentan en el análisis.

De la preparación se obtienen, entre otras, las siguientes bases:

- `ventas_por_loteria_mes`: una fila por año, mes y lotería.
- `base_filtrada`: serie nacional con año, mes, `total` (pesos corrientes) y `ventas_mill` (millones de pesos corrientes).

### Variable pronosticada

Se pronostica el acumulado de las ventas en los siguientes `h` meses a partir de cada origen, con horizontes de 3 y 6 meses.

### Modelos comparados

- **SARIMA con regresores:** regresión con errores SARIMA sobre la serie transformada, que incorpora el número de sorteos mensual y variables de intervención para los meses afectados por la interrupción de 2020. La especificación base es SARIMA(0,1,1)(1,1,1)$_{12}$, con transformación logarítmica ($\lambda=0$).
- **ETS:** modelo de suavizamiento exponencial seleccionado mediante AICc en el entrenamiento de cada origen.
- **Ingenuo estacional:** utiliza como pronóstico el valor observado en el mismo mes del año anterior:

  \[
  \hat{Y}_{t+h}=Y_{t+h-12}.
  \]

  Este método no requiere estimar coeficientes. Su parametrización se define por el periodo estacional de 12 meses, la fecha de corte y el horizonte de pronóstico. Como utiliza el dato del mismo mes del año anterior, el horizonte máximo es de 12 meses.

Los intervalos de predicción de los acumulados se construyen a partir de trayectorias simuladas. Para la estimación de la incertidumbre del ingenuo estacional se utilizan errores históricos del método, excluyendo los correspondientes al periodo de interrupción de marzo a agosto de 2020.

### Validación y criterio de decisión

Se utiliza una validación de origen móvil con 25 orígenes y ventana creciente. Se reportan, por horizonte y modelo, MASE (con escalador calculado en el entrenamiento de cada origen), RMSE y cobertura empírica de los intervalos al 80 y al 95 %. También se aplica la prueba unilateral de Diebold y Mariano con corrección para muestra pequeña y nivel de significancia de 5 %.

La decisión de considerar que el SARIMA mejora a un referente no depende únicamente de tener un MASE menor: también se requiere que la prueba de Diebold y Mariano indique una diferencia estadísticamente significativa. Por tanto, no rechazar la igualdad no demuestra que los modelos sean equivalentes; indica que la evidencia disponible no permite distinguir la diferencia predictiva.

### Resultados principales

En el escenario base, el SARIMA presenta menor MASE que el ingenuo estacional en ambos horizontes: 0,337 frente a 0,502 a 3 meses y 0,309 frente a 0,493 a 6 meses. Sin embargo, las diferencias no son estadísticamente significativas frente al ingenuo estacional (valores p de 0,1156 y 0,1253, respectivamente).

Frente al ETS, el SARIMA sí presenta una mejora significativa a 3 meses (razón de MASE de 0,78; valor p de 0,0123), pero no a 6 meses. Aplicando la regla de decisión definida para el estudio, se conserva el **ingenuo estacional como método recomendado para ambos horizontes**, por su simplicidad y porque no se demuestra una mejora estadísticamente significativa del SARIMA frente a este referente.

El análisis de sensibilidad considera ventana deslizante, exclusión del periodo de 2020, tratamiento de julio de 2025, finalización de la serie en abril de 2026, deflactación, una transformación con $\lambda=-0,5$ y una especificación exploratoria con estacionalidad determinística. La conclusión frente al ingenuo estacional se mantiene en las sensibilidades principales, aunque la variante exploratoria con estacionalidad determinística presenta una excepción a 6 meses. Esta última se interpreta como evidencia exploratoria, no como una especificación seleccionada.

### Parametrización del pronóstico final

El pronóstico operativo utiliza el ingenuo estacional. La fecha de corte determina el último mes observado que entra en el cálculo y el horizonte determina cuántos meses se pronostican. En el documento de análisis estos valores se controlan mediante `params$fecha_corte` y `params$horizonte`. Para cada mes futuro se toma la venta observada del mismo mes del año anterior. El horizonte permitido es de hasta 12 meses.

### Sensibilidad y limitaciones

Se evalúa la estabilidad de los resultados ante cambios en la ventana de estimación, el tratamiento de 2020 y julio de 2025, la fecha final de la serie, la deflactación y algunas especificaciones alternativas. Entre las limitaciones se encuentran:

- La validación contiene 25 orígenes y los acumulados de horizontes distintos se traslapan.
- El ingenuo estacional repite valores en pesos corrientes y no incorpora un ajuste por inflación.
- Mayo y junio de 2026 no incluyen las ventas del Quindío (13 de las 14 loterías), por lo que los pronósticos con esos meses como corte pueden subestimar las ventas nacionales.
- Los intervalos suponen innovaciones normales y parámetros conocidos; no incorporan toda la incertidumbre de estimación.
- Las comparaciones de sensibilidad con menos orígenes deben interpretarse teniendo en cuenta el tamaño de muestra disponible.

## Aplicación de consulta

Se desarrolló una aplicación web en Shiny, publicada en Posit Connect Cloud:

<https://01a25469-e516-2820-b027-14b112851192.share.connect.posit.cloud/>

La aplicación permite consultar el pronóstico del acumulado de ventas mediante tres entradas:

1. **Fecha de corte:** último mes de información utilizado para generar el pronóstico. El rango implementado va de diciembre de 2023 a junio de 2026.
2. **Horizonte:** 3 o 6 meses.
3. **Nivel del intervalo:** 80 % o 95 %.

Al actualizar la consulta, presenta una lectura de los resultados y de la validación, un gráfico comparativo de SARIMA, ETS e ingenuo estacional, y una tabla con los pronósticos, sus intervalos y el equivalente aproximado en derechos de explotación (12 %). Cuando ya existen datos observados para el periodo pronosticado, también permite contrastar el pronóstico con el acumulado real.

La aplicación estima los tres métodos para la fecha de corte seleccionada y utiliza 1.000 trayectorias simuladas para construir los acumulados y sus intervalos. El ingenuo estacional se identifica como método recomendado según la regla de decisión aplicada a los resultados actuales de la validación.

**Advertencias de uso:** la recomendación se apoya en los 25 orígenes evaluados, que llegan hasta diciembre de 2025. Los cortes posteriores aplican la misma regla, pero no cuentan con nuevos orígenes de validación. Además, mayo y junio de 2026 presentan la ausencia del Quindío. El servicio gratuito puede tardar unos segundos en responder la primera vez.

## Estructura del repositorio

La organización del repositorio separa los datos, las funciones propias, los documentos de análisis, los resultados y la aplicación:

```text
pronostico-loteria-tradicional-colombia/
├── README.md                 # descripción, instalación y ejecución
├── renv.lock                 # versiones del entorno de R
├── datos/                    # datos de entrada y bases procesadas
├── funciones/                # funciones propias de preparación y modelado
├── qmd/                      # documentos de análisis, modelado y validación
├── resultados/               # resultados guardados de la validación
├── scripts/                  # preparación de datos para la aplicación
└── app/                      # aplicación web Shiny
```

## Cómo reproducir el trabajo

1. Clonar el repositorio y abrir el proyecto en RStudio.
2. Restaurar el entorno de paquetes:

   ```r
   renv::restore()
   ```

3. Ejecutar los documentos de la carpeta `qmd/` en el orden indicado en el propio repositorio. La validación completa puede tardar varios minutos; sus resultados se guardan en `resultados/` para reutilizarlos en ejecuciones posteriores.
4. Preparar los datos que consume la aplicación:

   ```r
   source("scripts/preparar_datos_app.R")
   ```

5. Ejecutar la aplicación localmente desde la raíz del proyecto:

   ```r
   shiny::runApp("app")
   ```

Para ejecutar la aplicación localmente también se requieren los paquetes `shiny`, `forecast`, `ggplot2`, `lubridate` y `scales`, además del entorno declarado en `renv.lock`.

## Estado del proyecto

| Elemento | Estado |
|---|---|
| Pregunta, objetivos y justificación | Listo |
| Revisión de literatura y marco teórico | Listo |
| Limpieza y construcción de las bases | Listo |
| Análisis descriptivo y exploración | Listo |
| Especificación y diagnóstico de modelos | Listo |
| Validación de origen móvil y análisis de sensibilidad | Listo |
| Comparación y respuesta a la pregunta de investigación | Listo |
| Parametrización del pronóstico ingenuo estacional | Listo |
| Aplicación Shiny de consulta | Implementada y publicada |

## Equipo

Isabela Pulgarín Durango y Manuela Ramírez Restrepo.

## Licencia y datos

Los datos son abiertos y los publica Coljuegos en datos.gov.co; la licencia de uso es la que indica la ficha del conjunto.

## Referencias principales

- Coljuegos (2026). *Ventas del juego de lotería tradicional*. Datos Abiertos Colombia.
- Congreso de la República de Colombia (2001). *Ley 643 de 2001*, régimen propio del monopolio rentístico de juegos de suerte y azar.
- Hyndman, R. J. y Koehler, A. B. (2006). Another look at measures of forecast accuracy. *International Journal of Forecasting*, 22(4), 679-688.
- Diebold, F. X. y Mariano, R. S. (1995). Comparing predictive accuracy. *Journal of Business & Economic Statistics*, 13(3), 253-263.
- Cao, Q., Sun, Z. y Li, H. (2026). Comparative analysis of SARIMA, Prophet, and a diagnostic decomposition-correction hybrid for long-horizon lottery sales forecasting. *Entropy*, 28(3), 286.

La lista completa de referencias está en los archivos bibliográficos del proyecto.
