# INTERPOLACIÓN
preparar_diagnostico <- function(y, indice_atipico = 100) {
  
  y_aux <- as.numeric(y)
  
  indice_atipico <- indice_atipico[indice_atipico >= 1 &
                                     indice_atipico <= length(y_aux)]
  
  # Reemplazar temporalmente los meses atípicos
  y_aux[indice_atipico] <- NA
  
  # Interpolación considerando la estacionalidad
  y_aux <- forecast::na.interp(
    stats::ts(y_aux, frequency = 12)
  )
  
  return(as.numeric(y_aux))
}
