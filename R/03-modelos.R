dias_sorteo <- data.frame(
  loteria = c("loteria de bogota", "loteria de boyaca", "loteria de cundinamarca",
              "loteria de la cruz roja", "loteria de manizales", "loteria de medellin",
              "loteria de santander", "loteria del cauca", "loteria del huila",
              "loteria del meta", "loteria del quindio", "loteria del risaralda",
              "loteria del tolima", "loteria del valle"),
  dia = c(4, 6, 1, 2, 3, 5, 5, 6, 2, 3, 4, 5, 1, 3)
)

n_dia <- function(anio, mes, dia) {
  f1 <- lubridate::make_date(anio, mes, 1)
  f  <- seq(f1, by = "day", length.out = lubridate::days_in_month(f1))
  sum(lubridate::wday(f, week_start = 1) == dia)
}

contar_sorteos <- function(anio, mes) {
  mapply(function(a, m) sum(sapply(dias_sorteo$dia, function(d) n_dia(a, m, d))),
         anio, mes)
}

construir_regresores <- function(fecha, sorteos, meses_pulso) {
  pulsos <- sapply(meses_pulso, function(m) as.numeric(fecha == m))
  colnames(pulsos) <- paste0("pulso_", format(meses_pulso, "%Y_%m"))
  cbind(sorteos = sorteos, pulsos)
}


n_arma <- function(fit) sum(fit$arma[1:4])

prueba_ljung_box <- function(fit, rezagos = c(12, 24, 36)) {
  do.call(rbind, lapply(rezagos, function(h) {
    p <- stats::Box.test(residuos_modelo(fit), lag = h, type = "Ljung-Box",
                         fitdf = n_arma(fit))
    data.frame(Rezagos = h, Estadistico = unname(p$statistic),
               gl = unname(p$parameter), Valor_p = p$p.value)
  }))
}

residuos_modelo <- function(fit) {
  e <- as.numeric(stats::residuals(fit))
  inicio <- fit$arma[6] + fit$arma[5] * fit$arma[7]
  e[seq_len(inicio)] <- NA
  e
}

raices_inversas <- function(fit) {
  b <- stats::coef(fit)
  modulo <- function(prefijo, signo) {
    v <- b[grepl(paste0("^", prefijo, "[0-9]+$"), names(b))]
    if (length(v) == 0) return(NULL)
    data.frame(Polinomio = toupper(prefijo),
               Modulo = Mod(1 / polyroot(c(1, signo * v))))
  }
  rbind(modulo("ar", -1), modulo("ma", 1), modulo("sar", -1), modulo("sma", 1))
}


# TABLA DE COEFICIENTES
tabla_coeficientes <- function(fit) {
  b  <- stats::coef(fit)
  ee <- sqrt(diag(fit$var.coef))
  z  <- b / ee
  data.frame(
    Termino    = names(b),
    Estimacion = b,
    EE         = ee,
    z          = z,
    Valor_p    = 2 * stats::pnorm(-abs(z)),
    Li         = b - 1.96 * ee,
    Ls         = b + 1.96 * ee,
    row.names  = NULL
  )
}