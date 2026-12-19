# =============================================================
# R/tabla_frecuencias.R
# Construcción de tablas de frecuencias: no agrupada y agrupada
# =============================================================

#' Tabla de frecuencias NO agrupada
#'
#' @param x Vector numérico (puede contener NA).
#' @return data.frame con Valor, f_i, F_i, f_r, F_r.
tabla_no_agrupada <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) stop("No hay valores válidos para construir la tabla.")
  
  vals <- sort(unique(x))
  fi   <- as.numeric(table(x))
  n    <- sum(fi)
  Fi   <- cumsum(fi)
  fr   <- fi / n
  Fr   <- cumsum(fr)
  
  data.frame(
    Valor = vals,
    f_i   = fi,
    F_i   = Fi,
    f_r   = round(fr, 4),
    F_r   = round(Fr, 4),
    check.names = FALSE
  )
}

#' Tabla de frecuencias AGRUPADA por intervalos
#'
#' @param x        Vector numérico (puede contener NA).
#' @param k        Número de intervalos (opcional).
#' @param a        Amplitud (opcional).
#' @param modo     "sturges" o "manual".
#' @return Lista con `tabla` (data.frame) y `parametros` (k, a, breaks, modo).
tabla_agrupada <- function(x, k = NULL, a = NULL, modo = "sturges") {
  x <- x[!is.na(x)]
  if (length(x) < 2) stop("Se necesitan al menos 2 observaciones.")
  
  agr <- calcular_agrupacion(x, k = k, a = a, modo = modo)
  
  intervalos <- cut(x,
                    breaks = agr$breaks,
                    include.lowest = TRUE,
                    right = TRUE)
  
  fi <- as.numeric(table(intervalos))
  n  <- sum(fi)
  Fi <- cumsum(fi)
  fr <- fi / n
  Fr <- cumsum(fr)
  
  # Límites y marcas de clase
  lim_inf <- agr$breaks[-length(agr$breaks)]
  lim_sup <- agr$breaks[-1]
  marca   <- (lim_inf + lim_sup) / 2
  
  tabla <- data.frame(
    Intervalo        = levels(intervalos),
    `Lím.Inf`        = lim_inf,
    `Lím.Sup`        = lim_sup,
    `Marca de clase` = marca,
    f_i              = fi,
    F_i              = Fi,
    f_r              = round(fr, 4),
    F_r              = round(Fr, 4),
    check.names = FALSE
  )
  
  list(
    tabla      = tabla,
    parametros = list(
      k          = agr$k,
      a          = agr$a,
      breaks     = agr$breaks,
      rango      = agr$rango,
      n          = agr$n,
      min        = agr$min,
      max        = agr$max,
      modo_usado = agr$modo_usado
    )
  )
}

#' Agregar fila TOTAL a una tabla de frecuencias
#'
#' @param tabla data.frame de tabla de frecuencias.
#' @return data.frame con fila TOTAL al final.
agregar_total <- function(tabla) {
  total <- data.frame(
    Intervalo        = "TOTAL",
    `Lím.Inf`        = NA,
    `Lím.Sup`        = NA,
    `Marca de clase` = NA,
    f_i              = sum(tabla$f_i),
    F_i              = NA,
    f_r              = round(sum(tabla$f_r), 4),
    F_r              = NA,
    check.names      = FALSE
  )
  rbind(tabla, total)
}