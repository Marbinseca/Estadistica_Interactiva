# =============================================================
# R/medidas_tendencia.R
# Media, mediana y moda (datos no agrupados y agrupados)
# =============================================================

#' Medidas de tendencia central para datos NO agrupados
#'
#' @param x Vector numérico.
#' @return Lista con `media`, `mediana`, `moda`, `tipo`.
tendencia_no_agrupada <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) stop("No hay valores válidos.")
  
  media   <- mean(x)
  mediana <- stats::median(x)
  
  # Moda: puede haber varias; devolvemos la de mayor frecuencia
  ux <- unique(x)
  f  <- as.numeric(table(x))
  moda <- ux[which.max(f)]
  
  list(
    media   = media,
    mediana = mediana,
    moda    = moda,
    tipo    = "no agrupada"
  )
}

#' Medidas de tendencia central para datos AGRUPADOS
#'
#' @param tabla data.frame con `Lím.Inf`, `Lím.Sup`, `Marca de clase`, `f_i`, `F_i`.
#' @return Lista con `media`, `mediana`, `moda`, `tipo`.
tendencia_agrupada <- function(tabla) {
  fi <- tabla$f_i
  n  <- sum(fi)
  xi <- tabla$`Marca de clase`
  Li <- tabla$`Lím.Inf`
  Ls <- tabla$`Lím.Sup`
  Fi <- tabla$F_i
  a  <- Ls[1] - Li[1]
  
  # Media
  media <- sum(fi * xi) / n
  
  # Mediana
  pos_med <- n / 2
  idx <- which(Fi >= pos_med)[1]
  F_ant <- if (idx == 1) 0 else Fi[idx - 1]
  f_med <- fi[idx]
  mediana <- Li[idx] + ((pos_med - F_ant) / f_med) * a
  
  # Moda
  idx_m <- which.max(fi)
  f_m <- fi[idx_m]
  f_ant_m <- if (idx_m == 1) 0 else fi[idx_m - 1]
  f_sig_m <- if (idx_m == length(fi)) 0 else fi[idx_m + 1]
  d1 <- f_m - f_ant_m
  d2 <- f_m - f_sig_m
  moda <- if ((d1 + d2) == 0) xi[idx_m] else Li[idx_m] + (d1 / (d1 + d2)) * a
  
  list(
    media   = media,
    mediana = mediana,
    moda    = moda,
    tipo    = "agrupada"
  )
}

#' Dispatcher: tendencia central según tipo de tabla
#'
#' @param x     Vector numérico (no agrupada) o NULL.
#' @param tabla data.frame de tabla agrupada (o NULL).
#' @param tipo  "no_agrupada" o "agrupada".
#' @return Lista con `media`, `mediana`, `moda`, `tipo`.
calcular_tendencia <- function(x = NULL, tabla = NULL, tipo = "no_agrupada") {
  if (tipo == "no_agrupada") {
    if (is.null(x)) stop("Se requiere el vector x para datos no agrupados.")
    tendencia_no_agrupada(x)
  } else {
    if (is.null(tabla)) stop("Se requiere la tabla para datos agrupados.")
    tendencia_agrupada(tabla)
  }
}