# =============================================================
# R/medidas_apuntalamiento.R
# Asimetría (Fisher, Pearson), curtosis (exceso, percentílica)
# y coeficiente de Pearson (asociación)
# =============================================================

#' Asimetría de Fisher y curtosis de exceso para datos NO agrupados
#'
#' @param x Vector numérico.
#' @return Lista con asimetría, curtosis y coeficientes.
forma_no_agrupada <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) stop("Se necesitan al menos 3 observaciones.")
  
  media <- mean(x)
  sd_m  <- stats::sd(x)
  if (sd_m == 0) stop("Desviación estándar cero: no se puede calcular forma.")
  
  m3 <- mean((x - media)^3)
  m4 <- mean((x - media)^4)
  
  g1 <- m3 / (sd_m^3)              # Fisher (usando s muestral)
  g2 <- m4 / (sd_m^4) - 3          # Curtosis de exceso
  
  # Asimetría de Pearson: (media - moda)/s
  ux <- unique(x)
  f  <- as.numeric(table(x))
  moda <- ux[which.max(f)]
  asim_pearson <- (media - moda) / sd_m
  
  # Curtosis percentílica: (P75 - P25) / (2 * (P90 - P10))
  p10 <- percentil_interp(x, 0.10)
  p25 <- percentil_interp(x, 0.25)
  p75 <- percentil_interp(x, 0.75)
  p90 <- percentil_interp(x, 0.90)
  den <- 2 * (p90 - p10)
  curt_perc <- if (den == 0) NA_real_ else (p75 - p25) / den
  
  list(
    asimetria_fisher   = g1,
    asimetria_pearson  = asim_pearson,
    curtosis_exceso    = g2,
    curtosis_percentil = curt_perc,
    coef_pearson       = asim_pearson,  # mismo valor, alias
    media              = media,
    sd                 = sd_m,
    moda               = moda,
    n                  = n,
    tipo               = "no agrupada"
  )
}

#' Asimetría de Fisher y curtosis de exceso para datos AGRUPADOS
#'
#' @param tabla data.frame con `Lím.Inf`, `Lím.Sup`, `Marca de clase`, `f_i`, `F_i`.
#' @return Lista con asimetría, curtosis y coeficientes.
forma_agrupada <- function(tabla) {
  fi <- tabla$f_i
  n  <- sum(fi)
  xi <- tabla$`Marca de clase`
  Li <- tabla$`Lím.Inf`
  Ls <- tabla$`Lím.Sup`
  Fi <- tabla$F_i
  a  <- Ls[1] - Li[1]
  
  if (n < 3) stop("Se necesitan al menos 3 observaciones.")
  
  media <- sum(fi * xi) / n
  var_m <- (sum(fi * xi^2) - n * media^2) / (n - 1)
  sd_m  <- sqrt(var_m)
  if (sd_m == 0) stop("Desviación estándar cero: no se puede calcular forma.")
  
  m3 <- sum(fi * (xi - media)^3) / n
  m4 <- sum(fi * (xi - media)^4) / n
  
  g1 <- m3 / (sd_m^3)
  g2 <- m4 / (sd_m^4) - 3
  
  # Moda agrupada (para asimetría de Pearson)
  idx_m <- which.max(fi)
  f_m <- fi[idx_m]
  f_ant_m <- if (idx_m == 1) 0 else fi[idx_m - 1]
  f_sig_m <- if (idx_m == length(fi)) 0 else fi[idx_m + 1]
  d1 <- f_m - f_ant_m
  d2 <- f_m - f_sig_m
  moda <- if ((d1 + d2) == 0) xi[idx_m] else Li[idx_m] + (d1 / (d1 + d2)) * a
  
  asim_pearson <- (media - moda) / sd_m
  
  # Percentiles agrupados por interpolación dentro de intervalos
  percentil_agr <- function(p) {
    pos <- n * p
    idx <- which(Fi >= pos)[1]
    if (is.na(idx)) idx <- length(fi)
    F_ant <- if (idx == 1) 0 else Fi[idx - 1]
    Li[idx] + ((pos - F_ant) / fi[idx]) * a
  }
  p10 <- percentil_agr(0.10)
  p25 <- percentil_agr(0.25)
  p75 <- percentil_agr(0.75)
  p90 <- percentil_agr(0.90)
  den <- 2 * (p90 - p10)
  curt_perc <- if (den == 0) NA_real_ else (p75 - p25) / den
  
  list(
    asimetria_fisher   = g1,
    asimetria_pearson  = asim_pearson,
    curtosis_exceso    = g2,
    curtosis_percentil = curt_perc,
    coef_pearson       = asim_pearson,
    media              = media,
    sd                 = sd_m,
    moda               = moda,
    n                  = n,
    tipo               = "agrupada"
  )
}

#' Dispatcher: forma según tipo de tabla
#'
#' @param x     Vector numérico (no agrupada) o NULL.
#' @param tabla data.frame de tabla agrupada (o NULL).
#' @param tipo  "no_agrupada" o "agrupada".
#' @return Lista con todas las medidas de forma.
calcular_forma <- function(x = NULL, tabla = NULL, tipo = "no_agrupada") {
  if (tipo == "no_agrupada") {
    if (is.null(x)) stop("Se requiere el vector x para datos no agrupados.")
    forma_no_agrupada(x)
  } else {
    if (is.null(tabla)) stop("Se requiere la tabla para datos agrupados.")
    forma_agrupada(tabla)
  }
}