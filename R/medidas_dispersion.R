# =============================================================
# R/medidas_dispersion.R
# Medidas de dispersión: rango, varianza, desv. estándar, CV,
# error estándar, RIC y desviación media (agrupada y no agrupada)
# =============================================================

#' Percentil por interpolación (para RIC y curtosis percentílica)
#'
#' @param x    Vector numérico (sin NA) o marcas de clase.
#' @param p    Percentil (0-1).
#' @param fi   Frecuencias (opcional, para datos agrupados).
#' @return Valor del percentil.
percentil_interp <- function(x, p, fi = NULL) {
  if (is.null(fi)) {
    # Datos no agrupados
    x <- sort(x[!is.na(x)])
    n <- length(x)
    if (n == 1) return(x)
    h <- (n - 1) * p + 1
    lo <- floor(h); hi <- ceiling(h)
    if (lo == hi) return(x[lo])
    x[lo] + (h - lo) * (x[hi] - x[lo])
  } else {
    # Datos agrupados: usar marcas de clase y frecuencias
    n <- sum(fi)
    F_acum <- cumsum(fi)
    pos <- n * p
    idx <- which(F_acum >= pos)[1]
    if (is.na(idx)) idx <- length(fi)
    # Interpolación lineal dentro del intervalo (marcas como aproximación)
    F_ant <- if (idx == 1) 0 else F_acum[idx - 1]
    frac <- (pos - F_ant) / fi[idx]
    # Usar marcas de clase como representantes
    if (idx == 1) {
      x[idx] - (1 - frac) * (x[2] - x[1])
    } else if (idx == length(fi)) {
      x[idx] + (frac - 1) * (x[idx] - x[idx - 1])
    } else {
      x[idx] + (frac - 0.5) * (x[idx + 1] - x[idx - 1]) / 2
    }
  }
}

#' Medidas de dispersión para datos NO agrupados
#'
#' @param x Vector numérico.
#' @return Lista con todas las medidas.
dispersion_no_agrupada <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 2) stop("Se necesitan al menos 2 observaciones.")
  
  media <- mean(x)
  rango <- max(x) - min(x)
  var_m <- stats::var(x)                 # muestral (n-1)
  var_p <- var_m * (n - 1) / n           # poblacional (n)
  sd_m  <- sqrt(var_m)
  sd_p  <- sqrt(var_p)
  cv    <- (sd_m / media) * 100
  ee    <- sd_m / sqrt(n)
  q1    <- percentil_interp(x, 0.25)
  q3    <- percentil_interp(x, 0.75)
  ric   <- q3 - q1
  dm    <- mean(abs(x - media))
  
  list(
    rango       = rango,
    var_muestral = var_m,
    var_poblacional = var_p,
    sd_muestral = sd_m,
    sd_poblacional = sd_p,
    cv          = cv,
    error_est   = ee,
    q1          = q1,
    q3          = q3,
    ric         = ric,
    desv_media  = dm,
    media       = media,
    n           = n,
    tipo        = "no agrupada"
  )
}

#' Medidas de dispersión para datos AGRUPADOS
#'
#' @param tabla data.frame con `Lím.Inf`, `Lím.Sup`, `Marca de clase`, `f_i`, `F_i`.
#' @return Lista con todas las medidas.
dispersion_agrupada <- function(tabla) {
  fi <- tabla$f_i
  n  <- sum(fi)
  xi <- tabla$`Marca de clase`
  Li <- tabla$`Lím.Inf`
  Ls <- tabla$`Lím.Sup`
  Fi <- tabla$F_i
  a  <- Ls[1] - Li[1]
  
  media <- sum(fi * xi) / n
  
  # Rango: desde límite inferior del primer intervalo al superior del último
  rango <- Ls[length(Ls)] - Li[1]
  
  # Varianza
  suma_fx2 <- sum(fi * xi^2)
  var_m <- (suma_fx2 - n * media^2) / (n - 1)
  var_p <- (suma_fx2 - n * media^2) / n
  sd_m  <- sqrt(var_m)
  sd_p  <- sqrt(var_p)
  
  cv  <- (sd_m / media) * 100
  ee  <- sd_m / sqrt(n)
  
  # Cuartiles por interpolación dentro de intervalos
  cuartil_agrupado <- function(p) {
    pos <- n * p
    idx <- which(Fi >= pos)[1]
    F_ant <- if (idx == 1) 0 else Fi[idx - 1]
    Li[idx] + ((pos - F_ant) / fi[idx]) * a
  }
  q1  <- cuartil_agrupado(0.25)
  q3  <- cuartil_agrupado(0.75)
  ric <- q3 - q1
  
  # Desviación media
  dm <- sum(fi * abs(xi - media)) / n
  
  list(
    rango       = rango,
    var_muestral = var_m,
    var_poblacional = var_p,
    sd_muestral = sd_m,
    sd_poblacional = sd_p,
    cv          = cv,
    error_est   = ee,
    q1          = q1,
    q3          = q3,
    ric         = ric,
    desv_media  = dm,
    media       = media,
    n           = n,
    tipo        = "agrupada"
  )
}

#' Dispatcher: dispersión según tipo de tabla
#'
#' @param x     Vector numérico (no agrupada) o NULL.
#' @param tabla data.frame de tabla agrupada (o NULL).
#' @param tipo  "no_agrupada" o "agrupada".
#' @return Lista con todas las medidas.
calcular_dispersion <- function(x = NULL, tabla = NULL, tipo = "no_agrupada") {
  if (tipo == "no_agrupada") {
    if (is.null(x)) stop("Se requiere el vector x para datos no agrupados.")
    dispersion_no_agrupada(x)
  } else {
    if (is.null(tabla)) stop("Se requiere la tabla para datos agrupados.")
    dispersion_agrupada(tabla)
  }
}