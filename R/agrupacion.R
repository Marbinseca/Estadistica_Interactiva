# =============================================================
# R/agrupacion.R
# Cálculo de número de intervalos, amplitud y breaks
# Regla de Sturges: k = 1 + 3.322 * log10(n)
# =============================================================

#' Número de intervalos por regla de Sturges
#'
#' @param n Número de observaciones.
#' @return Entero con k.
sturges_k <- function(n) {
  if (n < 2) stop("Se necesitan al menos 2 observaciones para Sturges.")
  ceiling(1 + 3.322 * log10(n))
}

#' Redondear hacia arriba a 2 decimales
#'
#' @param x Número.
#' @return Número redondeado hacia arriba a 2 decimales.
redondear_arriba_2 <- function(x) {
  ceiling(x * 100) / 100
}

#' Calcular k y amplitud según el modo elegido
#'
#' @param x   Vector numérico (sin NA).
#' @param k   Número de intervalos (opcional).
#' @param a   Amplitud (opcional).
#' @param modo "sturges" o "manual".
#' @return Lista con `k`, `a`, `rango`, `n`, `modo_usado`, `breaks`.
calcular_agrupacion <- function(x, k = NULL, a = NULL, modo = "sturges") {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 2) stop("Se necesitan al menos 2 observaciones.")
  
  rango <- max(x) - min(x)
  if (rango == 0) stop("Todos los valores son iguales; no se puede agrupar.")
  
  modo_usado <- modo
  
  if (modo == "manual") {
    # Prioridad: si viene k, se usa k; si solo viene a, se calcula k.
    # Si ambos vienen, prevalece k y se recalcula a.
    # Si ninguno viene, cae a Sturges.
    tiene_k <- !is.null(k) && !is.na(k) && k > 1
    tiene_a <- !is.null(a) && !is.na(a) && a > 0
    
    if (tiene_k) {
      k <- as.integer(ceiling(k))
      a <- redondear_arriba_2(rango / k)
      modo_usado <- "manual (k)"
    } else if (tiene_a) {
      k <- ceiling(rango / a)
      modo_usado <- "manual (a)"
    } else {
      k <- sturges_k(n)
      a <- redondear_arriba_2(rango / k)
      modo_usado <- "sturges (manual vacío)"
    }
  } else {
    k <- sturges_k(n)
    a <- redondear_arriba_2(rango / k)
    modo_usado <- "sturges"
  }
  
  # Generar breaks: desde min hasta min + a*k
  inicio <- min(x)
  breaks <- seq(inicio, inicio + a * k, by = a)
  
  # Ajuste: asegurar que el último break cubra el máximo
  if (tail(breaks, 1) < max(x)) {
    breaks <- c(breaks, tail(breaks, 1) + a)
    k <- length(breaks) - 1
  }
  
  list(
    k          = k,
    a          = a,
    rango      = rango,
    n          = n,
    min        = min(x),
    max        = max(x),
    breaks     = breaks,
    modo_usado = modo_usado
  )
}

#' Vista previa de la agrupación (para mostrar antes de aplicar)
#'
#' @param x   Vector numérico.
#' @param k   Número de intervalos (opcional).
#' @param a   Amplitud (opcional).
#' @param modo "sturges" o "manual".
#' @return Lista con resumen legible.
vista_previa_agrupacion <- function(x, k = NULL, a = NULL, modo = "sturges") {
  res <- calcular_agrupacion(x, k = k, a = a, modo = modo)
  list(
    n          = res$n,
    rango      = round(res$rango, 4),
    k          = res$k,
    a          = res$a,
    min        = res$min,
    max        = res$max,
    breaks     = round(res$breaks, 4),
    modo_usado = res$modo_usado
  )
}