# =============================================================
# R/interpretacion.R
# Semáforos y textos interpretativos para asimetría, curtosis y CV
# =============================================================

#' Semáforo para asimetría de Fisher
#'
#' @param g1 Valor de asimetría.
#' @return Lista con `nivel` (verde/amarillo/rojo), `color` (hex), `texto`.
semaforo_asimetria <- function(g1) {
  if (is.na(g1)) {
    return(list(nivel = "gris", color = "#9E9E9E", texto = "Sin datos"))
  }
  abs_g <- abs(g1)
  direccion <- if (g1 > 0) "derecha" else if (g1 < 0) "izquierda" else "simétrica"
  
  if (abs_g < 0.5) {
    list(nivel = "verde",    color = "#4CAF50",
         texto = sprintf("Simétrica (|g1| = %.2f < 0.5)", abs_g))
  } else if (abs_g < 1) {
    list(nivel = "amarillo", color = "#FFC107",
         texto = sprintf("Sesgo leve a la %s (|g1| = %.2f)", direccion, abs_g))
  } else {
    list(nivel = "rojo",     color = "#F44336",
         texto = sprintf("Sesgo fuerte a la %s (|g1| = %.2f)", direccion, abs_g))
  }
}

#' Semáforo para curtosis de exceso
#'
#' @param g2 Valor de curtosis de exceso.
#' @return Lista con `nivel`, `color`, `texto`.
semaforo_curtosis <- function(g2) {
  if (is.na(g2)) {
    return(list(nivel = "gris", color = "#9E9E9E", texto = "Sin datos"))
  }
  abs_g <- abs(g2)
  forma <- if (g2 > 0) "leptocúrtica" else if (g2 < 0) "platicúrtica" else "mesocúrtica"
  
  if (abs_g < 0.5) {
    list(nivel = "verde",    color = "#4CAF50",
         texto = sprintf("Mesocúrtica (|g2| = %.2f < 0.5)", abs_g))
  } else if (abs_g < 1) {
    list(nivel = "amarillo", color = "#FFC107",
         texto = sprintf("Leve tendencia %s (|g2| = %.2f)", forma, abs_g))
  } else {
    list(nivel = "rojo",     color = "#F44336",
         texto = sprintf("Marcadamente %s (|g2| = %.2f)", forma, abs_g))
  }
}

#' Semáforo para coeficiente de variación
#'
#' @param cv Coeficiente de variación en porcentaje.
#' @return Lista con `nivel`, `color`, `texto`.
semaforo_cv <- function(cv) {
  if (is.na(cv)) {
    return(list(nivel = "gris", color = "#9E9E9E", texto = "Sin datos"))
  }
  if (cv < 15) {
    list(nivel = "verde",    color = "#4CAF50",
         texto = sprintf("Homogénea (CV = %.2f%% < 15%%)", cv))
  } else if (cv < 30) {
    list(nivel = "amarillo", color = "#FFC107",
         texto = sprintf("Variabilidad moderada (CV = %.2f%%)", cv))
  } else {
    list(nivel = "rojo",     color = "#F44336",
         texto = sprintf("Heterogénea (CV = %.2f%% > 30%%)", cv))
  }
}

#' Semáforo para asimetría de Pearson
#'
#' @param ap Valor de asimetría de Pearson.
#' @return Lista con `nivel`, `color`, `texto`.
semaforo_asim_pearson <- function(ap) {
  if (is.na(ap)) {
    return(list(nivel = "gris", color = "#9E9E9E", texto = "Sin datos"))
  }
  abs_ap <- abs(ap)
  direccion <- if (ap > 0) "derecha" else if (ap < 0) "izquierda" else "simétrica"
  
  if (abs_ap < 0.5) {
    list(nivel = "verde",    color = "#4CAF50",
         texto = sprintf("Aproximadamente simétrica (%.2f)", ap))
  } else if (abs_ap < 1) {
    list(nivel = "amarillo", color = "#FFC107",
         texto = sprintf("Sesgo leve a la %s (%.2f)", direccion, ap))
  } else {
    list(nivel = "rojo",     color = "#F44336",
         texto = sprintf("Sesgo fuerte a la %s (%.2f)", direccion, ap))
  }
}

#' Construir bloque de interpretaciones a partir de resultados
#'
#' @param dispersion Lista de `dispersion_*()`.
#' @param forma      Lista de `forma_*()`.
#' @return Lista con semáforos listos para UI.
construir_interpretaciones <- function(dispersion, forma) {
  list(
    cv          = semaforo_cv(dispersion$cv),
    asimetria   = semaforo_asimetria(forma$asimetria_fisher),
    asim_pearson = semaforo_asim_pearson(forma$asimetria_pearson),
    curtosis    = semaforo_curtosis(forma$curtosis_exceso)
  )
}

# =============================================================
# Textos amigables y explicaciones para estudiantes
# =============================================================

#' Texto explicativo desplegable para cada tarjeta de resultados
explicacion_tarjeta <- function(tipo) {
  switch(tipo,
    "tendencia" = HTML(
      "<b>Media:</b> es el promedio de todos los datos. Se calcula sumando todos los valores y dividiendo entre cuántos hay.<br>",
      "<b>Mediana:</b> es el valor que queda justo en el centro cuando ordenas los datos de menor a mayor.<br>",
      "<b>Moda:</b> es el valor que más veces aparece.<br>",
      "<br>💡 <b>Tip:</b> si la media y la mediana son muy distintas, significa que hay valores muy extremos que jalan el promedio."
    ),
    "dispersion" = HTML(
      "<b>Rango:</b> distancia entre el valor máximo y el mínimo.<br>",
      "<b>Varianza y desviación estándar:</b> miden qué tanto se alejan los datos de la media. Cuanto más grandes, más dispersos están los datos.<br>",
      "<b>Coeficiente de variación (CV):</b> compara la dispersión con la media. Se muestra con un semáforo:<br>",
      "&nbsp;&nbsp;🟢 &lt; 15%: datos homogéneos<br>",
      "&nbsp;&nbsp;🟡 15% – 30%: variabilidad moderada<br>",
      "&nbsp;&nbsp;🔴 &gt; 30%: datos muy dispersos<br>",
      "<b>Error estándar:</b> precisión de la media.<br>",
      "<b>Rango intercuartílico (RIC):</b> diferencia entre el 75% y el 25% de los datos.<br>",
      "<b>Desviación media:</b> promedio de las distancias a la media."
    ),
    "forma" = HTML(
      "<b>Asimetría de Fisher:</b> 0 = simétrica; positiva = cola a la derecha; negativa = cola a la izquierda.<br>",
      "<b>Asimetría de Pearson:</b> otra forma de medir lo mismo.<br>",
      "<b>Curtosis (exceso):</b> 0 = forma normal; positiva = más puntiaguda; negativa = más plana.<br>",
      "<b>Curtosis percentílica:</b> versión robusta de la curtosis.<br>",
      "<br>💡 <b>Tip:</b> el semáforo te dice si la distribución es simétrica o si se inclina hacia un lado."
    ),
    NULL
  )
}

#' Ayuda contextual para cada control
ayuda_control <- function(tipo) {
  switch(tipo,
    "variable"   = "Elige la columna numérica que quieres analizar (por ejemplo, 'edad' o 'notas').",
    "tipo_tabla" = "No agrupada: ideal si tienes pocos datos. Agrupada: ideal si tienes muchos valores distintos.",
    "sturges"    = "Es una fórmula que calcula automáticamente cuántos intervalos conviene usar. Tú no tienes que hacer nada.",
    "k"          = "¿En cuántos grupos quieres dividir los datos? Si no sabes, deja vacío y la app lo calcula.",
    "a"          = "¿Qué tan ancho quieres cada intervalo? Si no sabes, deja vacío.",
    "filtros"    = "Opcional: si tu archivo tiene columnas de texto, puedes analizar solo un grupo.",
    "entrada_manual" = "Escribe los valores separados por coma. Por ejemplo: 18, 22, 25, 30, 34",
    NULL
  )
}

#' Genera un icono de ayuda con tooltip
icono_ayuda <- function(texto) {
  tags$span(
    class = "ayuda-icono",
    title = texto,
    HTML("&#9432;")
  )
}