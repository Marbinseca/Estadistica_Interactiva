# =============================================================
# R/datos.R
# Funciones para carga de datos: archivo (CSV/Excel) y manual
# =============================================================

#' Leer archivo CSV o Excel
#'
#' @param ruta   Ruta al archivo.
#' @param tipo   "csv" o "excel". Si es NULL, se detecta por extensión.
#' @param header Lógico. ¿El archivo tiene encabezado? (solo CSV)
#' @param sep    Separador de columnas (solo CSV). Por defecto ",".
#' @return data.frame con los datos leídos.
leer_archivo <- function(ruta, tipo = NULL, header = TRUE, sep = ",") {
  if (is.null(ruta) || !file.exists(ruta)) {
    stop("El archivo no existe o la ruta es inválida.")
  }
  
  if (is.null(tipo)) {
    ext <- tolower(tools::file_ext(ruta))
    tipo <- if (ext %in% c("xlsx", "xls")) "excel" else "csv"
  }
  
  if (tipo == "excel") {
    df <- readxl::read_excel(ruta)
    df <- as.data.frame(df)
  } else {
    df <- utils::read.csv(ruta, header = header, sep = sep,
                          stringsAsFactors = FALSE, check.names = FALSE)
  }
  
  if (nrow(df) == 0) stop("El archivo no contiene filas de datos.")
  df
}

#' Parsear entrada manual de valores separados por coma
#'
#' @param texto Cadena con valores separados por coma.
#' @param nombre Nombre de la variable (opcional, para etiquetar).
#' @return Lista con `valores` (numérico) y `descartados` (no numéricos).
parsear_manual <- function(texto, nombre = "variable") {
  if (is.null(texto) || !nzchar(trimws(texto))) {
    stop("Debes ingresar al menos un valor.")
  }
  
  # Separar por coma; tolerar espacios y saltos de línea
  partes <- unlist(strsplit(texto, ",", fixed = TRUE))
  partes <- trimws(partes)
  partes <- partes[nzchar(partes)]
  
  if (length(partes) == 0) stop("No se detectaron valores válidos.")
  
  # Convertir a numérico; los que no se puedan, se descartan
  num <- suppressWarnings(as.numeric(partes))
  validos <- !is.na(num)
  
  valores <- num[validos]
  descartados <- partes[!validos]
  
  if (length(valores) == 0) {
    stop("Ningún valor pudo convertirse a número. Revisa el formato.")
  }
  
  list(
    valores     = valores,
    descartados = descartados,
    nombre      = nombre,
    n           = length(valores)
  )
}

#' Validar vector numérico
#'
#' @param x Vector numérico.
#' @param min_n Número mínimo de observaciones válidas.
#' @return Lista con `x` limpio (sin NA), `n`, `na_originales`.
validar_numerico <- function(x, min_n = 2) {
  if (!is.numeric(x)) {
    stop("La variable seleccionada no es numérica.")
  }
  
  na_orig <- sum(is.na(x))
  x_limpio <- x[!is.na(x)]
  
  if (length(x_limpio) < min_n) {
    stop(sprintf("Se necesitan al menos %d valores válidos (hay %d).",
                 min_n, length(x_limpio)))
  }
  
  list(x = x_limpio, n = length(x_limpio), na_originales = na_orig)
}

#' Obtener columnas numéricas y categóricas de un data.frame
#'
#' @param df data.frame.
#' @return Lista con `numericas` y `categoricas` (nombres de columnas).
clasificar_columnas <- function(df) {
  es_num <- sapply(df, is.numeric)
  list(
    numericas   = names(df)[es_num],
    categoricas = names(df)[!es_num]
  )
}

#' Aplicar filtros categóricos a un data.frame
#'
#' @param df       data.frame.
#' @param filtros  Lista nombrada: nombre_columna = vector de valores permitidos.
#' @return data.frame filtrado.
aplicar_filtros <- function(df, filtros = NULL) {
  if (is.null(filtros) || length(filtros) == 0) return(df)
  
  for (col in names(filtros)) {
    vals <- filtros[[col]]
    if (is.null(vals) || length(vals) == 0) next
    if (!col %in% names(df)) next
    df <- df[df[[col]] %in% vals, , drop = FALSE]
  }
  df
}