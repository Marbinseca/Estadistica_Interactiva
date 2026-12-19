# =============================================================
# modulos/mod_datos.R
# Bloque 1: Fuente de datos (archivo CSV/Excel o entrada manual)
# =============================================================

mod_datos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h4("📌 Fuente de datos"),
    radioButtons(
      ns("fuente"), NULL,
      choices  = c("Archivo (CSV / Excel)" = "archivo",
                   "Entrada manual"        = "manual"),
      selected = "archivo"
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'archivo'", ns("fuente")),
      fileInput(ns("archivo"), "📁 Selecciona archivo",
                accept = c(".csv", ".xlsx", ".xls")),
      checkboxInput(ns("tiene_encabezado"), "El archivo tiene encabezado", TRUE),
      selectInput(ns("sep"), "Separador (solo CSV)",
                  choices = c("Coma" = ",", "Punto y coma" = ";", "Tabulador" = "\t"),
                  selected = ",")
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'manual'", ns("fuente")),
      textInput(ns("nombre_manual"), "✏️ Nombre de la variable",
                value = "variable", placeholder = "ej. edad"),
      textAreaInput(ns("valores_manual"),
                    "✏️ Valores (separados por coma)",
                    rows = 5,
                    placeholder = "18, 22, 25, 30, 34, ..."),
      helpText("Los valores no numéricos se descartan automáticamente.")
    ),
    actionButton(ns("procesar"), "🔄 Procesar datos", class = "btn-primary"),
    br(), br(),
    actionButton(ns("cargar_ejemplo"), "🧪 Cargar datos de ejemplo",
                 class = "btn-secondary btn-sm"),
    hr(),
    uiOutput(ns("estado"))
  )
}

mod_datos_server <- function(id, datos_crudos, variable_manual) {
  moduleServer(id, function(input, output, session) {
    
    estado <- reactiveVal(list(tipo = "vacio", mensaje = "Sin datos cargados."))
    
    observeEvent(input$procesar, {
      req(input$fuente)
      tryCatch({
        if (input$fuente == "archivo") {
          req(input$archivo)
          ext <- tolower(tools::file_ext(input$archivo$name))
          tipo <- if (ext %in% c("xlsx", "xls")) "excel" else "csv"
          df <- leer_archivo(
            ruta   = input$archivo$datapath,
            tipo   = tipo,
            header = input$tiene_encabezado,
            sep    = input$sep
          )
          datos_crudos(df)
          variable_manual(NULL)
          estado(list(tipo = "ok",
                      mensaje = sprintf("Archivo cargado: %d filas × %d columnas.",
                                        nrow(df), ncol(df))))
        } else {
          nombre <- trimws(input$nombre_manual)
          if (!nzchar(nombre)) nombre <- "variable"
          res <- parsear_manual(input$valores_manual, nombre = nombre)
          df <- data.frame(res$valores); names(df) <- nombre
          datos_crudos(df)
          variable_manual(nombre)
          msg <- sprintf("%d valores cargados en la variable '%s'.", res$n, nombre)
          if (length(res$descartados) > 0) {
            msg <- paste0(msg, sprintf(" Se descartaron %d valores no numéricos.",
                                       length(res$descartados)))
          }
          estado(list(tipo = "ok", mensaje = msg))
        }
      }, error = function(e) {
        estado(list(tipo = "error",
                    mensaje = paste("No pudimos procesar los datos:", conditionMessage(e))))
      })
    })
    
    observeEvent(input$cargar_ejemplo, {
      tryCatch({
        ruta <- "data/ejemplo_edad.csv"
        if (!file.exists(ruta)) {
          estado(list(tipo = "error", mensaje = "No se encontró el archivo de ejemplo."))
          return()
        }
        df <- read.csv(ruta, stringsAsFactors = FALSE)
        datos_crudos(df)
        variable_manual(NULL)
        estado(list(tipo = "ok",
                    mensaje = sprintf("Se cargaron %d filas de ejemplo. Ahora ve a '2. Configuración'.",
                                      nrow(df))))
      }, error = function(e) {
        estado(list(tipo = "error", mensaje = conditionMessage(e)))
      })
    })
    
    output$estado <- renderUI({
      e <- estado()
      if (e$tipo == "vacio") {
        div(class = "alert alert-secondary", e$mensaje)
      } else if (e$tipo == "ok") {
        div(class = "alert alert-success", "✅ ", e$mensaje)
      } else {
        div(class = "alert alert-danger", "❌ ", e$mensaje)
      }
    })
    return(estado)
  })
}