# =============================================================
# modulos/mod_configuracion.R
# Bloque 2: Variable, tipo de tabla, k/a, vista previa, filtros
# =============================================================

mod_configuracion_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h4("📌 Variable"),
    uiOutput(ns("selector_variable")),
    
    h4("📊 Tipo de tabla"),
    radioButtons(
      ns("tipo_tabla"), NULL,
      choices  = c("No agrupada" = "no_agrupada",
                   "Agrupada"    = "agrupada"),
      selected = "no_agrupada"
    ),
    
    # ---- Solo si Agrupada ----
    conditionalPanel(
      condition = sprintf("input['%s'] == 'agrupada'", ns("tipo_tabla")),
      h5("📏 Modo de agrupación"),
      radioButtons(
        ns("modo_agrup"), NULL,
        choices  = c("Sturges (automático)" = "sturges",
                     "Manual"               = "manual"),
        selected = "sturges"
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("modo_agrup")),
        numericInput(ns("k_manual"), "Nº intervalos (k)", value = NA, min = 2, step = 1),
        numericInput(ns("a_manual"), "Amplitud (a)",       value = NA, min = 0, step = 0.01),
        helpText("Ambos opcionales. Si dejas vacío, se aplica Sturges.")
      ),
      hr(),
      h5("👁️ Vista previa"),
      uiOutput(ns("vista_previa")),
      actionButton(ns("aplicar"), "✅ Aplicar configuración", class = "btn-primary")
    ),
    
    # ---- Filtros categóricos ----
    uiOutput(ns("filtros_ui"))
  )
}

mod_configuracion_server <- function(id, datos_crudos, variable_manual,
                                     config_aplicada, filtros_aplicados) {
  moduleServer(id, function(input, output, session) {
    
    # Detectar columnas numéricas y categóricas
    columnas <- reactive({
      req(datos_crudos())
      clasificar_columnas(datos_crudos())
    })
    
    # Selector de variable (solo si hay datos y columnas numéricas)
    output$selector_variable <- renderUI({
      req(columnas())
      cols <- columnas()$numericas
      if (length(cols) == 0) {
        return(div(class = "alert alert-warning", "No hay columnas numéricas."))
      }
      seleccion <- if (!is.null(variable_manual()) && variable_manual() %in% cols) {
        variable_manual()
      } else {
        cols[1]
      }
      selectInput(session$ns("variable"), NULL, choices = cols, selected = seleccion)
    })
    
    # Vector numérico actual
    vector_actual <- reactive({
      req(datos_crudos(), input$variable)
      validar_numerico(datos_crudos()[[input$variable]])
    })
    
    # Vista previa de agrupación (antes de aplicar)
    output$vista_previa <- renderUI({
      req(vector_actual())
      req(input$tipo_tabla == "agrupada")
      
      x <- vector_actual()$x
      k <- if (is.na(input$k_manual)) NULL else input$k_manual
      a <- if (is.na(input$a_manual)) NULL else input$a_manual
      
      tryCatch({
        vp <- vista_previa_agrupacion(x, k = k, a = a, modo = input$modo_agrup)
        
        # ¿Hay inconsistencia si vienen ambos?
        aviso <- NULL
        if (input$modo_agrup == "manual" && !is.na(input$k_manual) && !is.na(input$a_manual)) {
          aviso <- div(class = "alert alert-warning",
                       "Se ingresaron k y a. Prevalece k; a se recalcula.")
        }
        
        tagList(
          aviso,
          tags$table(
            class = "table table-sm table-bordered",
            tags$tr(tags$th("n"), tags$td(vp$n)),
            tags$tr(tags$th("Rango"), tags$td(round(vp$rango, 4))),
            tags$tr(tags$th("k"), tags$td(vp$k)),
            tags$tr(tags$th("a"), tags$td(vp$a)),
            tags$tr(tags$th("Min"), tags$td(vp$min)),
            tags$tr(tags$th("Max"), tags$td(vp$max)),
            tags$tr(tags$th("Breaks"), tags$td(paste(round(vp$breaks, 2), collapse = ", "))),
            tags$tr(tags$th("Modo usado"), tags$td(vp$modo_usado))
          )
        )
      }, error = function(e) {
        div(class = "alert alert-danger", conditionMessage(e))
      })
    })
    
    # Aplicar configuración
    observeEvent(input$aplicar, {
      req(input$variable, input$tipo_tabla)
      
      if (input$tipo_tabla == "agrupada") {
        k <- if (is.na(input$k_manual)) NULL else input$k_manual
        a <- if (is.na(input$a_manual)) NULL else input$a_manual
        config_aplicada(list(
          variable   = input$variable,
          tipo_tabla = "agrupada",
          modo_agrup = input$modo_agrup,
          k          = k,
          a          = a
        ))
      } else {
        config_aplicada(list(
          variable   = input$variable,
          tipo_tabla = "no_agrupada"
        ))
      }
    })
    
    # ---- Filtros categóricos ----
    output$filtros_ui <- renderUI({
      req(columnas())
      cats <- columnas()$categoricas
      if (length(cats) == 0) return(NULL)
      
      tagList(
        hr(),
        h4("🔎 Filtros"),
        selectInput(session$ns("col_filtro"), "Columna categórica",
                    choices = c("(ninguna)" = "", cats)),
        uiOutput(session$ns("valores_filtro")),
        actionButton(session$ns("aplicar_filtro"), "Aplicar filtro",
                     class = "btn-secondary btn-sm")
      )
    })
    
    output$valores_filtro <- renderUI({
      req(input$col_filtro, nzchar(input$col_filtro))
      vals <- unique(datos_crudos()[[input$col_filtro]])
      checkboxGroupInput(session$ns("valores_sel"), "Valores",
                         choices = vals, selected = vals)
    })
    
    observeEvent(input$aplicar_filtro, {
      if (is.null(input$col_filtro) || !nzchar(input$col_filtro)) {
        filtros_aplicados(NULL)
      } else {
        filtros_aplicados(setNames(list(input$valores_sel), input$col_filtro))
      }
    })
  })
}