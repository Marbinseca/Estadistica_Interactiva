# =============================================================
# modulos/mod_graficas.R
# Bloque 4: Las 6 gráficas interactivas en Plotly
# =============================================================

mod_graficas_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tabsetPanel(
      id = ns("subtab"),
      
      tabPanel("📊 Histograma",
        br(),
        fluidRow(
          column(3, checkboxInput(ns("hist_poligono"), "Polígono", TRUE)),
          column(3, checkboxInput(ns("hist_normal"),   "Normal teórica", FALSE))
        ),
        plotlyOutput(ns("g_histograma"), height = "480px")
      ),
      
      tabPanel("📈 Ojiva",
        br(),
        radioButtons(ns("ojiva_tipo"), "Tipo",
                     choices = c("Absoluta (F_i)" = "absoluta",
                                 "Relativa (F_r)" = "relativa"),
                     inline = TRUE),
        plotlyOutput(ns("g_ojiva"), height = "480px")
      ),
      
      tabPanel("📦 Boxplot",
        br(),
        plotlyOutput(ns("g_boxplot"), height = "480px")
      ),
      
      tabPanel("🌊 Densidad",
        br(),
        fluidRow(
          column(3, checkboxInput(ns("dens_media"),   "Media", TRUE)),
          column(3, checkboxInput(ns("dens_mediana"), "Mediana", TRUE))
        ),
        plotlyOutput(ns("g_densidad"), height = "480px")
      ),
      
      tabPanel("📉 Q-Q plot",
        br(),
        uiOutput(ns("qq_r2")),
        plotlyOutput(ns("g_qq"), height = "480px")
      ),
      
      tabPanel("🎭 Forma",
        br(),
        plotlyOutput(ns("g_forma"), height = "480px")
      )
    )
  )
}

mod_graficas_server <- function(id, resultados) {
  moduleServer(id, function(input, output, session) {
    
    r <- reactive({ req(resultados()); resultados() })
    
    # 1) Histograma
    output$g_histograma <- renderPlotly({
      req(r())
      if (r()$tipo_tabla != "agrupada") {
        return(plot_ly() %>% layout(title = "Selecciona tabla AGRUPADA para el histograma"))
      }
      grafica_histograma(
        r()$tabla, r()$params,
        mostrar_poligono = isTRUE(input$hist_poligono),
        mostrar_normal   = isTRUE(input$hist_normal)
      )
    })
    
    # 2) Ojiva
    output$g_ojiva <- renderPlotly({
      req(r())
      if (r()$tipo_tabla != "agrupada") {
        return(plot_ly() %>% layout(title = "Selecciona tabla AGRUPADA para la ojiva"))
      }
      grafica_ojiva(r()$tabla, tipo = input$ojiva_tipo)
    })
    
    # 3) Boxplot
    output$g_boxplot <- renderPlotly({
      req(r())
      grafica_boxplot(r()$x)
    })
    
    # 4) Densidad
    output$g_densidad <- renderPlotly({
      req(r())
      grafica_densidad(r()$x,
                       mostrar_media   = isTRUE(input$dens_media),
                       mostrar_mediana = isTRUE(input$dens_mediana))
    })
    
    # 5) Q-Q plot
    qq_res <- reactive({
      req(r())
      grafica_qq(r()$x)
    })
    
    output$qq_r2 <- renderUI({
      req(qq_res())
      div(class = "alert alert-info",
          sprintf("R² del ajuste normal: %.4f", qq_res()$r2))
    })
    
    output$g_qq <- renderPlotly({
      req(qq_res())
      qq_res()$grafica
    })
    
    # 6) Forma
    output$g_forma <- renderPlotly({
      req(r())
      grafica_forma(r()$x, r()$forma, r()$interp)
    })
  })
}