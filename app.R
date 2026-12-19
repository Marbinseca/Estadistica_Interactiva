# =============================================================
# app.R
# Estadística Descriptiva Interactiva — MODO OSCURO
# Con barra de progreso, empty state accionable y glosario
# =============================================================

library(shiny)
library(bslib)
library(plotly)
library(DT)
library(dplyr)
library(readxl)
library(openxlsx)
library(zip)

source("R/datos.R")
source("R/agrupacion.R")
source("R/tabla_frecuencias.R")
source("R/medidas_tendencia.R")
source("R/medidas_dispersion.R")
source("R/medidas_apuntalamiento.R")
source("R/interpretacion.R")
source("R/graficas.R")
source("R/exportar.R")

source("modulos/mod_datos.R")
source("modulos/mod_configuracion.R")
source("modulos/mod_resultados.R")
source("modulos/mod_graficas.R")
source("modulos/mod_exportar.R")

tema <- bs_theme(
  version      = 5,
  bg           = "#121212",
  fg           = "#E8E8E8",
  primary      = "#E86A17",
  secondary    = "#6C757D",
  success      = "#F2B705",
  info         = "#F2B705",
  warning      = "#E86A17",
  danger       = "#E74C3C",
  base_font    = "Segoe UI",
  heading_font = "Segoe UI"
)

plotly_oscuro <- function(p) {
  p %>% layout(
    plot_bgcolor  = "#1E1E1E",
    paper_bgcolor = "#1E1E1E",
    font          = list(color = "#E8E8E8"),
    xaxis         = list(gridcolor = "#333333", zerolinecolor = "#444444"),
    yaxis         = list(gridcolor = "#333333", zerolinecolor = "#444444")
  )
}

# ---- Barra de progreso ----
barra_progreso_ui <- function(seccion_actual, datos_ok, config_ok,
                              resultados_ok, graficas_ok, exportar_ok) {
  paso <- function(id, numero, etiqueta, icono, ok, habilitado = TRUE) {
    clases <- c("paso")
    if (ok) clases <- c(clases, "completado")
    if (id == seccion_actual) clases <- c(clases, "actual")
    if (!habilitado) clases <- c(clases, "paso-deshabilitado")
    icono_mostrar <- if (ok) "✅" else icono
    tags$a(
      class = paste(clases, collapse = " "),
      href  = "#",
      onclick = sprintf(
        "Shiny.setInputValue('sidebar_tabs_goto', '%s', {priority: 'event'}); return false;",
        id
      ),
      tags$span(class = "paso-icono", icono_mostrar),
      tags$span(class = "paso-numero", numero),
      tags$span(etiqueta)
    )
  }
  mensajes <- list(
    datos      = HTML("Empieza cargando tus datos: <span class='resaltado'>sube un archivo CSV/Excel</span> o <span class='resaltado'>escribe los valores a mano</span>."),
    config     = HTML("Elige la <span class='resaltado'>variable</span> y si quieres agrupar los datos en <span class='resaltado'>intervalos</span>."),
    resultados = HTML("Revisa la <span class='resaltado'>tabla de frecuencias</span> y las medidas de <span class='resaltado'>tendencia, dispersión y forma</span>."),
    graficas   = HTML("Explora las <span class='resaltado'>gráficas interactivas</span>: histograma, ojiva, boxplot, densidad, Q-Q y forma."),
    exportar   = HTML("Descarga tus resultados en <span class='resaltado'>Excel</span> o las gráficas en <span class='resaltado'>PNG</span>.")
  )
  tagList(
    div(class = "pasos-container",
        div(class = "pasos-lista",
            paso("datos",      1, "Cargar datos",  "📥", datos_ok,      TRUE),
            paso("config",     2, "Configurar",    "⚙️", config_ok,     datos_ok),
            paso("resultados", 3, "Resultados",    "📋", resultados_ok, config_ok),
            paso("graficas",   4, "Gráficas",      "📈", graficas_ok,   resultados_ok),
            paso("exportar",   5, "Exportar",      "💾", exportar_ok,   resultados_ok)
        ),
        div(class = "paso-mensaje", mensajes[[seccion_actual]])
    )
  )
}

# =============================================================
# VISTAS
# =============================================================
vista_datos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Vista previa de datos"),
    card(card_header("📋 Datos cargados"), card_body(DTOutput(ns("tabla_datos"))))
  )
}
vista_datos_server <- function(id, df) {
  moduleServer(id, function(input, output, session) {
    output$tabla_datos <- renderDT({
      req(df())
      datatable(df(), rownames = FALSE,
                options = list(pageLength = 10, scrollX = TRUE, dom = "ftip"))
    })
  })
}

vista_config_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Configuración actual"),
    card(card_header("⚙️ Parámetros aplicados"), card_body(uiOutput(ns("resumen_config"))))
  )
}
vista_config_server <- function(id, cfg) {
  moduleServer(id, function(input, output, session) {
    output$resumen_config <- renderUI({
      if (is.null(cfg())) {
        return(div(class = "alert alert-warning",
                   "Aún no has aplicado una configuración."))
      }
      c <- cfg()
      filas <- list(
        tags$tr(tags$th("Variable"), tags$td(c$variable)),
        tags$tr(tags$th("Tipo de tabla"), tags$td(c$tipo_tabla))
      )
      if (c$tipo_tabla == "agrupada") {
        filas <- c(filas, list(
          tags$tr(tags$th("Modo de agrupación"), tags$td(c$modo_agrup)),
          tags$tr(tags$th("k"), tags$td(ifelse(is.null(c$k), "—", c$k))),
          tags$tr(tags$th("a"), tags$td(ifelse(is.null(c$a), "—", c$a)))
        ))
      }
      tags$table(class = "table table-sm", filas)
    })
  })
}

vista_resultados_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Resultados"),
    card(card_header("📋 Tabla de frecuencias"),
         card_body(uiOutput(ns("info_tabla")), DTOutput(ns("tabla_frec")))),
    card(card_header("🎯 Tendencia central"), card_body(uiOutput(ns("tendencia")))),
    card(card_header("📏 Medidas de dispersión"), card_body(uiOutput(ns("dispersion")))),
    card(card_header("📐 Medidas de apuntalamiento (forma)"), card_body(uiOutput(ns("apuntalamiento"))))
  )
}
vista_resultados_server <- function(id, res) {
  moduleServer(id, function(input, output, session) {
    output$info_tabla <- renderUI({
      r <- res(); req(r)
      txt <- if (r$tipo_tabla == "agrupada") {
        sprintf("Variable: %s · n = %d · Método: %s → k = %d, a = %.2f",
                r$variable, r$n, r$params$modo_usado, r$params$k, r$params$a)
      } else {
        sprintf("Variable: %s · n = %d · Datos no agrupados", r$variable, r$n)
      }
      div(class = "alert alert-info", txt)
    })
    output$tabla_frec <- renderDT({
      r <- res(); req(r)
      tab <- if (r$tipo_tabla == "no_agrupada") r$tabla else agregar_total(r$tabla)
      datatable(tab, rownames = FALSE,
                options = list(dom = "t", pageLength = 30,
                               columnDefs = list(list(targets = "_all", className = "dt-center")))) %>%
        formatRound(columns = intersect(c("Lím.Inf", "Lím.Sup", "Marca de clase"), names(tab)),
                    digits = 2)
    })
    output$tendencia <- renderUI({
      r <- res(); req(r); t <- r$tendencia
      tagList(
        tags$table(class = "table table-sm",
          tags$tr(tags$th("Media"),   tags$td(sprintf("%.4f", t$media))),
          tags$tr(tags$th("Mediana"), tags$td(sprintf("%.4f", t$mediana))),
          tags$tr(tags$th("Moda"),    tags$td(sprintf("%.4f", t$moda)))
        ),
        tags$small(class = "text-muted", sprintf("Fórmula aplicada: datos %s.", t$tipo)),
        tags$details(class = "detalle-ayuda",
                     tags$summary("▶ ¿Qué significa esto?"),
                     div(class = "detalle-contenido", explicacion_tarjeta("tendencia")))
      )
    })
    output$dispersion <- renderUI({
      r <- res(); req(r); d <- r$dispersion; iv <- r$interp
      fila_sem <- function(label, valor, sufijo, sem) {
        tags$tr(tags$th(label),
                tags$td(sprintf("%.4f%s", valor, sufijo)),
                tags$td(tags$span(style = sprintf("color:%s; font-weight:700;", sem$color), sem$texto)))
      }
      tagList(
        tags$table(class = "table table-sm",
          tags$tr(tags$th("Rango"),                    tags$td(sprintf("%.4f", d$rango))),
          tags$tr(tags$th("Varianza muestral (s²)"),   tags$td(sprintf("%.4f", d$var_muestral))),
          tags$tr(tags$th("Desv. estándar (s)"),       tags$td(sprintf("%.4f", d$sd_muestral))),
          tags$tr(tags$th("Varianza poblacional (σ²)"),tags$td(sprintf("%.4f", d$var_poblacional))),
          fila_sem("Coef. variación (CV)",             d$cv, "%", iv$cv),
          tags$tr(tags$th("Error estándar"),           tags$td(sprintf("%.4f", d$error_est))),
          tags$tr(tags$th("Q1"),                        tags$td(sprintf("%.4f", d$q1))),
          tags$tr(tags$th("Q3"),                        tags$td(sprintf("%.4f", d$q3))),
          tags$tr(tags$th("Rango intercuartílico"),    tags$td(sprintf("%.4f", d$ric))),
          tags$tr(tags$th("Desviación media"),         tags$td(sprintf("%.4f", d$desv_media)))
        ),
        tags$details(class = "detalle-ayuda",
                     tags$summary("▶ ¿Qué significa esto?"),
                     div(class = "detalle-contenido", explicacion_tarjeta("dispersion")))
      )
    })
    output$apuntalamiento <- renderUI({
      r <- res(); req(r); f <- r$forma; iv <- r$interp
      fila_sem <- function(label, valor, sem) {
        tags$tr(tags$th(label),
                tags$td(sprintf("%.4f", valor)),
                tags$td(tags$span(style = sprintf("color:%s; font-weight:700;", sem$color), sem$texto)))
      }
      tagList(
        tags$table(class = "table table-sm",
          fila_sem("Asimetría Fisher",   f$asimetria_fisher,  iv$asimetria),
          fila_sem("Asimetría Pearson",  f$asimetria_pearson, iv$asim_pearson),
          fila_sem("Curtosis (exceso)",  f$curtosis_exceso,   iv$curtosis),
          tags$tr(tags$th("Curtosis percentílica"), tags$td(sprintf("%.4f", f$curtosis_percentil))),
          tags$tr(tags$th("Coef. Pearson (asociación)"), tags$td(sprintf("%.4f", f$coef_pearson)))
        ),
        tags$details(class = "detalle-ayuda",
                     tags$summary("▶ ¿Qué significa esto?"),
                     div(class = "detalle-contenido", explicacion_tarjeta("forma")))
      )
    })
  })
}

vista_graficas_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Gráficas interactivas"),
    card(card_header("📊 Histograma y polígono"),
         card_body(plotlyOutput(ns("g_histograma"), height = "420px"))),
    card(card_header("📈 Ojiva (frecuencia acumulada)"),
         card_body(plotlyOutput(ns("g_ojiva"), height = "420px"))),
    card(card_header("📦 Boxplot"),
         card_body(plotlyOutput(ns("g_boxplot"), height = "420px"))),
    card(card_header("🌊 Densidad empírica vs normal"),
         card_body(plotlyOutput(ns("g_densidad"), height = "420px"))),
    card(card_header("📉 Q-Q plot"),
         card_body(uiOutput(ns("qq_r2")),
                   plotlyOutput(ns("g_qq"), height = "420px"))),
    card(card_header("🎭 Forma: asimetría y curtosis"),
         card_body(plotlyOutput(ns("g_forma"), height = "420px")))
  )
}
vista_graficas_server <- function(id, res) {
  moduleServer(id, function(input, output, session) {
    r <- reactive({ req(res()); res() })
    output$g_histograma <- renderPlotly({
      req(r())
      if (r()$tipo_tabla != "agrupada")
        return(plotly_oscuro(plot_ly() %>% layout(title = "Selecciona tabla AGRUPADA")))
      plotly_oscuro(grafica_histograma(r()$tabla, r()$params, TRUE, FALSE))
    })
    output$g_ojiva <- renderPlotly({
      req(r())
      if (r()$tipo_tabla != "agrupada")
        return(plotly_oscuro(plot_ly() %>% layout(title = "Selecciona tabla AGRUPADA")))
      plotly_oscuro(grafica_ojiva(r()$tabla, "absoluta"))
    })
    output$g_boxplot <- renderPlotly({ req(r()); plotly_oscuro(grafica_boxplot(r()$x)) })
    output$g_densidad <- renderPlotly({ req(r()); plotly_oscuro(grafica_densidad(r()$x)) })
    qq_res <- reactive({ req(r()); grafica_qq(r()$x) })
    output$qq_r2 <- renderUI({
      req(qq_res())
      div(class = "alert alert-info", sprintf("R² del ajuste normal: %.4f", qq_res()$r2))
    })
    output$g_qq <- renderPlotly({ req(qq_res()); plotly_oscuro(qq_res()$grafica) })
    output$g_forma <- renderPlotly({ req(r()); plotly_oscuro(grafica_forma(r()$x, r()$forma, r()$interp)) })
  })
}

vista_exportar_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Exportar resultados"),
    card(card_header("💾 Descargas disponibles"),
         card_body(
           p("Usa el panel lateral (bloque '5. Exportar') para descargar:"),
           tags$ul(
             tags$li("Reporte Excel con hojas múltiples."),
             tags$li("ZIP con las gráficas en PNG.")
           )
         ))
  )
}

# =============================================================
# UI
# =============================================================
ui <- fluidPage(
  theme = tema,
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")),
  
  div(class = "app-header",
      div(
        div(class = "titulo",
            "📊 Estadística ", tags$span(class = "acento", "Descriptiva"), " Interactiva"),
        div(class = "subtitulo",
            "Análisis descriptivo completo · frecuencias, medidas y forma")
      ),
      div(class = "header-acciones",
          actionButton("btn_glosario", "📖 Glosario", class = "btn-header")
      )
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      div(class = "sidebar-panel",
        radioButtons(
          inputId  = "seccion",
          label    = NULL,
          choiceNames = list(
            tagList(tags$span("1. "), tags$b("Datos")),
            tagList(tags$span("2. "), tags$b("Configuración")),
            tagList(tags$span("3. "), tags$b("Resultados")),
            tagList(tags$span("4. "), tags$b("Gráficas")),
            tagList(tags$span("5. "), tags$b("Exportar"))
          ),
          choiceValues = c("datos", "config", "resultados", "graficas", "exportar"),
          selected     = "datos"
        ),
        hr(),
        conditionalPanel("input.seccion == 'datos'",      mod_datos_ui("datos")),
        conditionalPanel("input.seccion == 'config'",     mod_configuracion_ui("config")),
        conditionalPanel("input.seccion == 'resultados'", mod_resultados_ui("resultados")),
        conditionalPanel("input.seccion == 'graficas'",   mod_graficas_ui("graficas")),
        conditionalPanel("input.seccion == 'exportar'",   mod_exportar_ui("exportar"))
      )
    ),
    mainPanel(
      width = 8,
      uiOutput("barra_progreso"),
      uiOutput("contenido_principal")
    )
  )
)

# =============================================================
# SERVER
# =============================================================
server <- function(input, output, session) {
  
  datos_crudos      <- reactiveVal(NULL)
  variable_manual   <- reactiveVal(NULL)
  config_aplicada   <- reactiveVal(NULL)
  filtros_aplicados <- reactiveVal(NULL)
  resultados        <- reactiveVal(NULL)
  graficas_visitada <- reactiveVal(FALSE)
  exportar_visitado <- reactiveVal(FALSE)
  
  # Detectar entradas a gráficas y exportar
  observe({
    if (!is.null(input$seccion) && input$seccion == "graficas" && !is.null(resultados()))
      graficas_visitada(TRUE)
    if (!is.null(input$seccion) && input$seccion == "exportar" && !is.null(resultados()))
      exportar_visitado(TRUE)
  })
  
  # Clic en pasos de la barra
  observeEvent(input$sidebar_tabs_goto, {
    updateRadioButtons(session, "seccion", selected = input$sidebar_tabs_goto)
  })
  
  # Modales y acciones del empty state
  observeEvent(input$btn_glosario, {
    showModal(modalDialog(
      title = "📖 Glosario",
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Cerrar"),
      HTML("<table class='table table-sm'>
        <tr><th>Término</th><th>Explicación sencilla</th></tr>
        <tr><td>Variable</td><td>Lo que estás midiendo (edad, nota, estatura).</td></tr>
        <tr><td>Frecuencia</td><td>Cuántas veces aparece un valor.</td></tr>
        <tr><td>Intervalo</td><td>Un rango de valores (por ejemplo, de 18 a 25 años).</td></tr>
        <tr><td>Marca de clase</td><td>El punto medio del intervalo.</td></tr>
        <tr><td>Media</td><td>El promedio.</td></tr>
        <tr><td>Mediana</td><td>El valor del centro.</td></tr>
        <tr><td>Moda</td><td>El valor que más se repite.</td></tr>
        <tr><td>Desviación estándar</td><td>Qué tanto se alejan los datos de la media.</td></tr>
        <tr><td>Coef. variación</td><td>La desviación estándar como porcentaje de la media.</td></tr>
        <tr><td>Asimetría</td><td>Si la distribución se inclina hacia un lado.</td></tr>
        <tr><td>Curtosis</td><td>Si la distribución es puntiaguda o plana.</td></tr>
        <tr><td>Outlier</td><td>Un valor muy alejado del resto.</td></tr>
      </table>")
    ))
  })
  
  observeEvent(input$empty_archivo, {
    updateRadioButtons(session, "seccion", selected = "datos")
    updateRadioButtons(session, "datos-fuente", selected = "archivo")
  })
  observeEvent(input$empty_manual, {
    updateRadioButtons(session, "seccion", selected = "datos")
    updateRadioButtons(session, "datos-fuente", selected = "manual")
  })
  observeEvent(input$empty_ejemplo, {
    # Simula clic en "Cargar datos de ejemplo" del módulo
    session$sendInputMessage("datos-cargar_ejemplo", list(value = 1))
  })
  
  # Datos filtrados
  datos_filtrados <- reactive({
    req(datos_crudos())
    df <- datos_crudos()
    if (!is.null(filtros_aplicados())) df <- aplicar_filtros(df, filtros_aplicados())
    df
  })
  
  # Módulos
  mod_datos_server("datos", datos_crudos, variable_manual)
  mod_configuracion_server("config", datos_crudos, variable_manual,
                           config_aplicada, filtros_aplicados)
  mod_resultados_server("resultados", datos_filtrados, config_aplicada, resultados)
  mod_graficas_server("graficas", resultados)
  mod_exportar_server("exportar", resultados)
  
  # Vistas
  vista_datos_server("v_datos", datos_filtrados)
  vista_config_server("v_config", config_aplicada)
  vista_resultados_server("v_resultados", resultados)
  vista_graficas_server("v_graficas", resultados)
  
  # Barra de progreso
  output$barra_progreso <- renderUI({
    barra_progreso_ui(
      seccion_actual = if (is.null(input$seccion)) "datos" else input$seccion,
      datos_ok       = !is.null(datos_crudos()),
      config_ok      = !is.null(config_aplicada()),
      resultados_ok  = !is.null(resultados()),
      graficas_ok    = isTRUE(graficas_visitada()),
      exportar_ok    = isTRUE(exportar_visitado())
    )
  })
  
  # Contenido principal
  output$contenido_principal <- renderUI({
    if (is.null(datos_crudos())) {
      return(
        div(class = "empty-state",
            div(class = "icono", "📊"),
            div(class = "titulo", "¡Bienvenido a Estadística Descriptiva!"),
            div(class = "texto", "Para empezar, elige una opción:"),
            div(class = "empty-acciones",
                actionButton("empty_archivo", "📁 Subir CSV/Excel",
                             class = "btn-empty"),
                actionButton("empty_manual", "✏️ Escribir a mano",
                             class = "btn-empty"),
                actionButton("empty_ejemplo", "🧪 Usar ejemplo",
                             class = "btn-empty")
            ),
            tags$br(),
            tags$small(class = "text-muted",
                       "💡 ¿No tienes datos? Pulsa 'Usar ejemplo' y te cargamos 20 edades para que practiques.")
        )
      )
    }
    sec <- input$seccion
    if (is.null(sec) || sec == "datos")      vista_datos_ui("v_datos")
    else if (sec == "config")                vista_config_ui("v_config")
    else if (sec == "resultados")            vista_resultados_ui("v_resultados")
    else if (sec == "graficas")              vista_graficas_ui("v_graficas")
    else if (sec == "exportar")              vista_exportar_ui("v_exportar")
  })
}

shinyApp(ui, server)