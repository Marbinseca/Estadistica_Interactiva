# =============================================================
# modulos/mod_resultados.R
# Bloque 3: Tabla de frecuencias + tendencia + dispersión + forma
# =============================================================

mod_resultados_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h4("📋 Tabla de frecuencias"),
    uiOutput(ns("info_tabla")),
    DTOutput(ns("tabla_frec")),
    hr(),
    h4("🎯 Tendencia central"),
    uiOutput(ns("tendencia")),
    hr(),
    h4("📏 Medidas de dispersión"),
    uiOutput(ns("dispersion")),
    hr(),
    h4("📐 Medidas de apuntalamiento (forma)"),
    uiOutput(ns("apuntalamiento"))
  )
}

mod_resultados_server <- function(id, datos_filtrados, config_aplicada, resultados) {
  moduleServer(id, function(input, output, session) {
    
    observe({
      cfg <- config_aplicada()
      req(cfg, datos_filtrados())
      df <- datos_filtrados()
      if (!cfg$variable %in% names(df)) return(NULL)
      validacion <- validar_numerico(df[[cfg$variable]])
      x <- validacion$x
      if (cfg$tipo_tabla == "no_agrupada") {
        tabla <- tabla_no_agrupada(x); params <- NULL
      } else {
        res <- tabla_agrupada(x, k = cfg$k, a = cfg$a, modo = cfg$modo_agrup)
        tabla <- res$tabla; params <- res$parametros
      }
      tendencia  <- calcular_tendencia(x = x, tabla = tabla, tipo = cfg$tipo_tabla)
      dispersion <- calcular_dispersion(x = x, tabla = tabla, tipo = cfg$tipo_tabla)
      forma      <- calcular_forma(x = x, tabla = tabla, tipo = cfg$tipo_tabla)
      interp     <- construir_interpretaciones(dispersion, forma)
      resultados(list(
        variable = cfg$variable, tipo_tabla = cfg$tipo_tabla,
        x = x, n = validacion$n, na_orig = validacion$na_originales,
        tabla = tabla, params = params,
        tendencia = tendencia, dispersion = dispersion,
        forma = forma, interp = interp
      ))
    })
    
    output$info_tabla <- renderUI({
      r <- resultados(); req(r)
      txt <- if (r$tipo_tabla == "agrupada") {
        sprintf("Variable: %s · n = %d · Método: %s → k = %d, a = %.2f",
                r$variable, r$n, r$params$modo_usado, r$params$k, r$params$a)
      } else {
        sprintf("Variable: %s · n = %d · Datos no agrupados", r$variable, r$n)
      }
      div(class = "alert alert-info", txt)
    })
    
    output$tabla_frec <- renderDT({
      r <- resultados(); req(r)
      tab <- if (r$tipo_tabla == "no_agrupada") r$tabla else agregar_total(r$tabla)
      datatable(tab, rownames = FALSE,
                options = list(dom = "t", pageLength = 30,
                               columnDefs = list(list(targets = "_all", className = "dt-center")))) %>%
        formatRound(columns = intersect(c("Lím.Inf", "Lím.Sup", "Marca de clase"), names(tab)),
                    digits = 2)
    })
    
    output$tendencia <- renderUI({
      r <- resultados(); req(r); t <- r$tendencia
      tagList(
        tags$table(
          class = "table table-sm",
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
      r <- resultados(); req(r); d <- r$dispersion; iv <- r$interp
      fila_sem <- function(label, valor, sufijo, sem) {
        tags$tr(
          tags$th(label),
          tags$td(sprintf("%.4f%s", valor, sufijo)),
          tags$td(tags$span(style = sprintf("color:%s; font-weight:700;", sem$color), sem$texto))
        )
      }
      tagList(
        tags$table(
          class = "table table-sm",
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
      r <- resultados(); req(r); f <- r$forma; iv <- r$interp
      fila_sem <- function(label, valor, sem) {
        tags$tr(
          tags$th(label),
          tags$td(sprintf("%.4f", valor)),
          tags$td(tags$span(style = sprintf("color:%s; font-weight:700;", sem$color), sem$texto))
        )
      }
      tagList(
        tags$table(
          class = "table table-sm",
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