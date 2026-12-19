# =============================================================
# modulos/mod_exportar.R
# Bloque 5: Exportación a Excel (hojas múltiples) y ZIP de PNGs
# =============================================================

mod_exportar_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h4("📊 Reporte Excel"),
    checkboxGroupInput(
      ns("hojas_excel"), "Incluir en el Excel:",
      choices = c(
        "Tabla de frecuencias"     = "tabla",
        "Tendencia central"        = "tendencia",
        "Dispersión"               = "dispersion",
        "Apuntalamiento"           = "forma",
        "Parámetros de agrupación" = "params"
      ),
      selected = c("tabla", "tendencia", "dispersion", "forma", "params")
    ),
    downloadButton(ns("descargar_excel"), "⬇️ Descargar Excel", class = "btn-success"),
    
    hr(),
    
    h4("🖼️ Gráficas PNG"),
    checkboxGroupInput(
      ns("graficas_png"), "Incluir en el ZIP:",
      choices = c(
        "Histograma"  = "histograma",
        "Ojiva"       = "ojiva",
        "Boxplot"     = "boxplot",
        "Densidad"    = "densidad",
        "Q-Q plot"    = "qq",
        "Forma"       = "forma"
      ),
      selected = c("histograma", "ojiva", "boxplot", "densidad", "qq", "forma")
    ),
    downloadButton(ns("descargar_zip"), "⬇️ Descargar ZIP de PNGs", class = "btn-success"),
    
    hr(),
    uiOutput(ns("aviso_export"))
  )
}

mod_exportar_server <- function(id, resultados) {
  moduleServer(id, function(input, output, session) {
    
    r <- reactive({ req(resultados()); resultados() })
    
    # ---- Aviso si no hay resultados ----
    output$aviso_export <- renderUI({
      if (is.null(resultados())) {
        div(class = "alert alert-warning",
            "Aún no hay resultados. Configura la variable y aplica.")
      } else {
        div(class = "alert alert-info",
            sprintf("Resultados listos para exportar (variable: %s).",
                    resultados()$variable))
      }
    })
    
    # ---- Excel ----
    output$descargar_excel <- downloadHandler(
      filename = function() {
        sprintf("reporte_%s_%s.xlsx",
                resultados()$variable,
                format(Sys.time(), "%Y%m%d_%H%M%S"))
      },
      content = function(file) {
        r <- resultados()
        hojas <- list()
        
        if ("tabla" %in% input$hojas_excel) {
          tab <- if (r$tipo_tabla == "no_agrupada") r$tabla else agregar_total(r$tabla)
          hojas[["Tabla_frecuencias"]] <- tab
        }
        if ("tendencia" %in% input$hojas_excel) {
          t <- r$tendencia
          hojas[["Tendencia"]] <- data.frame(
            Medida = c("Media", "Mediana", "Moda", "Tipo"),
            Valor  = c(t$media, t$mediana, t$moda, t$tipo)
          )
        }
        if ("dispersion" %in% input$hojas_excel) {
          d <- r$dispersion
          hojas[["Dispersion"]] <- data.frame(
            Medida = c("Rango", "Varianza muestral", "Desv. estándar",
                       "Varianza poblacional", "CV (%)", "Error estándar",
                       "Q1", "Q3", "RIC", "Desviación media"),
            Valor  = c(d$rango, d$var_muestral, d$sd_muestral,
                       d$var_poblacional, d$cv, d$error_est,
                       d$q1, d$q3, d$ric, d$desv_media)
          )
        }
        if ("forma" %in% input$hojas_excel) {
          f <- r$forma
          hojas[["Forma"]] <- data.frame(
            Medida = c("Asimetría Fisher", "Asimetría Pearson",
                       "Curtosis exceso", "Curtosis percentílica",
                       "Coef. Pearson"),
            Valor  = c(f$asimetria_fisher, f$asimetria_pearson,
                       f$curtosis_exceso, f$curtosis_percentil,
                       f$coef_pearson)
          )
        }
        if ("params" %in% input$hojas_excel && r$tipo_tabla == "agrupada") {
          p <- r$params
          hojas[["Parametros"]] <- data.frame(
            Parametro = c("Variable", "n", "Rango", "k", "a",
                          "Min", "Max", "Modo", "Breaks"),
            Valor     = c(r$variable, p$n, round(p$rango, 4),
                          p$k, p$a, p$min, p$max, p$modo_usado,
                          paste(round(p$breaks, 2), collapse = ", "))
          )
        }
        
        openxlsx::write.xlsx(hojas, file)
      }
    )
    
    # ---- ZIP de PNGs ----
    output$descargar_zip <- downloadHandler(
      filename = function() {
        sprintf("graficas_%s_%s.zip",
                resultados()$variable,
                format(Sys.time(), "%Y%m%d_%H%M%S"))
      },
      content = function(file) {
        r <- resultados()
        dir_tmp <- tempfile("graficas_")
        dir.create(dir_tmp)
        on.exit(unlink(dir_tmp, recursive = TRUE), add = TRUE)
        
        guardar_png <- function(plt, nombre) {
          ruta <- file.path(dir_tmp, paste0(nombre, ".png"))
          tryCatch({
            plotly::save_image(plt, ruta, width = 900, height = 600, scale = 2)
          }, error = function(e) {
            warning("No se pudo guardar ", nombre, ": ", conditionMessage(e))
          })
        }
        
        # Generar solo las seleccionadas
        if ("histograma" %in% input$graficas_png && r$tipo_tabla == "agrupada") {
          plt <- grafica_histograma(r$tabla, r$params,
                                    mostrar_poligono = TRUE,
                                    mostrar_normal   = FALSE)
          guardar_png(plt, "01_histograma")
        }
        if ("ojiva" %in% input$graficas_png && r$tipo_tabla == "agrupada") {
          plt <- grafica_ojiva(r$tabla, tipo = "absoluta")
          guardar_png(plt, "02_ojiva")
        }
        if ("boxplot" %in% input$graficas_png) {
          plt <- grafica_boxplot(r$x)
          guardar_png(plt, "03_boxplot")
        }
        if ("densidad" %in% input$graficas_png) {
          plt <- grafica_densidad(r$x)
          guardar_png(plt, "04_densidad")
        }
        if ("qq" %in% input$graficas_png) {
          plt <- grafica_qq(r$x)$grafica
          guardar_png(plt, "05_qqplot")
        }
        if ("forma" %in% input$graficas_png) {
          plt <- grafica_forma(r$x, r$forma, r$interp)
          guardar_png(plt, "06_forma")
        }
        
        # Empaquetar
        zip::zipr(zipfile = file, files = list.files(dir_tmp, full.names = TRUE),
                  mode = "mirror")
      }
    )
  })
}