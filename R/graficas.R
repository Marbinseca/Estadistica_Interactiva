# =============================================================
# R/graficas.R
# Funciones que devuelven objetos plotly interactivos
# Diseño: MODO OSCURO (negro / gris / amarillo / naranja / rojo)
# =============================================================

library(plotly)

# ---- Paleta modo oscuro ----
.pal <- list(
  fondo        = "#1E1E1E",
  fondo_paper  = "#1E1E1E",
  texto        = "#E8E8E8",
  texto_suave  = "#A0A0A0",
  grilla       = "#333333",
  eje          = "#555555",
  barra        = "#E86A17",   # naranja
  barra_borde  = "#1E1E1E",
  linea        = "#F2B705",   # amarillo
  normal       = "#4CAF50",   # verde
  punto        = "#F2B705",   # amarillo
  alerta       = "#E74C3C",   # rojo
  relleno_bar  = "rgba(232,106,23,0.25)",
  relleno_obs  = "rgba(242,183,5,0.20)"
)

# ---- Layout base común (modo oscuro) ----
.layout_base <- function(p, titulo, xlab, ylab) {
  p %>% layout(
    title = list(
      text = titulo,
      x    = 0.5,
      font = list(color = .pal$texto, size = 15)
    ),
    xaxis = list(
      title     = list(text = xlab, font = list(color = .pal$texto)),
      gridcolor = .pal$grilla,
      linecolor = .pal$eje,
      zerolinecolor = .pal$eje,
      tickfont  = list(color = .pal$texto)
    ),
    yaxis = list(
      title     = list(text = ylab, font = list(color = .pal$texto)),
      gridcolor = .pal$grilla,
      linecolor = .pal$eje,
      zerolinecolor = .pal$eje,
      tickfont  = list(color = .pal$texto)
    ),
    plot_bgcolor  = .pal$fondo,
    paper_bgcolor = .pal$fondo_paper,
    font          = list(color = .pal$texto, family = "Segoe UI"),
    legend        = list(
      bgcolor     = "rgba(30,30,30,0.85)",
      bordercolor = .pal$grilla,
      borderwidth = 1,
      font        = list(color = .pal$texto)
    ),
    hoverlabel = list(
      bgcolor = "#000000",
      bordercolor = .pal$barra,
      font = list(color = .pal$texto)
    ),
    hovermode = "closest",
    margin = list(l = 65, r = 30, t = 65, b = 65)
  ) %>% config(
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("lasso2d", "select2d")
  )
}

# =============================================================
# 1) Histograma + polígono de frecuencias (+ normal opcional)
# =============================================================
grafica_histograma <- function(tabla, params, mostrar_poligono = TRUE,
                               mostrar_normal = FALSE) {
  fi      <- tabla$f_i
  marca   <- tabla$`Marca de clase`
  lim_inf <- tabla$`Lím.Inf`
  lim_sup <- tabla$`Lím.Sup`
  
  p <- plot_ly()
  
  # Barras del histograma
  p <- add_trace(
    p, type = "bar",
    x = lim_inf, y = fi,
    width = lim_sup - lim_inf,
    marker = list(
      color = .pal$barra,
      line  = list(color = .pal$barra_borde, width = 1)
    ),
    name = "f_i",
    hovertemplate = "Intervalo desde: %{x:.2f}<br>f_i: %{y}<extra></extra>"
  )
  
  # Polígono de frecuencias
  if (mostrar_poligono) {
    p <- add_trace(
      p, type = "scatter", mode = "lines+markers",
      x = marca, y = fi,
      line   = list(color = .pal$linea, width = 2.5),
      marker = list(color = .pal$linea, size = 7,
                    line = list(color = "#1E1E1E", width = 1)),
      name = "Polígono",
      hovertemplate = "Marca: %{x:.2f}<br>f_i: %{y}<extra></extra>"
    )
  }
  
  # Curva normal teórica superpuesta
  if (mostrar_normal) {
    media <- sum(fi * marca) / sum(fi)
    sd_m  <- sqrt((sum(fi * marca^2) - sum(fi) * media^2) / (sum(fi) - 1))
    n <- sum(fi)
    a <- lim_sup[1] - lim_inf[1]
    xs <- seq(min(lim_inf), max(lim_sup), length.out = 120)
    ys <- dnorm(xs, mean = media, sd = sd_m) * n * a
    p <- add_trace(
      p, type = "scatter", mode = "lines",
      x = xs, y = ys,
      line = list(color = .pal$normal, width = 2, dash = "dash"),
      name = "Normal teórica",
      hoverinfo = "skip"
    )
  }
  
  .layout_base(p,
               "Histograma y polígono de frecuencias",
               "Intervalo",
               "Frecuencia absoluta (f_i)")
}

# =============================================================
# 2) Ojiva (frecuencia acumulada)
# =============================================================
grafica_ojiva <- function(tabla, tipo = "absoluta") {
  lim_sup <- tabla$`Lím.Sup`
  y    <- if (tipo == "absoluta") tabla$F_i else tabla$F_r
  ylab <- if (tipo == "absoluta") "Frecuencia acumulada (F_i)"
          else "Frecuencia relativa acumulada (F_r)"
  
  p <- plot_ly(
    x = lim_sup, y = y,
    type = "scatter", mode = "lines+markers",
    line   = list(color = .pal$barra, width = 2.5),
    marker = list(color = .pal$barra, size = 8,
                  line = list(color = "#1E1E1E", width = 1)),
    name = ylab,
    hovertemplate = "Límite superior: %{x:.2f}<br>%{y}<extra></extra>"
  )
  
  .layout_base(p,
               paste("Ojiva —", ylab),
               "Límite superior del intervalo",
               ylab)
}

# =============================================================
# 3) Boxplot
# =============================================================
grafica_boxplot <- function(x) {
  x <- x[!is.na(x)]
  
  p <- plot_ly(
    y = x,
    type = "box",
    name = "Distribución",
    marker = list(color = .pal$punto,
                  outliercolor = .pal$alerta,
                  line = list(outliercolor = .pal$alerta, outlierwidth = 2)),
    line = list(color = .pal$barra, width = 2),
    fillcolor = "rgba(232,106,23,0.20)",
    boxmean = TRUE,
    hovertemplate = "%{y:.2f}<extra></extra>"
  )
  
  .layout_base(p, "Boxplot", "", "Valor")
}

# =============================================================
# 4) Densidad empírica vs normal teórica
# =============================================================
grafica_densidad <- function(x, mostrar_media = TRUE, mostrar_mediana = TRUE) {
  x <- x[!is.na(x)]
  media <- mean(x)
  sd_m  <- stats::sd(x)
  
  # KDE
  d <- stats::density(x, n = 200)
  p <- plot_ly()
  p <- add_trace(
    p, type = "scatter", mode = "lines",
    x = d$x, y = d$y,
    fill = "tozeroy",
    line = list(color = .pal$barra, width = 2.5),
    fillcolor = "rgba(232,106,23,0.25)",
    name = "Densidad empírica",
    hovertemplate = "x: %{x:.2f}<br>densidad: %{y:.4f}<extra></extra>"
  )
  
  # Normal teórica
  xs <- seq(min(x), max(x), length.out = 200)
  p <- add_trace(
    p, type = "scatter", mode = "lines",
    x = xs, y = dnorm(xs, mean = media, sd = sd_m),
    line = list(color = .pal$normal, width = 2, dash = "dash"),
    name = "Normal teórica",
    hovertemplate = "x: %{x:.2f}<br>normal: %{y:.4f}<extra></extra>"
  )
  
  # Línea de la media
  if (mostrar_media) {
    p <- add_trace(
      p, type = "scatter", mode = "lines",
      x = c(media, media), y = c(0, max(d$y)),
      line = list(color = .pal$alerta, width = 2, dash = "dot"),
      name = sprintf("Media = %.2f", media),
      hoverinfo = "skip"
    )
  }
  
  # Línea de la mediana
  if (mostrar_mediana) {
    med <- stats::median(x)
    p <- add_trace(
      p, type = "scatter", mode = "lines",
      x = c(med, med), y = c(0, max(d$y)),
      line = list(color = .pal$linea, width = 2, dash = "dot"),
      name = sprintf("Mediana = %.2f", med),
      hoverinfo = "skip"
    )
  }
  
  .layout_base(p,
               "Densidad empírica vs normal teórica",
               "Valor",
               "Densidad")
}

# =============================================================
# 5) Q-Q plot (normalidad visual)
# =============================================================
grafica_qq <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  q_teor <- stats::qnorm(ppoints(n))
  q_emp  <- sort(x)
  
  fit <- stats::lm(q_emp ~ q_teor)
  r2  <- summary(fit)$r.squared
  
  p <- plot_ly()
  p <- add_trace(
    p, type = "scatter", mode = "markers",
    x = q_teor, y = q_emp,
    marker = list(color = .pal$punto, size = 8,
                  line = list(color = "#1E1E1E", width = 1)),
    name = "Cuantiles",
    hovertemplate = "Teórico: %{x:.2f}<br>Empírico: %{y:.2f}<extra></extra>"
  )
  p <- add_trace(
    p, type = "scatter", mode = "lines",
    x = range(q_teor), y = range(q_emp),
    line = list(color = .pal$barra, width = 2),
    name = sprintf("Ajuste (R² = %.3f)", r2),
    hoverinfo = "skip"
  )
  
  list(
    grafica = .layout_base(
      p,
      "Q-Q plot (normal)",
      "Cuantiles teóricos",
      "Cuantiles empíricos"
    ),
    r2 = r2
  )
}

# =============================================================
# 6) Gráfica de forma (asimetría / curtosis) vs normal
# =============================================================
grafica_forma <- function(x, forma, interp) {
  x <- x[!is.na(x)]
  media <- mean(x)
  sd_m  <- stats::sd(x)
  
  d  <- stats::density(x, n = 200)
  xs <- seq(min(x), max(x), length.out = 200)
  yn <- dnorm(xs, mean = media, sd = sd_m)
  
  # Colores según semáforo
  c_asim <- interp$asimetria$color
  c_curt <- interp$curtosis$color
  
  p <- plot_ly()
  p <- add_trace(
    p, type = "scatter", mode = "lines",
    x = d$x, y = d$y,
    fill = "tozeroy",
    line = list(color = c_asim, width = 3),
    fillcolor = paste0(c_asim, "33"),
    name = "Observada",
    hovertemplate = "x: %{x:.2f}<br>obs: %{y:.4f}<extra></extra>"
  )
  p <- add_trace(
    p, type = "scatter", mode = "lines",
    x = xs, y = yn,
    line = list(color = .pal$normal, width = 2, dash = "dash"),
    name = "Normal de referencia",
    hovertemplate = "x: %{x:.2f}<br>normal: %{y:.4f}<extra></extra>"
  )
  
  # Anotaciones con valores y semáforo
  anot <- list(
    list(
      x = 0.02, y = 0.98, xref = "paper", yref = "paper",
      text = sprintf("<b>Asimetría Fisher</b>: %.3f<br>%s",
                     forma$asimetria_fisher, interp$asimetria$texto),
      showarrow = FALSE, align = "left",
      font = list(size = 12, color = c_asim),
      bgcolor = "rgba(30,30,30,0.85)",
      bordercolor = c_asim, borderwidth = 1
    ),
    list(
      x = 0.98, y = 0.98, xref = "paper", yref = "paper",
      text = sprintf("<b>Curtosis exceso</b>: %.3f<br>%s",
                     forma$curtosis_exceso, interp$curtosis$texto),
      showarrow = FALSE, align = "right",
      font = list(size = 12, color = c_curt),
      bgcolor = "rgba(30,30,30,0.85)",
      bordercolor = c_curt, borderwidth = 1
    )
  )
  
  p <- .layout_base(
    p,
    "Forma: distribución observada vs normal de referencia",
    "Valor",
    "Densidad"
  )
  p %>% layout(annotations = anot)
}