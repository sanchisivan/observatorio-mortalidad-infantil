# =============================================================================
#  Utilidades: formato de números, paleta y estilo común de los gráficos
#  Estética tomada del sitio de la FBCB-UNL: verde institucional, gris pizarra,
#  azul petróleo y lima; tipografía Lato.
# =============================================================================

# ---- paleta -------------------------------------------------------------------
COL <- list(
  verde = "#009F2F", pizarra = "#333C4E", petroleo = "#0E4D64", lima = "#B5C800",
  tinta = "#2b3140", tinta2 = "#555b66", tenue = "#8a8f98",
  grilla = "#e6e8eb", eje = "#c8ccd2", superficie = "#ffffff",
  azul = "#1f6fd0", naranja = "#eb6834", violeta = "#6250d6", amarillo = "#eda100",
  magenta = "#d55181", gris = "#8a8f98"
)
# Colores de series: conjuntos verificados para daltonismo (ver README).
COL_INDICADOR <- c(TMI = COL$verde, TMN = COL$azul, TMPN = COL$magenta)
COL_CATEG <- c(COL$verde, COL$azul, COL$naranja, COL$violeta, COL$amarillo, COL$magenta)
COL_CAUSA <- c(P = COL$verde, Q = COL$azul, J = COL$naranja, AB = COL$violeta, VY = COL$amarillo,
               R = COL$magenta, OT = COL$gris)
COL_TENDENCIA <- c(DESCENSO = COL$verde, ESTABLE = COL$tenue, AUMENTO = COL$magenta, `SIN DATOS` = COL$eje)
ESCALA_MAPA <- list(c(0, "#dcf1e1"), c(0.25, "#9fd9b0"), c(0.5, "#4dbb6c"), c(0.75, "#078f33"), c(1, "#004e18"))
RAMPA_ORDINAL <- c(Q1 = "#62bd7d", Q2 = "#2ea150", Q3 = "#067d2a", Q4 = "#004e18")

NOMBRE_INDICADOR <- c(TMI = "Mortalidad infantil", TMN = "Mortalidad neonatal", TMPN = "Mortalidad posneonatal")
DESC_INDICADOR <- c(TMI = "menores de 1 año", TMN = "0 a 27 días de vida", TMPN = "28 días a 11 meses")

rgba <- function(hex, alfa) {
  v <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%s)", v[1], v[2], v[3], format(alfa))
}

# ---- formato ------------------------------------------------------------------
fnum <- function(x, d = 1) {
  ifelse(is.na(x), "–", formatC(round(x, d), format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}
fent <- function(x) fnum(x, 0)
fsig <- function(x, d = 1) ifelse(is.na(x), "–", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), fnum(abs(x), d)))
fp <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "<0,001", formatC(p, format = "f", digits = 3, decimal.mark = ",")))
fvap <- function(v, li, ls) ifelse(is.na(v), "–", sprintf("%s %% (%s a %s)", fsig(v), fsig(li), fsig(ls)))

# ---- estilo común de plotly ----------------------------------------------------
FUENTE <- "Lato, system-ui, -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif"

estilo <- function(p, ytitulo = NULL, xtitulo = NULL, leyenda = TRUE, hover = "x unified",
                   y0 = TRUE, margen = list(l = 48, r = 16, t = 8, b = 36)) {
  p <- plotly::layout(
    p,
    font = list(family = FUENTE, size = 13, color = COL$tinta2),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    separators = ",.", hovermode = hover, margin = margen, showlegend = leyenda,
    hoverlabel = list(bgcolor = "#ffffff", bordercolor = COL$grilla,
                      font = list(family = FUENTE, size = 13, color = COL$tinta)),
    legend = list(orientation = "h", x = 0, y = 1.12, bgcolor = "rgba(0,0,0,0)",
                  font = list(color = COL$tinta2)),
    xaxis = list(title = list(text = xtitulo, font = list(size = 12, color = COL$tenue)),
                 showgrid = FALSE, zeroline = FALSE, linecolor = COL$eje, tickcolor = COL$eje,
                 ticks = "outside", ticklen = 4, tickfont = list(color = COL$tenue),
                 fixedrange = TRUE, automargin = TRUE),
    yaxis = list(title = list(text = ytitulo, font = list(size = 12, color = COL$tenue)),
                 gridcolor = COL$grilla, zeroline = FALSE, showline = FALSE,
                 rangemode = if (y0) "tozero" else "normal",
                 tickfont = list(color = COL$tenue), fixedrange = TRUE, automargin = TRUE)
  )
  plotly::config(p, locale = "es", displaylogo = FALSE, displayModeBar = "hover",
                 modeBarButtons = list(list("toImage")),
                 toImageButtonOptions = list(format = "png", scale = 2, filename = "observatorio_tmi"))
}

linea <- function(color, ancho = 2) list(color = color, width = ancho, shape = "linear")
punto <- function(color, tam = 7) list(color = color, size = tam, line = list(color = COL$superficie, width = 1.5))

# ---- piezas de interfaz --------------------------------------------------------
cifra <- function(valor, etiqueta, detalle = NULL, clase = "") {
  htmltools::div(class = paste("cifra", clase),
    htmltools::div(class = "cifra-etiqueta", etiqueta),
    htmltools::div(class = "cifra-valor", valor),
    if (!is.null(detalle)) htmltools::div(class = "cifra-detalle", detalle))
}

chip_tendencia <- function(t) {
  cl <- c(DESCENSO = "chip-desc", bajando = "chip-desc", ESTABLE = "chip-est", estable = "chip-est",
          AUMENTO = "chip-aum", subiendo = "chip-aum")[[t]]
  ic <- c(DESCENSO = "↓", bajando = "↓", ESTABLE = "→", estable = "→", AUMENTO = "↑", subiendo = "↑")[[t]]
  sprintf('<span class="chip %s">%s %s</span>', cl, ic, tolower(t))
}

boton_descarga <- function(id, texto = "Descargar datos (CSV)") {
  shiny::downloadButton(id, texto, class = "btn-sm btn-outline-secondary btn-descarga")
}

# Un solo año: lista desplegable (del más reciente al más antiguo).
sel_anio <- function(id, etiqueta, desde, hasta, elegido = hasta) {
  shiny::selectInput(id, etiqueta, choices = hasta:desde, selected = elegido, selectize = FALSE, width = "120px")
}

# Un período: deslizador de dos puntas, para recortar desde el inicio y desde el final.
deslizador <- function(id, desde, hasta, etiqueta = "Período", ancho = "300px") {
  shiny::sliderInput(id, etiqueta, min = desde, max = hasta, value = c(desde, hasta), sep = "", step = 1,
                     ticks = FALSE, width = ancho)
}

recortar <- function(d, periodo, col = "anio") d[d[[col]] >= periodo[1] & d[[col]] <= periodo[2], ]

escribir_csv <- function(d, archivo) {
  # separador ; y coma decimal, con marca BOM: abre bien en Excel con configuración regional argentina
  txt <- utils::capture.output(utils::write.table(d, sep = ";", dec = ",", row.names = FALSE, na = "", qmethod = "double"))
  con <- file(archivo, open = "wb"); on.exit(close(con))
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(enc2utf8(paste0(paste(txt, collapse = "\r\n"), "\r\n"))), con)
}
