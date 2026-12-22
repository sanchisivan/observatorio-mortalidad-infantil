# =============================================================================
#  Utilidades: formato de números, paleta y estilo común de los gráficos
#  Interfaz: verde, gris pizarra, azul petróleo y lima; tipografía Lato.
# =============================================================================

# ---- paleta -------------------------------------------------------------------
COL <- list(
  verde = "#009F2F", pizarra = "#333C4E", petroleo = "#0E4D64", lima = "#B5C800",
  tinta = "#2b3140", tinta2 = "#555b66", tenue = "#8a8f98",
  grilla = "#edf0f3", eje = "#c8ccd2", superficie = "#ffffff",
  azul = "#2a78d6", naranja = "#eb6834", aqua = "#1baf7a", amarillo = "#eda100",
  magenta = "#e87ba4", verde_serie = "#008300", violeta = "#6250d6", rojo = "#e34948", gris = "#8a8f98"
)
# Colores de los gráficos (independientes de los colores de la interfaz).
# Orden categórico verificado para daltonismo.
COL_INDICADOR <- c(TMI = COL$azul, TMN = COL$naranja, TMPN = COL$aqua)
COL_CATEG <- c(COL$azul, COL$naranja, COL$aqua, COL$amarillo, COL$magenta, COL$verde_serie, COL$violeta, COL$rojo)
COL_CAUSA <- c(P = COL$azul, Q = COL$naranja, J = COL$aqua, AB = COL$amarillo, VY = COL$magenta,
               R = COL$verde_serie, OT = COL$violeta)
COL_TENDENCIA <- c(DESCENSO = "#58ad84", ESTABLE = "#a9afb8", DETENIDO = "#e2b54a", AUMENTO = "#df8577", `SIN DATOS` = COL$eje)
COL_SITUACION <- c(DESCENSO = "#a3d9bb", ESTABLE = "#dfe2e7", DETENIDO = "#f9dd8f", AUMENTO = "#eea397", `SIN DATOS` = "#eef0f2")

# Meseta final: tramos finales sin cambio significativo. Si un tramo estable queda más de 5 % por
# debajo del estable anterior, entre los dos hubo una baja y la meseta empieza en el segundo.
.baja_entre_mesetas <- function(tr, k) {
  k > 1 && !is.null(tr$nivel) && tr$tendencia[k - 1] %in% "ESTABLE" && isTRUE(tr$nivel[k] < 0.95 * tr$nivel[k - 1])
}

.inicio_meseta <- function(tr) {
  k <- nrow(tr)
  while (k > 1 && tr$tendencia[k - 1] %in% "ESTABLE" && !.baja_entre_mesetas(tr, k)) k <- k - 1
  k
}

# Clase con la que se muestra cada tramo. Un tramo sin cambio significativo que viene después de un
# descenso se muestra aparte (DETENIDO: «dejó de bajar»), y también las mesetas que lo siguen. Una
# meseta más de 5 % por debajo de la anterior cuenta igual: entre las dos hubo una baja.
# La clasificación estadística de los tramos no cambia.
.clase_vista <- function(tr) {
  clase <- tr$tendencia
  for (k in seq_along(clase)[-1]) {
    if (!identical(unname(tr$tendencia[k]), "ESTABLE")) next
    if (clase[k - 1] %in% c("DESCENSO", "DETENIDO") || .baja_entre_mesetas(tr, k)) clase[k] <- "DETENIDO"
  }
  clase
}
ESCALA_MAPA <- list(c(0, "#cde2fb"), c(0.25, "#86b6ef"), c(0.5, "#3987e5"), c(0.75, "#1c5cab"), c(1, "#0d366b"))
RAMPA_ORDINAL <- c(Q1 = "#86b6ef", Q2 = "#3987e5", Q3 = "#1c5cab", Q4 = "#0d366b")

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
fvap <- function(v, li, ls) ifelse(is.na(v), "–", ifelse(is.na(li), sprintf("%s %%", fsig(v)),
                                                        sprintf("%s %% (%s a %s)", fsig(v), fsig(li), fsig(ls))))

# ---- estilo común de plotly ----------------------------------------------------
FUENTE <- "Lato, system-ui, -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif"

estilo <- function(p, ytitulo = NULL, xtitulo = NULL, leyenda = TRUE, hover = "x unified",
                   y0 = TRUE, margen = list(l = 48, r = 16, t = 8, b = 36)) {
  p <- plotly::layout(
    p,
    font = list(family = FUENTE, size = 13, color = COL$tinta2),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    separators = ",.", hovermode = hover, margin = margen, showlegend = leyenda,
    hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#8aa6ae", align = "left",
                      font = list(family = FUENTE, size = 13, color = "#203b47")),
    legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", bgcolor = "rgba(0,0,0,0)",
                  font = list(size = 12, color = COL$tinta2)),
    xaxis = list(title = list(text = xtitulo, font = list(size = 12, color = COL$tinta2)),
                 showgrid = FALSE, zeroline = FALSE, linecolor = COL$eje, tickcolor = COL$eje,
                 ticks = "outside", ticklen = 3, tickfont = list(size = 12, color = COL$tinta2),
                 fixedrange = TRUE, automargin = TRUE),
    yaxis = list(title = list(text = ytitulo, font = list(size = 12, color = COL$tinta2)),
                 gridcolor = COL$grilla, zeroline = FALSE, showline = FALSE,
                 rangemode = if (y0) "tozero" else "normal",
                 tickfont = list(size = 12, color = COL$tinta2), fixedrange = TRUE, automargin = TRUE)
  )
  plotly::config(p, locale = "es", displaylogo = FALSE, displayModeBar = "hover",
                 modeBarButtons = list(list("toImage")),
                 toImageButtonOptions = list(format = "png", scale = 2, filename = "observatorio_tmi"))
}

linea <- function(color, ancho = 2) list(color = color, width = ancho, shape = "linear")
punto <- function(color, tam = 7) list(color = color, size = tam, line = list(color = COL$superficie, width = 1.5))

# ---- piezas de interfaz --------------------------------------------------------
cifra <- function(valor, etiqueta, detalle = NULL, clase = "", cambio = NULL) {
  htmltools::div(class = paste("cifra", clase),
    htmltools::div(class = "cifra-etiqueta", etiqueta),
    htmltools::div(class = "cifra-valor", valor),
    if (!is.null(detalle)) htmltools::div(class = "cifra-detalle", detalle),
    cambio)
}

# Cambio respecto del año anterior. La diferencia se calcula con los valores tal como
# se muestran (redondeados) y el porcentaje, con los valores exactos.
cambio_anual <- function(actual, anterior, anio_anterior, decimales = 1) {
  if (!length(anterior) || is.na(anterior) || anterior == 0) return(NULL)
  dif <- round(actual, decimales) - round(anterior, decimales)
  pct <- (actual / anterior - 1) * 100
  previo <- fnum(anterior, decimales)
  porcentaje <- sprintf("%s %%", fsig(pct, 1))
  if (abs(dif) >= 10^-(decimales + 1)) {
    clase <- if (dif > 0) "sube" else "baja"
    flecha <- if (dif > 0) "↑" else "↓"
    texto <- sprintf("%s %s que en %d (%s),", fnum(abs(dif), decimales),
                     if (dif > 0) "más" else "menos", anio_anterior, previo)
  } else if (round(pct, 1) != 0) {
    clase <- "igual"; flecha <- "≈"
    texto <- sprintf("Casi igual que en %d (%s),", anio_anterior, previo)
  } else {
    clase <- "igual"; flecha <- "="
    texto <- sprintf("Igual que en %d (%s)", anio_anterior, previo)
    porcentaje <- NULL
  }
  htmltools::div(class = paste("cifra-cambio", clase),
    htmltools::span(class = "cifra-cambio-flecha", `aria-hidden` = "true", flecha), " ", texto,
    if (!is.null(porcentaje)) htmltools::tagList(" ", htmltools::span(class = "cifra-cambio-pct", porcentaje)))
}

chip_tendencia <- function(t) {
  if (is.na(t)) t <- "Sin datos"
  if (identical(t, "ESTABLE")) t <- "Sin cambio significativo"
  if (identical(t, "DETENIDO")) t <- "Dejó de bajar"
  e <- tolower(t)
  cl <- if (startsWith(e, "descenso")) "chip-desc" else if (startsWith(e, "aumento")) "chip-aum" else
    if (startsWith(e, "dejó de bajar")) "chip-det" else "chip-est"
  ic <- c(`chip-desc` = "↓", `chip-det` = "→", `chip-est` = "→", `chip-aum` = "↑")[[cl]]
  sprintf('<span class="chip %s">%s %s</span>', cl, ic, e)
}

# Texto corto en el botón; la descripción completa va como título (se ve al pasar el mouse y la leen los lectores de pantalla)
boton_descarga <- function(id, texto = "Datos (CSV)", titulo = NULL) {
  if (is.null(titulo)) titulo <- if (identical(texto, "Datos (CSV)")) "Descargar los datos del gráfico (CSV)" else texto
  shiny::downloadButton(id, texto, class = "btn-sm btn-outline-secondary btn-descarga", title = titulo)
}

# Un solo año: lista desplegable (del más reciente al más antiguo).
sel_anio <- function(id, etiqueta, desde, hasta, elegido = hasta) {
  shiny::selectInput(id, etiqueta, choices = hasta:desde, selected = elegido, selectize = FALSE, width = "120px")
}

# Un período: deslizador de dos puntas, para recortar desde el inicio y desde el final.
# Selector de escala para los gráficos de evolución.
sel_escala <- function(id) {
  shiny::radioButtons(id, "Escala", c("Normal" = "lineal", "Logarítmica" = "log"), inline = TRUE)
}

# Eje vertical logarítmico (escala semilogarítmica: el eje de los años no cambia).
# Las marcas se eligen por década (1-2-5, 1-2-3-5-7 o más finas) según el rango de los datos.
escala_y <- function(p, escala) {
  if (!identical(escala, "log")) return(p)
  trazas <- plotly::plotly_build(p)$x$data
  v <- unlist(lapply(trazas, function(t) if (is.numeric(t$y)) t$y), use.names = FALSE)
  v <- v[is.finite(v) & v > 0]
  if (!length(v)) return(p)
  lim <- c(min(v) / 1.12, max(v) * 1.12)
  marcas <- NULL
  for (op in list(list(c(1, 2, 5), 4), list(c(1, 2, 3, 5, 7), 4), list(c(1, 1.5, 2, 3, 4, 5, 6, 7, 8), 3))) {
    m <- sort(unique(as.vector(outer(op[[1]], 10^(-3:7)))))
    m <- m[m >= lim[1] & m <= lim[2]]
    if (length(m) >= op[[2]]) { marcas <- m; break }
  }
  if (is.null(marcas)) {
    marcas <- pretty(lim, 4)
    marcas <- marcas[marcas >= lim[1] & marcas <= lim[2]]
  }
  textos <- vapply(marcas, function(m) fnum(m, if (m == round(m)) 0 else if (m * 10 == round(m * 10)) 1 else 2), "")
  plotly::layout(p, yaxis = list(type = "log", autorange = FALSE, range = log10(lim),
                                 tickmode = "array", tickvals = marcas, ticktext = textos))
}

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

# Cuartiles de NBI: las 24 jurisdicciones ordenadas por el porcentaje de población con NBI del censo elegido,
# seis por cuartil (Q1 = menor NBI), y sus tasas anuales agrupadas. La clasificación queda fija para toda la serie.
cuartiles_nbi <- function(tmi, nbi, nombres, censo, desde = 2005) {
  n <- merge(nbi[nbi$anio == as.integer(censo), c("cod", "pct_poblacion_nbi")], nombres, by = "cod")
  n <- n[order(n$pct_poblacion_nbi), ]
  prov <- data.frame(prov = n$cod, provincia = n$provincia, cuartil = paste0("Q", ceiling(seq_len(nrow(n)) * 4 / nrow(n))),
                     pnbi = n$pct_poblacion_nbi, stringsAsFactors = FALSE)
  x <- merge(tmi[tmi$cod != "00" & tmi$anio >= desde, ], prov[, c("prov", "cuartil")], by.x = "cod", by.y = "prov")
  s <- stats::aggregate(cbind(nv = nacidos_vivos, def = def_infantiles, neo = def_neonatales, posneo = def_posneonatales) ~ anio + cuartil,
                        data = x, FUN = sum)
  s$TMI <- 1000 * s$def / s$nv; s$TMN <- 1000 * s$neo / s$nv; s$TMPN <- 1000 * s$posneo / s$nv
  list(prov = prov, serie = s[order(s$anio, s$cuartil), ])
}
