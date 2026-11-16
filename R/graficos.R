# =============================================================================
#  Gráficos del módulo de tendencias e informe descargable
# =============================================================================

.etq_tend <- c(DESCENSO = "Descenso", ESTABLE = "Estable", AUMENTO = "Aumento", `SIN DATOS` = "Sin datos",
               DESCENSO_NS = "Descenso n.s.", DESCENSO_BREVE = "Descenso breve",
               AUMENTO_NS = "Aumento n.s.", AUMENTO_BREVE = "Aumento breve")
.breve <- function(cl) endsWith(cl, "_BREVE")

# Serie observada + tramos ajustados coloreados por tendencia.
graf_tendencia <- function(x, y, r, ytitulo = "Tasa por 1.000 nacidos vivos") {
  tr <- r$tramos
  p <- plotly::plot_ly()
  vistos <- character(0)
  for (k in seq_len(nrow(tr))) {
    l <- r$lineas[r$lineas$tramo == k, ]
    if (is.null(l) || nrow(l) == 0) next
    cl <- tr$tendencia[k]
    p <- plotly::add_trace(p, x = l$anio, y = l$ajustado, type = "scatter", mode = "lines",
                           line = c(linea(COL_TENDENCIA[[cl]], 3), if (.breve(cl)) list(dash = "dot")),
                           name = .etq_tend[[cl]], legendgroup = cl, showlegend = !(cl %in% vistos), hoverinfo = "skip")
    vistos <- c(vistos, cl)
  }
  p <- plotly::add_trace(p, x = x, y = y, type = "scatter", mode = "markers", name = "Valor observado",
                         marker = list(color = COL$tinta, size = 6, line = list(color = COL$superficie, width = 1)),
                         hovertemplate = "%{y:.2f}<extra>Observado</extra>")
  formas <- if (length(r$quiebres) > 10) list() else
    lapply(r$quiebres, function(q) list(type = "line", x0 = q, x1 = q, yref = "paper", y0 = 0, y1 = 1,
                                        line = list(color = COL$eje, width = 1)))
  notas <- list()
  if (nrow(tr) <= 6) {
    notas <- lapply(seq_len(nrow(tr)), function(k) list(
      x = (tr$desde[k] + tr$hasta[k]) / 2, y = 1.0, yref = "paper", yanchor = "bottom", showarrow = FALSE,
      text = if (is.na(tr$VAP[k])) "" else paste0(fsig(tr$VAP[k]), " %", if (!is.na(tr$p[k]) && tr$p[k] < 0.05) "*" else ""),
      font = list(size = 12, color = COL$tinta2)))
  }
  p <- estilo(p, ytitulo = ytitulo, margen = list(l = 48, r = 16, t = 30, b = 36))
  ejex <- list()
  q <- r$quiebres
  if (length(q) > 0 && length(q) <= 4) {
    tv <- sort(unique(c(min(x), q, max(x))))
    if (all(diff(tv) >= 3)) ejex <- list(tickmode = "array", tickvals = tv)
  }
  plotly::layout(p, shapes = formas, annotations = notas, xaxis = ejex,
                 legend = list(orientation = "h", x = 0, y = -0.14))
}

# Línea de tiempo: una fila por método, un segmento por tramo.
graf_comparacion <- function(lista) {
  nombres <- vapply(lista, function(r) r$metodo, "")
  p <- plotly::plot_ly()
  vistos <- character(0)
  for (i in seq_along(lista)) {
    tr <- lista[[i]]$tramos
    for (k in seq_len(nrow(tr))) {
      cl <- tr$tendencia[k]
      txt <- sprintf("<b>%s</b><br>%d–%d: %s<br>VAP %s", nombres[i], tr$desde[k], tr$hasta[k],
                     tolower(tr$etiqueta[k]), fvap(tr$VAP[k], tr$LI[k], tr$LS[k]))
      p <- plotly::add_trace(p, x = c(tr$desde[k] + 0.12, tr$hasta[k] - 0.12), y = rep(nombres[i], 2),
                             type = "scatter", mode = "lines",
                             line = list(color = COL_TENDENCIA[[cl]], width = if (.breve(cl)) 6 else 14),
                             name = .etq_tend[[cl]], legendgroup = cl, showlegend = !(cl %in% vistos),
                             text = txt, hovertemplate = "%{text}<extra></extra>")
      vistos <- c(vistos, cl)
    }
  }
  p <- estilo(p, hover = "closest", y0 = FALSE, margen = list(l = 8, r = 16, t = 8, b = 36))
  plotly::layout(p, yaxis = list(categoryorder = "array", categoryarray = rev(nombres), showgrid = FALSE,
                                 tickfont = list(color = COL$tinta2, size = 12)),
                 xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, dtick = 5),
                 legend = list(orientation = "h", x = 0, y = -0.12))
}

# Gráfico SVG estático para el informe descargable (sin dependencias).
svg_tendencia <- function(x, y, r, ancho = 760, alto = 360) {
  ml <- 46; mr <- 14; mt <- 28; mb <- 34
  ymax <- max(y, na.rm = TRUE) * 1.08
  sx <- function(v) ml + (v - min(x)) / (max(x) - min(x)) * (ancho - ml - mr)
  sy <- function(v) alto - mb - v / ymax * (alto - mt - mb)
  tk <- pretty(c(0, ymax), 5); tk <- tk[tk <= ymax]
  s <- sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="100%%" style="max-width:%dpx;font-family:system-ui,Segoe UI,Arial,sans-serif">', ancho, alto, ancho)
  for (t in tk) s <- c(s, sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#e1e0d9"/><text x="%d" y="%.1f" font-size="11" fill="#898781" text-anchor="end">%s</text>',
                                  ml, ancho - mr, sy(t), sy(t), ml - 6, sy(t) + 4, format(t, decimal.mark = ",")))
  ax <- pretty(x, 8); ax <- ax[ax >= min(x) & ax <= max(x)]
  for (a in ax) s <- c(s, sprintf('<text x="%.1f" y="%d" font-size="11" fill="#898781" text-anchor="middle">%d</text>', sx(a), alto - 12, a))
  if (length(r$quiebres) <= 10) for (q in r$quiebres) s <- c(s, sprintf('<line x1="%.1f" x2="%.1f" y1="%d" y2="%d" stroke="#c3c2b7"/>', sx(q), sx(q), mt, alto - mb))
  tr <- r$tramos
  for (k in seq_len(nrow(tr))) {
    l <- r$lineas[r$lineas$tramo == k, ]
    if (is.null(l) || nrow(l) == 0) next
    s <- c(s, sprintf('<polyline fill="none" stroke="%s" stroke-width="3" stroke-linecap="round"%s points="%s"/>',
                      COL_TENDENCIA[[tr$tendencia[k]]], if (.breve(tr$tendencia[k])) ' stroke-dasharray="1 6"' else "",
                      paste(sprintf("%.1f,%.1f", sx(l$anio), sy(l$ajustado)), collapse = " ")))
    if (nrow(tr) <= 6 && !is.na(tr$VAP[k]))
      s <- c(s, sprintf('<text x="%.1f" y="%d" font-size="11" fill="#52514e" text-anchor="middle">%s %%%s</text>',
                        sx((tr$desde[k] + tr$hasta[k]) / 2), mt - 10, fsig(tr$VAP[k]), if (!is.na(tr$p[k]) && tr$p[k] < 0.05) "*" else ""))
  }
  s <- c(s, sprintf('<circle cx="%.1f" cy="%.1f" r="3.5" fill="#0b0b0b" stroke="#fff" stroke-width="1.5"/>', sx(x), sy(y)))
  paste(c(s, "</svg>"), collapse = "\n")
}

.tabla_html <- function(d, encabezados) {
  filas <- apply(d, 1, function(f) paste0("<tr>", paste0("<td>", f, "</td>", collapse = ""), "</tr>"))
  paste0("<table><thead><tr>", paste0("<th>", encabezados, "</th>", collapse = ""), "</tr></thead><tbody>",
         paste(filas, collapse = ""), "</tbody></table>")
}

tabla_tramos_html <- function(tr, chips = TRUE) {
  d <- data.frame(
    periodo = sprintf("%d–%d", tr$desde, tr$hasta), anios = tr$n,
    vap = fvap(tr$VAP, tr$LI, tr$LS), p = fp(tr$p),
    tend = if (chips) vapply(tr$etiqueta, chip_tendencia, "") else tolower(tr$etiqueta),
    stringsAsFactors = FALSE)
  .tabla_html(d, c("Período", "Años", "VAP anual (IC 95 %)", "p", "Tendencia"))
}

# Informe HTML autocontenido con el resultado, la explicación del método y la comparación.
informe_html <- function(archivo, titulo, subtitulo, x, y, r, id_metodo, comparacion = NULL) {
  m <- METODOS[[id_metodo]]
  comp <- ""
  if (!is.null(comparacion)) {
    cd <- do.call(rbind, lapply(comparacion, resumen_metodo))
    comp <- paste0("<h2>Comparación entre métodos</h2>", .tabla_html(data.frame(
      cd$metodo, cd$quiebres, sprintf("%d–%d", cd$ultimo_desde, cd$ultimo_hasta),
      fvap(cd$VAP, cd$LI, cd$LS), tolower(cd$tendencia)),
      c("Método", "Años de quiebre", "Último tramo", "VAP anual (IC 95 %)", "Tendencia")),
      "<p class='nota'>Los métodos responden preguntas distintas y usan criterios distintos para aceptar un quiebre; por eso no siempre coinciden. Ver la descripción de cada uno en la sección Metodología del observatorio.</p>")
  }
  desc <- paste0(vapply(names(METODOS), function(k) sprintf(
    "<h3>%s <span class='estado'>%s</span></h3><p>%s</p><p><b>Cómo elige los quiebres.</b> %s</p><p><b>Fortalezas.</b> %s</p><p><b>Limitaciones.</b> %s</p><p class='nota'>%s</p>",
    METODOS[[k]]$nombre, METODOS[[k]]$estado, METODOS[[k]]$que, METODOS[[k]]$elige,
    METODOS[[k]]$fortalezas, METODOS[[k]]$limites, METODOS[[k]]$ref), ""), collapse = "")
  html <- c(
    "<!doctype html><html lang='es'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>",
    sprintf("<title>%s</title>", titulo),
    "<style>body{font-family:system-ui,-apple-system,'Segoe UI',Arial,sans-serif;color:#0b0b0b;max-width:820px;margin:32px auto;padding:0 16px;line-height:1.5}",
    "h1{font-size:24px;margin-bottom:4px;color:#333C4E}h2{font-size:18px;margin-top:32px;border-top:3px solid #009F2F;padding-top:16px;color:#333C4E}h3{font-size:15px;margin-top:22px}",
    ".sub{color:#52514e;margin-top:0}table{border-collapse:collapse;width:100%;font-size:14px;margin:12px 0}th{text-align:left;color:#52514e;font-weight:600;border-bottom:1px solid #c3c2b7;padding:6px 8px}",
    "td{border-bottom:1px solid #e1e0d9;padding:6px 8px;font-variant-numeric:tabular-nums}.nota{color:#52514e;font-size:13px}",
    ".estado{font-size:11px;font-weight:600;color:#52514e;border:1px solid #c3c2b7;border-radius:10px;padding:1px 8px;margin-left:6px;vertical-align:middle}",
    ".chip{font-size:12px}</style></head><body>",
    sprintf("<h1>%s</h1><p class='sub'>%s</p>", titulo, subtitulo),
    sprintf("<h2>Resultado: %s</h2>", r$metodo),
    svg_tendencia(x, y, r),
    sprintf("<p class='nota'>Puntos: valores observados. Líneas: tendencia ajustada de cada tramo (azul, descenso; gris, estable; rojo, aumento). %s</p>",
            if (id_metodo == "rachas") "El tono claro indica tramos sin significación estadística (n.s.) o breves; la línea punteada, tramos breves de 2 años."
            else "El asterisco indica p &lt; 0,05."),
    tabla_tramos_html(r$tramos, chips = FALSE),
    if (length(r$notas)) paste0("<ul class='nota'>", paste0("<li>", r$notas, "</li>", collapse = ""), "</ul>") else "",
    sprintf("<h3>Sobre este método</h3><p>%s</p><p><b>Cómo elige los quiebres.</b> %s</p><p><b>Limitaciones.</b> %s</p>", m$que, m$elige, m$limites),
    comp,
    "<h2>Los métodos disponibles y sus diferencias</h2>", desc,
    sprintf("<p class='nota'>Generado el %s por el Observatorio de Mortalidad Infantil. Fuente de los datos: DEIS, Ministerio de Salud de la Nación. VAP: variación anual porcentual.</p>",
            format(Sys.Date(), "%d/%m/%Y")),
    "</body></html>")
  con <- file(archivo, open = "wb"); on.exit(close(con))
  writeBin(charToRaw(enc2utf8(paste(html, collapse = "\n"))), con)
}

# Minigráfico (chispa) de una serie, con un punto en el año elegido. SVG sin dependencias.
chispa <- function(x, y, anio = NULL, color = "#009F2F", ancho = 240, alto = 52) {
  ok <- !is.na(y); x <- x[ok]; y <- y[ok]
  if (length(y) < 2) return("")
  tope <- max(y, 1e-9) * 1.1
  sx <- function(v) 4 + (v - min(x)) / (max(x) - min(x)) * (ancho - 8)
  sy <- function(v) alto - 6 - v / tope * (alto - 12)
  pts <- paste(sprintf("%.1f,%.1f", sx(x), sy(y)), collapse = " ")
  area <- paste0(sprintf("%.1f,%.1f ", sx(min(x)), sy(0)), pts, sprintf(" %.1f,%.1f", sx(max(x)), sy(0)))
  marca <- ""
  if (!is.null(anio) && anio %in% x) {
    i <- which(x == anio)
    marca <- sprintf('<circle cx="%.1f" cy="%.1f" r="4" fill="%s" stroke="#fff" stroke-width="2"/>', sx(x[i]), sy(y[i]), color)
  }
  sprintf(paste0('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="100%%" height="%d" preserveAspectRatio="none" role="img" aria-label="Evolución %d a %d">',
                 '<line x1="4" x2="%d" y1="%.1f" y2="%.1f" stroke="#c8ccd2" stroke-width="1"/>',
                 '<polygon points="%s" fill="%s" fill-opacity="0.10"/>',
                 '<polyline points="%s" fill="none" stroke="%s" stroke-width="2" stroke-linejoin="round" stroke-linecap="round" vector-effect="non-scaling-stroke"/>%s</svg>'),
          ancho, alto, alto, min(x), max(x), ancho - 4, sy(0), sy(0), area, color, pts, color, marca)
}
