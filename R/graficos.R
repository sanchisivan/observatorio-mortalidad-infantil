# =============================================================================
#  Gráficos del módulo de tendencias e informe descargable
# =============================================================================

.etq_tend <- c(DESCENSO = "Descenso", ESTABLE = "Sin cambio significativo", DETENIDO = "Dejó de bajar", AUMENTO = "Aumento",
               `SIN DATOS` = "Sin datos")

.etiqueta_tramo <- function(e) ifelse(e %in% c("ESTABLE", "DETENIDO"), .etq_tend[e], e)

.color_tramo <- function(cl) {
  ifelse(cl == "ESTABLE", "#8b929c", ifelse(cl == "DETENIDO", "#d0a23a", unname(COL_TENDENCIA[cl])))
}

# Fondo de cada tramo según su tendencia: azul si baja, amarillo si dejó de bajar, gris en los
# otros casos sin cambio significativo y rojo si sube. Tonos elegidos para que se distingan también con daltonismo.
FONDO_TENDENCIA <- c(DESCENSO = "#e8f1fb", ESTABLE = "#f2f3f4", DETENIDO = "#fdf3d2", AUMENTO = "#fce8e4", `SIN DATOS` = "#f7f8f9")
.fondo_tramo <- function(cl) unname(FONDO_TENDENCIA[cl])
COLOR_LINEA_OBSERVADA <- "#a9b3be"

# Fin de cada tramo en los gráficos: llega hasta el comienzo del tramo siguiente,
# donde se dibuja la línea del quiebre, para que no queden años sin color.
.fin_tramos <- function(tr) {
  fin <- tr$hasta
  k <- seq_len(max(nrow(tr) - 1, 0))
  fin[k] <- pmax(tr$hasta[k], tr$desde[k + 1])
  fin
}

.limites_bandas <- function(r) {
  tr <- r$tramos
  if (isTRUE(r$ajuste_por_tramo))
    return(data.frame(desde = tr$desde - 0.5, hasta = tr$hasta + 0.5))
  data.frame(desde = tr$desde, hasta = .fin_tramos(tr))
}

# La unión gráfica comparte un punto a mitad de año sin modificar los ajustes anuales.
.lineas_tendencia <- function(r) {
  l <- r$lineas
  if (!isTRUE(r$ajuste_por_tramo) || !NROW(l)) return(l)
  j <- which(diff(l$tramo) == 1L & diff(l$anio) == 1)
  mitad <- data.frame(tramo = l$tramo[j], anio = l$anio[j] + 0.5,
                      ajustado = (l$ajustado[j] + l$ajustado[j + 1L]) / 2)
  l <- rbind(l, mitad, transform(mitad, tramo = tramo + 1L))
  l[order(l$tramo, l$anio), ]
}

.tooltip_bandas <- function(p, bandas) {
  htmlwidgets::onRender(p, 'function(el, x, bandas) {
    if (el.quitarTooltipTramos) el.quitarTooltipTramos();
    if (!bandas || !bandas.length) return;

    const tooltip = document.createElement("div");
    tooltip.className = "tooltip-fondo-tendencia";
    tooltip.hidden = true;
    el.appendChild(tooltip);

    let frame;
    function ocultar() {
      cancelAnimationFrame(frame);
      tooltip.hidden = true;
    }
    function mover(event) {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(function() {
        const layout = el._fullLayout;
        if (!layout || el.querySelector(".hoverlayer .hovertext")) {
          tooltip.hidden = true;
          return;
        }
        const rect = el.getBoundingClientRect();
        const xAxis = layout.xaxis;
        const yAxis = layout.yaxis;
        const x = event.clientX - rect.left;
        const y = event.clientY - rect.top;
        const px = x - xAxis._offset;
        const py = y - yAxis._offset;
        if (px < 0 || px > xAxis._length || py < 0 || py > yAxis._length) {
          tooltip.hidden = true;
          return;
        }
        const anio = xAxis.p2d(px);
        const banda = bandas.find(function(b) { return anio >= b.desde && anio < b.hasta; });
        if (!banda) {
          tooltip.hidden = true;
          return;
        }
        tooltip.textContent = banda.texto;
        tooltip.hidden = false;
        tooltip.style.left = Math.max(0, Math.min(x + 12, rect.width - tooltip.offsetWidth - 4)) + "px";
        const top = y + 12 + tooltip.offsetHeight <= rect.height ? y + 12 : y - 12 - tooltip.offsetHeight;
        tooltip.style.top = Math.max(0, top) + "px";
      });
    }
    el.addEventListener("pointermove", mover);
    el.addEventListener("pointerleave", ocultar);
    el.quitarTooltipTramos = function() {
      ocultar();
      el.removeEventListener("pointermove", mover);
      el.removeEventListener("pointerleave", ocultar);
      tooltip.remove();
    };
  }', data = bandas)
}

# Serie observada + tramos ajustados coloreados por tendencia.
graf_tendencia <- function(x, y, r, ytitulo = "Tasa por 1.000 nacidos vivos", sombreado = "tendencia") {
  tr <- r$tramos
  clase <- .clase_vista(tr)
  p <- plotly::plot_ly()
  vistos <- character(0)
  etiqueta_ajuste <- if (isTRUE(r$ajuste_por_tramo)) "Ajuste del tramo" else "Ajuste"
  lineas <- .lineas_tendencia(r)
  for (k in seq_len(nrow(tr))) {
    l <- lineas[lineas$tramo == k, ]
    if (is.null(l) || nrow(l) == 0) next
    cl <- clase[k]
    etiqueta <- .etq_tend[[cl]]
    plantilla <- sprintf("%%{x} · %%{y:.2f}<extra>%s %d–%d · %s</extra>",
                         etiqueta_ajuste, tr$desde[k], tr$hasta[k], etiqueta)
    p <- plotly::add_trace(p, x = l$anio, y = l$ajustado, type = "scatter", mode = "lines",
                           line = linea(.color_tramo(cl), 3),
                           name = etiqueta, legendgroup = cl, showlegend = !(cl %in% vistos),
                           hovertemplate = ifelse(l$anio %% 1 == 0, plantilla, "Límite de los ajustes<extra></extra>"))
    vistos <- c(vistos, cl)
  }
  if (!is.null(r$suavizada)) {
    p <- plotly::add_trace(p, x = r$suavizada$anio, y = r$suavizada$tasa_suavizada,
                           type = "scatter", mode = "lines", name = "Suavizado de la serie completa",
                           visible = "legendonly", line = linea(COL$tinta2, 1.5),
                           hovertemplate = "%{x} · %{y:.2f}<extra>Suavizado de la serie completa</extra>")
  }
  observado <- rep("Observado", length(x))
  if (isTRUE(r$ajuste_por_tramo)) {
    for (k in seq_len(nrow(r$tramos))) {
      periodo <- r$tramos[k, ]
      dentro <- is.finite(x) & is.finite(y) & y > 0 & x >= periodo$desde & x <= periodo$hasta
      observado[dentro] <- sprintf("Observado · tramo %d–%d", periodo$desde, periodo$hasta)
    }
  }
  p <- plotly::add_trace(p, x = x, y = y, type = "scatter", mode = "lines+markers", name = "Valores observados",
                         line = linea(COLOR_LINEA_OBSERVADA, 1.2), marker = punto(COL$tinta2, 6),
                          connectgaps = FALSE, hovertemplate = paste0("%{x} · %{y:.2f}<extra>", observado, "</extra>"))
  rellenos <- switch(sombreado,
    tendencia = .fondo_tramo(clase),
    tramo = rep_len(c("#E7EEF7", "#F6EBDB"), nrow(tr)),
    ninguno = character(0))
  limites <- .limites_bandas(r)
  bandas <- lapply(seq_along(rellenos), function(k)
    list(type = "rect", layer = "below", x0 = limites$desde[k], x1 = limites$hasta[k],
         yref = "paper", y0 = 0, y1 = 1, fillcolor = rellenos[k], line = list(width = 0)))
  formas <- if (length(r$quiebres) > 10) list() else
    lapply(r$quiebres, function(q) {
      borde <- q - if (isTRUE(r$ajuste_por_tramo)) 0.5 else 0
      list(type = "line", layer = "below", x0 = borde, x1 = borde, yref = "paper", y0 = 0, y1 = 1,
           line = list(color = COL$eje, width = 1))
    })
  p <- estilo(p, ytitulo = ytitulo, hover = "closest", margen = list(l = 52, r = 16, t = 56, b = 36))
  p <- plotly::layout(p, shapes = c(bandas, formas), xaxis = list(tickformat = "d"))
  texto <- sprintf("%d–%d · %s\nVAP anual %s", tr$desde, tr$hasta, .etq_tend[clase],
                   fvap(tr$VAP, tr$LI, tr$LS))
  .tooltip_bandas(p, lapply(seq_along(rellenos), function(k)
    list(desde = limites$desde[k], hasta = limites$hasta[k], texto = texto[k])))
}

# Observaciones e intervalo de proyección para el indicador mostrado.
graf_proyeccion <- function(r, modo) {
  d <- r$tabla
  h <- r$historico
  h <- h[h$anio >= min(r$inicio, r$fin - 12), ]
  tasa <- modo == "tasa"
  columnas <- if (tasa) c("tasa_proyectada", "tasa_li", "tasa_ls")
              else c("defunciones_proyectadas", "defunciones_li", "defunciones_ls")
  y <- d[[columnas[1]]]; li <- d[[columnas[2]]]; ls <- d[[columnas[3]]]
  titulo <- if (tasa) "Tasa por 1.000 nacidos vivos" else "Defunciones"
  hfmt <- if (tasa) "%{y:.2f}" else "%{y:,.0f}"
  p <- plotly::plot_ly()
  if (nrow(d) > 1) {
    p <- plotly::add_ribbons(p, x = d$anio, ymin = li, ymax = ls, name = "Intervalo del 95 %",
                             fillcolor = rgba(COL$azul, .19), line = list(width = 0), hoverinfo = "skip")
  }
  p <- plotly::add_trace(p, x = h$anio, y = if (tasa) h$tasa else h$def,
                        name = "Serie observada", type = "scatter", mode = "lines+markers",
                        line = linea(COL$pizarra, 2.4), marker = punto(COL$pizarra, 6), hovertemplate = hfmt)
  p <- plotly::add_trace(p, x = d$anio, y = y, name = "Proyección", type = "scatter", mode = "lines+markers",
                        line = c(linea(COL$azul, 2.5), list(dash = "dash")), marker = punto(COL$azul, 7),
                        error_y = if (nrow(d) == 1) list(type = "data", symmetric = FALSE, array = ls - y,
                                                         arrayminus = y - li, color = COL$azul),
                        hovertemplate = hfmt)
  plotly::layout(estilo(p, ytitulo = titulo, margen = list(l = 62, r = 18, t = 48, b = 36)),
                 xaxis = list(tickformat = "d", nticks = 8),
                 shapes = list(list(type = "line", layer = "below", x0 = r$fin + .5, x1 = r$fin + .5, y0 = 0, y1 = 1,
                                    yref = "paper", line = list(color = COL$eje, dash = "dot"))))
}

# Línea de tiempo: una fila por método, un segmento por tramo.
graf_comparacion <- function(lista) {
  nombres <- vapply(lista, function(r) r$metodo, "")
  p <- plotly::plot_ly()
  vistos <- character(0)
  for (i in seq_along(lista)) {
    tr <- lista[[i]]$tramos
    limites <- .limites_bandas(lista[[i]])
    clase <- .clase_vista(tr)
    for (k in seq_len(nrow(tr))) {
      cl <- clase[k]
      txt <- sprintf("<b>%s</b><br>%d–%d: %s<br>VAP %s", nombres[i], tr$desde[k], tr$hasta[k],
                     tolower(.etiqueta_tramo(if (cl == "DETENIDO") cl else tr$etiqueta[k])), fvap(tr$VAP[k], tr$LI[k], tr$LS[k]))
      p <- plotly::add_trace(p, x = c(limites$desde[k] + 0.12, limites$hasta[k] - 0.12), y = rep(nombres[i], 2),
                             type = "scatter", mode = "lines",
                             line = list(color = COL_TENDENCIA[[cl]], width = 14),
                             name = .etq_tend[[cl]], legendgroup = cl, showlegend = !(cl %in% vistos),
                             text = txt, hovertemplate = "%{text}<extra></extra>")
      vistos <- c(vistos, cl)
    }
  }
  p <- estilo(p, hover = "closest", y0 = FALSE, margen = list(l = 8, r = 16, t = 36, b = 36))
  plotly::layout(p, yaxis = list(categoryorder = "array", categoryarray = rev(nombres), showgrid = FALSE,
                                 tickfont = list(color = COL$tinta2, size = 12)),
                 xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, dtick = 5))
}

# Gráfico SVG estático para el informe descargable (sin dependencias).
svg_tendencia <- function(x, y, r, ancho = 760, alto = 360) {
  ml <- 46; mr <- 14; mt <- 28; mb <- 34
  lineas <- .lineas_tendencia(r)
  ymax <- max(y, lineas$ajustado, na.rm = TRUE) * 1.08
  xlim <- range(x) + c(-0.5, 0.5)
  sx <- function(v) ml + (v - xlim[1]) / diff(xlim) * (ancho - ml - mr)
  sy <- function(v) alto - mb - v / ymax * (alto - mt - mb)
  tk <- pretty(c(0, ymax), 5); tk <- tk[tk <= ymax]
  s <- sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="100%%" style="max-width:%dpx;font-family:system-ui,Segoe UI,Arial,sans-serif">', ancho, alto, ancho)
  tr <- r$tramos
  limites <- .limites_bandas(r)
  clase <- .clase_vista(tr)
  relleno <- .fondo_tramo(clase)
  s <- c(s, sprintf('<rect x="%.1f" y="%d" width="%.1f" height="%d" fill="%s"/>',
                    sx(limites$desde), mt, sx(limites$hasta) - sx(limites$desde),
                    alto - mt - mb, relleno))
  for (t in tk) s <- c(s, sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#e1e0d9"/><text x="%d" y="%.1f" font-size="11" fill="#898781" text-anchor="end">%s</text>',
                                  ml, ancho - mr, sy(t), sy(t), ml - 6, sy(t) + 4, format(t, decimal.mark = ",")))
  ax <- pretty(x, 8); ax <- ax[ax >= min(x) & ax <= max(x)]
  for (a in ax) s <- c(s, sprintf('<text x="%.1f" y="%d" font-size="11" fill="#898781" text-anchor="middle">%d</text>', sx(a), alto - 12, a))
  quiebres <- r$quiebres - if (isTRUE(r$ajuste_por_tramo)) 0.5 else 0
  if (length(quiebres) && length(quiebres) <= 10)
    s <- c(s, sprintf('<line x1="%.1f" x2="%.1f" y1="%d" y2="%d" stroke="#c3c2b7"/>',
                      sx(quiebres), sx(quiebres), mt, alto - mb))
  j <- which(diff(x) == 1 & is.finite(head(y, -1L)) & is.finite(tail(y, -1L)))
  if (length(j))
    s <- c(s, sprintf('<line x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" stroke="%s"/>',
                      sx(x[j]), sx(x[j + 1L]), sy(y[j]), sy(y[j + 1L]), COLOR_LINEA_OBSERVADA))
  for (k in seq_len(nrow(tr))) {
    l <- lineas[lineas$tramo == k, ]
    if (is.null(l) || nrow(l) == 0) next
    s <- c(s, sprintf('<polyline fill="none" stroke="%s" stroke-width="3" stroke-linecap="round" points="%s"/>',
                      .color_tramo(clase[k]),
                      paste(sprintf("%.1f,%.1f", sx(l$anio), sy(l$ajustado)), collapse = " ")))
    if (nrow(tr) <= 6 && !is.na(tr$VAP[k]))
      s <- c(s, sprintf('<text x="%.1f" y="%d" font-size="11" fill="#52514e" text-anchor="middle">%s %%%s</text>',
                        sx((limites$desde[k] + limites$hasta[k]) / 2), mt - 10, fsig(tr$VAP[k]), if (!is.na(tr$p[k]) && tr$p[k] < 0.05) "*" else ""))
  }
  ok <- is.finite(y)
  s <- c(s, sprintf('<circle cx="%.1f" cy="%.1f" r="3.5" fill="#0b0b0b" stroke="#fff" stroke-width="1.5"/>', sx(x[ok]), sy(y[ok])))
  paste(c(s, "</svg>"), collapse = "\n")
}

.tabla_html <- function(d, encabezados, clases = rep("", nrow(d)), titulo = NULL) {
  celdas <- apply(d, 1, function(f) paste0("<td>", f, "</td>", collapse = ""))
  apertura <- ifelse(nzchar(clases), sprintf('<tr class="%s">', clases), "<tr>")
  filas <- paste0(apertura, celdas, "</tr>")
  paste0("<table>", if (!is.null(titulo)) paste0("<caption>", titulo, "</caption>"),
         "<thead><tr>", paste0("<th>", encabezados, "</th>", collapse = ""), "</tr></thead><tbody>",
         paste(filas, collapse = ""), "</tbody></table>")
}

tabla_tramos_html <- function(tr, chips = TRUE, titulo = NULL) {
  etiqueta <- if (is.null(tr$etiqueta)) tr$tendencia else tr$etiqueta
  etiqueta[.clase_vista(tr) %in% "DETENIDO"] <- "DETENIDO"
  etiquetas <- if (chips) vapply(etiqueta, chip_tendencia, "") else
    tolower(.etiqueta_tramo(etiqueta))
  d <- data.frame(periodo = sprintf("%d-%d", tr$desde, tr$hasta), anios = tr$n,
                  vap = fvap(tr$VAP, tr$LI, tr$LS), p = fp(tr$p), tend = etiquetas)
  .tabla_html(d, c("Período", "Años", "VAP anual (IC 95 %)", "p", "Tendencia"), titulo = titulo)
}

# Informe HTML autocontenido con el resultado, la explicación del método y la comparación.
informe_html <- function(archivo, titulo, subtitulo, x, y, r, id_metodo, comparacion = NULL) {
  m <- METODOS[[id_metodo]]
  comp <- ""
  if (!is.null(comparacion)) {
    cd <- do.call(rbind, lapply(comparacion, resumen_metodo))
    comp <- paste0("<h2>Comparación entre métodos</h2>", .tabla_html(data.frame(
      cd$metodo, cd$quiebres, sprintf("%d–%d", cd$ultimo_desde, cd$ultimo_hasta),
      fvap(cd$VAP, cd$LI, cd$LS), tolower(.etiqueta_tramo(cd$tendencia))),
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
    ".sub{color:#52514e;margin-top:0}table{border-collapse:collapse;width:100%;font-size:14px;margin:12px 0}caption{text-align:left;font-weight:700;padding:6px 8px}th{text-align:left;color:#52514e;font-weight:600;border-bottom:1px solid #c3c2b7;padding:6px 8px}",
    "td{border-bottom:1px solid #e1e0d9;padding:6px 8px;font-variant-numeric:tabular-nums}.nota{color:#52514e;font-size:13px}",
    ".estado{font-size:11px;font-weight:600;color:#52514e;border:1px solid #c3c2b7;border-radius:10px;padding:1px 8px;margin-left:6px;vertical-align:middle}",
    ".chip{font-size:12px}</style></head><body>",
    sprintf("<h1>%s</h1><p class='sub'>%s</p>", titulo, subtitulo),
    sprintf("<h2>Resultado: %s</h2>", r$metodo),
    svg_tendencia(x, y, r),
    if (isTRUE(r$ajuste_por_tramo))
      "<p class='nota'>Los puntos unidos en gris muestran las tasas observadas. La línea de color muestra el ajuste de cada tramo. Los ajustes consecutivos se unen entre años. El asterisco indica p &lt; 0,05.</p>"
    else "<p class='nota'>Puntos: valores observados. Líneas: tendencia ajustada de cada tramo. El asterisco indica p &lt; 0,05.</p>",
    if ("DETENIDO" %in% .clase_vista(r$tramos))
      "<p class='nota'>En amarillo, el tramo final sin cambio significativo que sigue a un descenso: la tasa dejó de bajar.</p>" else "",
    if (nrow(r$tramos)) tabla_tramos_html(r$tramos, chips = FALSE, titulo = "Tramos del método"),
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
