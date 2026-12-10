# El período y su clasificación proceden del mismo ajuste que muestra Tendencias.
# La tasa se estima a partir de los conteos registrados dentro de ese período.
referencias_provinciales <- function(serie) {
  serie <- serie[serie$cod != "00", ]
  fin <- max(serie$anio)
  series <- split(serie, serie$cod)
  defunciones <- c(TMI = "def_infantiles", TMN = "def_neonatales", TMPN = "def_posneonatales")

  estimar <- function(s, indicador) {
    s <- s[order(s$anio), ]
    muertes <- s[[defunciones[[indicador]]]]
    stopifnot(tail(s$anio, 1) == fin, all(diff(s$anio) == 1),
              all(is.finite(s$nacidos_vivos) & s$nacidos_vivos > 0),
              all(is.finite(muertes) & muertes >= 0))
    tr <- tail(m_quiebres_recientes(s$anio, s[[indicador]], def = muertes)$tramos, 1)
    final <- nrow(s)
    categoria <- if (all(muertes > 0)) 1L else if (!any(muertes > 0)) 4L else
      if (any(tail(muertes, 3) > 0)) 2L else 3L
    fila <- data.frame(anio = fin, cod = s$cod[final], jurisdiccion = s$jurisdiccion[final],
      indicador = indicador, nacidos_vivos = s$nacidos_vivos[final],
      defunciones_registradas = muertes[final], tasa_registrada = round(s[[indicador]][final], 2),
      tasa_referencia = NA_real_, referencia_ic95_li = NA_real_, referencia_ic95_ls = NA_real_,
      inicio_ajuste = NA_integer_, fin_ajuste = NA_integer_, modelo = "sin_estimacion",
      direccion_ajuste = NA_character_, categoria = categoria, tendencia_tramo = NA_character_,
      vap_aplicada = NA_real_, dispersion = NA_real_)
    if (!nrow(tr) || tr$hasta != fin || !tr$tendencia %in% c("ESTABLE", "AUMENTO", "DESCENSO")) return(fila)
    dentro <- s$anio >= tr$desde
    d <- data.frame(muertes = muertes[dentro], t = s$anio[dentro] - fin,
                    exposicion = s$nacidos_vivos[dentro] / 1000)
    fila$inicio_ajuste <- tr$desde
    fila$fin_ajuste <- tr$hasta
    fila$tendencia_tramo <- tr$tendencia
    constante <- tr$tendencia == "ESTABLE"
    fila$vap_aplicada <- if (constante) 0 else tr$VAP
    fila$modelo <- if (constante) "tasa_acumulada" else "tasa_con_pendiente_de_tendencias"
    fila$direccion_ajuste <- if (constante) "nivel constante" else tolower(tr$tendencia)
    # E[muertes_t] = tasa_final * exposición_t * (1 + VAP/100)^(año_t - año_final).
    # Con VAP cero, la estimación se reduce a la tasa conjunta del tramo.
    exposicion <- d$exposicion * exp(d$t * log1p(fila$vap_aplicada / 100))
    total <- sum(d$muertes)
    tasa <- total / sum(exposicion)
    esperadas <- tasa * exposicion
    fila$dispersion <- if (total > 0) sum((d$muertes - esperadas)^2 / esperadas) / (nrow(d) - 1) else 0
    intervalo <- if (fila$dispersion > 1) {
      margen <- stats::qt(.975, df = nrow(d) - 1) * sqrt(fila$dispersion / total)
      tasa * exp(c(-margen, margen))
    } else stats::poisson.test(total, T = sum(exposicion))$conf.int
    estimacion <- c(tasa, intervalo)
    stopifnot(all(is.finite(estimacion)), estimacion[2] <= estimacion[1], estimacion[1] <= estimacion[3])
    fila[c("tasa_referencia", "referencia_ic95_li", "referencia_ic95_ls")] <- as.list(unname(estimacion))
    fila
  }
  do.call(rbind, lapply(names(defunciones), function(indicador)
    do.call(rbind, lapply(series, estimar, indicador = indicador))))
}
