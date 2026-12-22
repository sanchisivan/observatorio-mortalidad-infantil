# =============================================================================
#  Reportes descargables por jurisdicción: PDF (A4) y PowerPoint (16:9)
#  Dos versiones:
#   - breve: para difusión (mensajes clave, situación, tendencia, comparación y
#     una explicación sencilla de qué es la mortalidad infantil);
#   - extendido: agrega por qué se analiza la tendencia, componentes, causas,
#     desigualdad, glosario y notas metodológicas.
#  PDF con el dispositivo pdf() de R; PowerPoint con officer e imágenes de ragg.
# =============================================================================

REP <- list(petroleo = "#0E4D64", verde = "#009F2F", lima = "#B5C800", pizarra = "#333C4E",
            tinta = "#1f2a33", tinta2 = "#4a5862", tenue = "#7b8790", linea = "#d9dee3",
            fondo = "#f2f5f7", recuadro = "#eef4f6", sube = "#a12626", baja = "#184f95", igual = "#555b66")
REP_LOGOS <- file.path("www", "reporte")
REP_MESES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
               "septiembre", "octubre", "noviembre", "diciembre")
REP_IND_TXT <- c(TMI = "mortalidad infantil", TMN = "mortalidad neonatal", TMPN = "mortalidad posneonatal")
REP_FUENTE <- "Fuente: DEIS, Ministerio de Salud de la Nación. Elaboración: Observatorio de Mortalidad Infantil, Cátedra de Epidemiología y Salud Pública, FBCB-UNL."
# Cuartiles de NBI: una sola tonalidad, de claro (menor pobreza) a oscuro (mayor pobreza)
REP_CUARTIL_COL <- c(Q1 = "#9fc2ec", Q2 = "#5f98dc", Q3 = "#2a6cc0", Q4 = "#143c78")
REP_TIPO <- c(breve = "Reporte breve", extendido = "Reporte extendido")

fecha_larga <- function(d = Sys.Date()) {
  sprintf("%d de %s de %s", as.integer(format(d, "%d")), REP_MESES[as.integer(format(d, "%m"))], format(d, "%Y"))
}

# ---- textos explicativos (iguales para todas las jurisdicciones) ------------------------
EXPLICA <- list(
  que_es = c(
    "La tasa de mortalidad infantil indica cuántos niños y niñas mueren antes de cumplir un año por cada 1.000 nacidos vivos, en un lugar y un año determinados.",
    "Es uno de los indicadores más usados para conocer la salud de una población: refleja el acceso a la atención y su calidad durante el embarazo, el parto y el primer año de vida, y también las condiciones de vida de las familias, como la alimentación, la vivienda, el agua segura, el saneamiento y la educación."),
  componentes = c(
    "Tiene dos componentes. La mortalidad neonatal (primeros 27 días de vida) se relaciona sobre todo con la prematurez, el bajo peso al nacer, las malformaciones congénitas y la atención del embarazo y del parto.",
    "La mortalidad posneonatal (de 28 días a 11 meses) es más sensible a las condiciones de vida y del ambiente: infecciones respiratorias, diarreas y lesiones."),
  importa = c(
    "En la Argentina la mortalidad infantil bajó de forma sostenida durante décadas, y una parte importante de las muertes que todavía ocurren se considera reducible con intervenciones conocidas.",
    "Por eso lo esperable es que siga bajando. Un estancamiento o un aumento es una señal de alerta que merece explicación."),
  azar = "La tasa de un solo año puede subir o bajar por azar, sobre todo donde nacen pocos bebés. Por ejemplo, en una provincia con 3.000 nacimientos, cinco defunciones más elevan la tasa en 1,7 por 1.000. Comparar un año con el anterior puede llevar a conclusiones equivocadas.",
  tramos = "Por eso el observatorio analiza toda la serie desde 1980: identifica los años en que cambió la tendencia (puntos de quiebre) y estima, para cada tramo, la variación anual promedio con su intervalo de confianza.",
  significancia = "Si el intervalo de confianza excluye el cero, el cambio es estadísticamente significativo. Si lo incluye, los datos del tramo son compatibles con una tasa sin cambios.",
  referencia = "La tasa de referencia resume la situación actual de cada jurisdicción a partir del último tramo de su tendencia. Puede coincidir con la tasa del último año o resumir un período reciente, y es más estable que la tasa de un solo año.",
  lectura = c(DESCENSO = "Descenso: la tasa baja de manera significativa, como es esperable.",
              ESTABLE = "Sin cambio significativo: el análisis no distingue con claridad un descenso o un aumento en ese tramo.",
              DETENIDO = "Dejó de bajar: después de un descenso, el tramo más reciente no muestra un cambio significativo.",
              AUMENTO = "Aumento: la tasa sube de manera significativa y requiere atención."),
  grafico = "El fondo y la línea continua corresponden a los tramos detectados. Celeste indica descenso; amarillo, que la tasa dejó de bajar (tramo final sin cambio significativo después de un descenso); gris, otros períodos sin cambio significativo, y rojo claro, aumento. Los puntos muestran las tasas anuales.",
  desigualdad = "Los promedios nacionales esconden diferencias entre provincias y entre grupos de población. Reducir la mortalidad infantil implica también achicar esas brechas, que en buena parte se explican por las condiciones de vida.")

GLOSARIO <- c(
  "Tasa de mortalidad infantil" = "Defunciones de menores de un año por cada 1.000 nacidos vivos del mismo lugar y año.",
  "Mortalidad neonatal" = "Defunciones en los primeros 27 días de vida por cada 1.000 nacidos vivos.",
  "Mortalidad posneonatal" = "Defunciones entre los 28 días y los 11 meses de vida por cada 1.000 nacidos vivos.",
  "Tasa registrada" = "La que surge de las defunciones y los nacimientos de un solo año.",
  "Tasa de referencia" = "Valor que, según el análisis estadístico de la serie, representa la situación actual. Se estima con el último tramo de la tendencia.",
  "Punto de quiebre" = "Año en que cambia el ritmo de la tendencia.",
  "Variación anual porcentual" = "Cuánto sube o baja la tasa en promedio por año dentro de un tramo.",
  "Intervalo de confianza del 95 %" = "Rango de valores compatibles con los datos; expresa la incertidumbre de una estimación.",
  "Estadísticamente significativo" = "Cambio cuyo intervalo de confianza del 95 % excluye el cero.",
  "NBI" = "Necesidades básicas insatisfechas: indicador censal de pobreza estructural (hacinamiento, vivienda precaria, falta de baño, niños que no asisten a la escuela o baja capacidad de subsistencia).",
  "Cuartiles de NBI" = "Cuatro grupos de seis provincias ordenadas según su porcentaje de población con NBI en el censo 2022, del 1 (menor pobreza) al 4 (mayor pobreza).")

# ---- datos ------------------------------------------------------------------------------
reporte_datos <- function(cod, tmi, situacion, causas, cuart, cuart_prov = NULL, censo_nbi = "2022") {
  s <- tmi[tmi$cod == cod, ]; s <- s[order(s$anio), ]
  nombre <- if (cod == "00") "Argentina" else s$jurisdiccion[1]
  lugar <- if (cod == "00") "la Argentina" else nombre
  ult <- max(s$anio)
  u <- s[s$anio == ult, ]; u0 <- s[s$anio == ult - 1, ]; p0 <- s[s$anio == min(s$anio), ]
  col_def <- c(TMI = "def_infantiles", TMN = "def_neonatales", TMPN = "def_posneonatales")
  tend <- lapply(c(TMI = "TMI", TMN = "TMN", TMPN = "TMPN"), function(k) m_quiebres_recientes(s$anio, s[[k]], def = s[[col_def[[k]]]]))
  rk <- situacion[situacion$indicador == "TMI" & situacion$anio == max(situacion$anio) & is.finite(situacion$tasa_referencia), ]
  rk <- rk[order(-rk$tasa_referencia), ]
  ref <- if (cod == "00") NULL else situacion[situacion$cod == cod & situacion$anio == max(situacion$anio), ]
  ca <- causas[causas$cod == cod, ]
  anio_causas <- max(ca$anio)   # cada lugar usa su último año con causas
  ca <- ca[ca$anio == anio_causas, ]
  ca$pct <- if (sum(ca$defunciones) > 0) ca$defunciones / sum(ca$defunciones) * 100 else 0
  ca <- ca[order(ca$causa_cod == "OT", -ca$defunciones), ]
  q <- cuart[cuart$anio == max(cuart$anio), ]
  cuartil <- if (!is.null(cuart_prov) && cod != "00") cuart_prov$cuartil[cuart_prov$prov == cod][1] else NA_character_
  list(cod = cod, nombre = nombre, lugar = lugar, s = s, ult = ult, ini = min(s$anio), u = u, u0 = u0, p0 = p0,
       tend = tend, ranking = rk, ref = ref, causas = ca, anio_causas = anio_causas,
       anio_ref = max(situacion$anio), cuartiles = q, cuart_serie = cuart, cuartil = cuartil, censo_nbi = censo_nbi,
       nacional_ult = tmi$TMI[tmi$cod == "00" & tmi$anio == max(situacion$anio)],
       pct_neo = as.integer(round(u$def_neonatales / (u$def_neonatales + u$def_posneonatales) * 100)))
}

# ---- textos que dependen de los datos ---------------------------------------------------
texto_cambio <- function(actual, anterior, anio_ant, d = 1) {
  dif <- round(actual, d) - round(anterior, d); pct <- (actual / anterior - 1) * 100
  if (abs(dif) < 10^-(d + 1)) {
    if (round(pct, 1) == 0) sprintf("igual que en %d", anio_ant)
    else sprintf("casi igual que en %d (%s %%)", anio_ant, fsig(pct))
  } else sprintf("%s %s que en %d (%s %%)", fnum(abs(dif), d), if (dif > 0) "más" else "menos", anio_ant, fsig(pct))
}

texto_cambio_corto <- function(actual, anterior, anio_ant, d = 1) {
  sprintf("%d: %s (%s %%)", anio_ant, fnum(anterior, d), fsig((actual / anterior - 1) * 100))
}

texto_tendencia <- function(r, ind) {
  tr <- r$tramos
  if (!nrow(tr)) return("No fue posible estimar la tendencia con los datos disponibles.")
  ul <- tr[nrow(tr), ]; nom <- REP_IND_TXT[[ind]]
  if (ul$tendencia == "SIN DATOS")
    return(sprintf("Las tasas disponibles entre %d y %d no alcanzan para estimar la tendencia de la %s.", ul$desde, ul$hasta, nom))
  ic <- sprintf("intervalo de confianza del 95 %%: %s a %s %%", fsig(ul$LI), fsig(ul$LS))
  pr <- if (nrow(tr) > 1 && tr$tendencia[nrow(tr) - 1] != "SIN DATOS") tr[nrow(tr) - 1, ] else NULL
  previo <- if (is.null(pr)) "" else pr$tendencia
  if (ul$tendencia == "ESTABLE" && previo == "DESCENSO")
    return(sprintf("Desde %d la %s dejó de descender: entre %d y %d no mostró un cambio estadísticamente significativo (variación anual estimada %s %%; %s). En el tramo anterior (%d–%d) había bajado %s %% por año.",
                   ul$desde, nom, ul$desde, ul$hasta, fsig(ul$VAP), ic, pr$desde, pr$hasta, fnum(abs(pr$VAP))))
  if (ul$tendencia == "AUMENTO" && previo == "DESCENSO")
    return(sprintf("En %d–%d, la %s aumentó en promedio %s %% por año (%s), después de bajar %s %% por año en %d–%d.",
                   ul$desde, ul$hasta, nom, fnum(abs(ul$VAP)), ic, fnum(abs(pr$VAP)), pr$desde, pr$hasta))
  if (ul$tendencia == "DESCENSO" && previo %in% c("ESTABLE", "AUMENTO") && ul$desde >= ul$hasta - 12)
    return(sprintf("En %d–%d, la %s volvió a descender, en promedio %s %% por año (%s), después de un período %s (%d–%d).",
                   ul$desde, ul$hasta, nom, fnum(abs(ul$VAP)), ic,
                   if (previo == "AUMENTO") "de aumento" else "sin cambio significativo", pr$desde, pr$hasta))
  base <- switch(ul$tendencia,
    DESCENSO = sprintf("En %d–%d, la %s descendió en promedio %s %% por año (%s).", ul$desde, ul$hasta, nom, fnum(abs(ul$VAP)), ic),
    AUMENTO = sprintf("En %d–%d, la %s aumentó en promedio %s %% por año (%s).", ul$desde, ul$hasta, nom, fnum(abs(ul$VAP)), ic),
    sprintf("Entre %d y %d, la %s no mostró un cambio estadísticamente significativo. La variación anual estimada fue %s %% (%s).",
            ul$desde, ul$hasta, nom, fsig(ul$VAP), ic))
  if (!is.null(pr))
    base <- paste(base, sprintf("En el tramo anterior (%d–%d) la variación anual fue %s %%.", pr$desde, pr$hasta, fsig(pr$VAP)))
  base
}

# Lectura del último tramo a la luz del anterior. Si al final hay varios tramos seguidos sin
# cambio significativo, se leen juntos desde el primero.
.lectura_tramo <- function(r, ult) {
  tr <- r$tramos; n <- nrow(tr)
  if (!n || tr$tendencia[n] == "SIN DATOS") return(list(caso = "sin_datos"))
  ul <- tr[n, ]; k <- n
  if (ul$tendencia == "ESTABLE") k <- .inicio_meseta(tr)
  pr <- if (k > 1 && tr$tendencia[k - 1] != "SIN DATOS") tr[k - 1, ] else NULL
  caso <- switch(ul$tendencia,
    ESTABLE = if (is.null(pr)) "sin_cambio" else if (pr$tendencia == "DESCENSO" || .baja_entre_mesetas(tr, k)) "dejo_de_bajar" else "dejo_de_subir",
    AUMENTO = if (!is.null(pr) && pr$tendencia == "DESCENSO") "paso_a_subir" else "sube",
    DESCENSO = if (!is.null(pr) && pr$tendencia %in% c("AUMENTO", "ESTABLE") && ul$desde >= ult - 12) "volvio_a_bajar" else "baja",
    "sin_datos")
  list(caso = caso, ul = ul, pr = pr, k = k, desde = tr$desde[k], reciente = tr$desde[k] >= ult - 12)
}

# Verbo para las frases sobre los componentes («la mortalidad neonatal ...»), en singular o plural.
.verbo_historia <- function(r, ult, plural = FALSE) {
  l <- .lectura_tramo(r, ult)
  v <- function(sg, pl) if (plural) pl else sg
  switch(l$caso,
    sin_cambio = v("no muestra cambios significativos", "no muestran cambios significativos"),
    dejo_de_bajar = if (l$reciente) sprintf("%s (sin cambio significativo desde %d)", v("dejó de descender", "dejaron de descender"), l$desde)
                    else sprintf("%s un descenso significativo desde %d", v("no muestra", "no muestran"), l$desde),
    dejo_de_subir = sprintf("%s (sin cambio significativo desde %d)", v("dejó de aumentar", "dejaron de aumentar"), l$desde),
    paso_a_subir = sprintf("%s desde %d", v("pasó a aumentar", "pasaron a aumentar"), l$ul$desde),
    sube = v("aumenta", "aumentan"),
    volvio_a_bajar = sprintf("%s desde %d", v("volvió a descender", "volvieron a descender"), l$ul$desde),
    baja = v("sigue descendiendo", "siguen descendiendo"),
    v("no tiene una tendencia estimable", "no tienen una tendencia estimable"))
}

# Frase de los componentes: si ambos cuentan lo mismo, se dice una sola vez.
.frase_componentes <- function(R) {
  a <- .verbo_historia(R$tend$TMN, R$ult); b <- .verbo_historia(R$tend$TMPN, R$ult)
  if (identical(a, b)) sprintf("la mortalidad neonatal y la posneonatal %s", .verbo_historia(R$tend$TMN, R$ult, plural = TRUE))
  else sprintf("la mortalidad neonatal %s y la posneonatal %s", a, b)
}

.verbo_tendencia <- function(r) {
  tr <- r$tramos
  if (!nrow(tr)) return("no tiene una tendencia estimable")
  switch(tr$tendencia[nrow(tr)], DESCENSO = "baja", AUMENTO = "sube", ESTABLE = "no muestra cambios significativos",
         "no tiene una tendencia estimable")
}

# Comparación de la tasa de referencia de una provincia con el total del país (según el intervalo de confianza)
.relacion_pais <- function(rf, nac) {
  if (is.finite(rf$referencia_ic95_li) && rf$referencia_ic95_li > nac) "mayor"
  else if (is.finite(rf$referencia_ic95_ls) && rf$referencia_ic95_ls < nac) "menor"
  else "similar"
}

# Lee el último tramo de la TMI a la luz de todos los anteriores. Devuelve el titular del reporte,
# el mensaje sobre la tendencia actual, el mensaje sobre la historia y una frase para el texto extendido.
.historia_tmi <- function(R) {
  tr <- R$tend$TMI$tramos; n <- nrow(tr)
  if (!n) {
    return(list(titular = sprintf("Datos insuficientes para estimar la tendencia en %s", R$lugar),
                actual = texto_tendencia(R$tend$TMI, "TMI"), historia = NULL, frase = ""))
  }
  s <- R$s; ini <- R$ini; lugar <- R$lugar
  lec <- .lectura_tramo(R$tend$TMI, R$ult)
  ul <- tr[n, ]; k <- if (is.null(lec$k)) n else lec$k
  prev <- tr[seq_len(k - 1), , drop = FALSE]; pr <- if (k > 1) tr[k - 1, ] else NULL
  sin_cambio <- prev[prev$tendencia == "ESTABLE", ]
  aumentos <- prev[prev$tendencia == "AUMENTO", ]
  ritmo <- function(v) fnum(abs(v))
  # Los períodos contiguos se nombran juntos (por ejemplo, 1993–1999 y 2000–2003 como 1993–2003).
  entre <- function(d) {
    d <- d[order(d$desde), , drop = FALSE]
    g <- cumsum(c(TRUE, d$desde[-1] > d$hasta[-nrow(d)] + 1L))
    paste(sprintf("entre %d y %d", tapply(d$desde, g, min), tapply(d$hasta, g, max)), collapse = " y ")
  }
  v0 <- s$TMI[s$anio == ini]; v1 <- s$TMI[s$anio == R$ult]
  historia <- if (v1 < v0)
    sprintf("Desde %d la tasa bajó %s %%, de %s a %s por 1.000.", ini, fnum((1 - v1 / v0) * 100, 0), fnum(v0), fnum(v1))
  else sprintf("Entre %d y %d la tasa pasó de %s a %s por 1.000.", ini, R$ult, fnum(v0), fnum(v1))
  antecedentes <- c(
    if (nrow(sin_cambio)) sprintf("En la serie completa, el análisis no detectó cambios significativos %s.", entre(sin_cambio)),
    if (nrow(aumentos)) sprintf("En la serie completa, el análisis detectó aumentos significativos %s.", entre(aumentos)))
  frase <- ""
  if (ul$tendencia == "SIN DATOS") {
    titular <- sprintf("Con los datos recientes no se puede estimar la tendencia en %s", lugar)
    actual <- texto_tendencia(R$tend$TMI, "TMI")
  } else if (ul$tendencia %in% c("ESTABLE", "AUMENTO")) {
    desde <- lec$desde
    if (ul$tendencia == "AUMENTO") {
      titular <- sprintf("La mortalidad infantil aumentó en %s entre %d y %d", lugar, ul$desde, ul$hasta)
      actual <- sprintf("Entre %d y %d la tasa aumentó %s %% por año en promedio, un aumento estadísticamente significativo.",
                        ul$desde, ul$hasta, ritmo(ul$VAP))
    } else if (lec$caso == "dejo_de_bajar") {
      titular <- if (lec$reciente) sprintf("La mortalidad infantil dejó de descender en %s", lugar)
                 else sprintf("La mortalidad infantil no muestra un descenso significativo en %s desde %d", lugar, desde)
      actual <- sprintf("Desde %d dejó de descender: entre %d y %d la tasa no mostró un cambio estadísticamente significativo.",
                        desde, desde, ul$hasta)
      # Precedentes: períodos anteriores sin descenso significativo.
      # Precedentes: períodos sin descenso que siguieron a un descenso (no cuenta el comienzo de la serie).
      tras_descenso <- vapply(seq_len(nrow(prev)), function(i) {
        j <- i
        while (j > 1 && prev$tendencia[j - 1] == prev$tendencia[i]) j <- j - 1
        j > 1 && prev$tendencia[j - 1] == "DESCENSO"
      }, logical(1))
      pc <- prev[tras_descenso & prev$tendencia == "ESTABLE", , drop = FALSE]
      pa <- prev[tras_descenso & prev$tendencia == "AUMENTO", , drop = FALSE]
      antecedentes <- c(
        if (nrow(pc)) sprintf("Ya había ocurrido antes: el análisis no detectó cambios significativos %s.", entre(pc)),
        if (nrow(pa)) sprintf("%s el análisis detectó aumentos significativos %s.",
                              if (nrow(pc)) "Además," else "Ya había ocurrido antes:", entre(pa)))
      if (!length(antecedentes))
        antecedentes <- sprintf("Es la primera vez desde %d que el análisis detecta que la tasa deja de bajar.", ini)
    } else if (lec$caso == "dejo_de_subir") {
      titular <- sprintf("La mortalidad infantil dejó de aumentar en %s", lugar)
      actual <- sprintf("Desde %d dejó de aumentar: entre %d y %d la tasa no mostró un cambio estadísticamente significativo.",
                        desde, desde, ul$hasta)
    } else {
      titular <- sprintf("La mortalidad infantil no muestra cambios significativos en %s", lugar)
      actual <- sprintf("Entre %d y %d la tasa no mostró un cambio estadísticamente significativo.", desde, ul$hasta)
    }
    if (!is.null(pr) && pr$tendencia == "DESCENSO")
      actual <- paste(sprintf("Entre %d y %d la tasa bajó %s %% por año en promedio.", pr$desde, pr$hasta, ritmo(pr$VAP)), actual)
    else if (!is.null(pr) && pr$tendencia == "AUMENTO" && ul$tendencia == "ESTABLE")
      actual <- paste(sprintf("Entre %d y %d la tasa aumentó %s %% por año en promedio.", pr$desde, pr$hasta, ritmo(pr$VAP)), actual)
  } else if (!is.null(pr) && pr$tendencia %in% c("AUMENTO", "ESTABLE") && ul$desde >= R$ult - 12) {
    pausa <- if (pr$tendencia == "AUMENTO") "de aumento" else "sin cambio estadísticamente significativo"
    titular <- sprintf("La mortalidad infantil volvió a bajar en %s", lugar)
    actual <- sprintf("Entre %d y %d la tasa descendió en promedio %s %% por año, un descenso estadísticamente significativo, después de un período %s (%d–%d).",
                      ul$desde, ul$hasta, ritmo(ul$VAP), pausa, pr$desde, pr$hasta)
  } else {
    con_descenso_previo <- !is.null(pr) && pr$tendencia == "DESCENSO"
    lento <- con_descenso_previo && abs(ul$VAP) < 0.6 * abs(pr$VAP) && ul$desde >= R$ult - 12
    # Un descenso que empezó hace más de 12 años se informa como continuidad, no como novedad.
    titular <- sprintf("La mortalidad infantil %s en %s%s", if (con_descenso_previo || ul$desde < R$ult - 12) "sigue bajando" else "baja",
                       lugar, if (lento) ", aunque más lentamente" else "")
    comp <- if (!con_descenso_previo) ""
      else if (abs(round(abs(ul$VAP), 1) - round(abs(pr$VAP), 1)) <= 0.3)
        sprintf(", a un ritmo similar al de %d–%d (%s %% por año)", pr$desde, pr$hasta, ritmo(pr$VAP))
      else sprintf(", %s que entre %d y %d (%s %% por año)", if (abs(ul$VAP) < abs(pr$VAP)) "más lento" else "más rápido",
                   pr$desde, pr$hasta, ritmo(pr$VAP))
    actual <- sprintf("Entre %d y %d la tasa descendió en promedio %s %% por año, un descenso estadísticamente significativo%s.",
                      ul$desde, ul$hasta, ritmo(ul$VAP), comp)
  }
  if (length(antecedentes)) frase <- paste(antecedentes, collapse = " ")
  historia <- trimws(paste(historia, frase))
  list(titular = titular, actual = actual, historia = historia, frase = frase)
}

reporte_mensajes <- function(R) {
  u <- R$u; u0 <- R$u0; p0 <- R$p0; m <- character(0)
  cmp <- if (round(u$TMI, 1) > round(u0$TMI, 1)) sprintf("mayor que en %d (%s)", R$ult - 1, fnum(u0$TMI))
         else if (round(u$TMI, 1) < round(u0$TMI, 1)) sprintf("menor que en %d (%s)", R$ult - 1, fnum(u0$TMI))
         else sprintf("igual que en %d", R$ult - 1)
  m1 <- sprintf("En %d murieron %s niños y niñas menores de un año en %s: %s por cada 1.000 nacidos vivos, %s.",
                R$ult, fent(u$def_infantiles), R$lugar, fnum(u$TMI), cmp)
  if (u$def_infantiles < 50) m1 <- paste(m1, "Con tan pocas defunciones, la diferencia entre un año y otro puede deberse al azar.")
  h <- .historia_tmi(R)
  m <- c(m, m1, h$actual, h$historia)
  m <- c(m, sprintf("El %d %% de las muertes ocurrió en el primer mes de vida (período neonatal). En su último tramo, %s.",
                    R$pct_neo, .frase_componentes(R)))
  rk <- R$ranking
  if (R$cod == "00") {
    q <- R$cuartiles; c1 <- q$TMI[q$cuartil == "Q1"]; c4 <- q$TMI[q$cuartil == "Q4"]
    m <- c(m, sprintf("Hay grandes desigualdades: la tasa de referencia de %s (%s) supera en %s %% a la de %s (%s), y en las provincias con mayor pobreza estructural la tasa es %s %% más alta que en las de menor pobreza.",
                      rk$jurisdiccion[1], fnum(rk$tasa_referencia[1]),
                      fnum((rk$tasa_referencia[1] / rk$tasa_referencia[nrow(rk)] - 1) * 100, 0),
                      rk$jurisdiccion[nrow(rk)], fnum(rk$tasa_referencia[nrow(rk)]), fnum((c4 / c1 - 1) * 100, 0)))
  } else if (!is.null(R$ref) && nrow(R$ref)) {
    rf <- R$ref[R$ref$indicador == "TMI", ]; pos <- match(R$cod, rk$cod)
    rel <- switch(.relacion_pais(rf, R$nacional_ult), mayor = "más alta que", menor = "más baja que", similar = "similar a")
    lugar <- if (pos == 1) sprintf("Es la más alta de las %d jurisdicciones.", nrow(rk))
             else if (pos == nrow(rk)) sprintf("Es la más baja de las %d jurisdicciones.", nrow(rk))
             else sprintf("Ocupa el puesto %d de %d jurisdicciones, de mayor a menor tasa.", pos, nrow(rk))
    m <- c(m, sprintf("Su tasa de referencia, que representa la situación actual, es %s por 1.000: %s la del total del país (%s). %s",
                      fnum(rf$tasa_referencia), rel, fnum(R$nacional_ult), lugar))
  }
  m
}

reporte_textos <- function(R) {
  u <- R$u; u0 <- R$u0; p0 <- R$p0
  t <- list(mensajes = reporte_mensajes(R))
  t$situacion <- sprintf("En %d, la tasa de mortalidad infantil de %s fue %s por 1.000 nacidos vivos: %s defunciones de menores de un año sobre %s nacidos vivos. La tasa quedó %s.",
                         R$ult, R$lugar, fnum(u$TMI), fent(u$def_infantiles), fent(u$nacidos_vivos),
                         texto_cambio(u$TMI, u0$TMI, R$ult - 1))
  if (u$def_infantiles < 50)
    t$situacion <- paste(t$situacion, "Con tan pocas defunciones, la tasa anual puede variar mucho de un año a otro por azar; la tasa de referencia es más estable.")
  baja <- (1 - u$TMI / p0$TMI) * 100
  t$largo <- if (baja > 0)
    sprintf("Desde %d la tasa bajó %s %%: pasó de %s a %s por 1.000 nacidos vivos.", R$ini, fnum(baja, 0), fnum(p0$TMI), fnum(u$TMI))
  else sprintf("Entre %d y %d la tasa pasó de %s a %s por 1.000 nacidos vivos.", R$ini, R$ult, fnum(p0$TMI), fnum(u$TMI))
  h <- .historia_tmi(R)
  t$titular <- h$titular
  t$tendencia <- paste(c(texto_tendencia(R$tend$TMI, "TMI"), h$frase[nzchar(h$frase)]), collapse = " ")
  t$componentes <- sprintf("El %d %% de las defunciones de menores de un año ocurrió en el período neonatal (primeros 27 días de vida). La tasa neonatal fue %s y la posneonatal, %s por 1.000 nacidos vivos.",
                           R$pct_neo, fnum(u$TMN), fnum(u$TMPN))
  rk <- R$ranking
  q <- R$cuartiles; c1 <- q[q$cuartil == "Q1", ]; c4 <- q[q$cuartil == "Q4", ]
  if (R$cod == "00") {
    t$comparacion <- sprintf("Entre las 24 jurisdicciones, la tasa de referencia de %d va de %s en %s a %s en %s: la más alta supera en %s %% a la más baja.",
                             R$anio_ref, fnum(rk$tasa_referencia[nrow(rk)]), rk$jurisdiccion[nrow(rk)],
                             fnum(rk$tasa_referencia[1]), rk$jurisdiccion[1],
                             fnum((rk$tasa_referencia[1] / rk$tasa_referencia[nrow(rk)] - 1) * 100, 0))
    exceso <- sum((q$TMI - c1$TMI) * q$nv / 1000)
    t$nbi <- sprintf("En %d, las provincias con mayor pobreza estructural (cuartil 4 de NBI) tuvieron una tasa de %s por 1.000, %s %% más alta que las de menor pobreza (cuartil 1: %s). Si todas hubieran tenido la tasa del cuartil 1, habría habido unas %s defunciones menos, el %s %% del total.",
                     max(q$anio), fnum(c4$TMI), fnum((c4$TMI / c1$TMI - 1) * 100, 0), fnum(c1$TMI),
                     fent(round(exceso, -1)), fnum(exceso / sum(q$def) * 100, 0))
  } else {
    rf <- R$ref[R$ref$indicador == "TMI", ]
    pos <- match(R$cod, rk$cod)
    pais <- sprintf("%s por 1.000 en %d", fnum(R$nacional_ult), R$anio_ref)
    relacion <- switch(.relacion_pais(rf, R$nacional_ult),
      mayor = sprintf("Su tasa está por encima de la del total del país (%s), aun considerando el intervalo de confianza.", pais),
      menor = sprintf("Su tasa está por debajo de la del total del país (%s), aun considerando el intervalo de confianza.", pais),
      sprintf("Su tasa no se diferencia claramente de la del total del país (%s): el valor nacional queda dentro del intervalo de confianza.", pais))
    puesto <- if (pos == 1) sprintf("tiene la tasa más alta de las %d jurisdicciones", nrow(rk))
              else if (pos == nrow(rk)) sprintf("tiene la tasa más baja de las %d jurisdicciones", nrow(rk))
              else sprintf("ocupa el puesto %d entre las %d jurisdicciones, ordenadas de mayor a menor tasa", pos, nrow(rk))
    t$referencia <- sprintf("La tasa de referencia es %s por 1.000 nacidos vivos (intervalo de confianza del 95 %%: %s a %s), calculada con el último tramo detectado (%s).",
                            fnum(rf$tasa_referencia), fnum(rf$referencia_ic95_li), fnum(rf$referencia_ic95_ls),
                            paste(rf$inicio_ajuste, rf$fin_ajuste, sep = "–"))
    t$comparacion <- sprintf("Con ese valor, %s %s. %s", R$nombre, puesto, relacion)
    if (!is.na(R$cuartil)) {
      k <- R$cuartil; ck <- q[q$cuartil == k, ]
      grupo <- switch(k, Q1 = "el de menor pobreza", Q4 = "el de mayor pobreza", "un grupo intermedio")
      frente <- switch(k, Q1 = sprintf("frente a %s en las de mayor pobreza", fnum(c4$TMI)),
                       Q4 = sprintf("frente a %s en las de menor pobreza", fnum(c1$TMI)),
                       sprintf("frente a %s en las de menor pobreza y %s en las de mayor pobreza", fnum(c1$TMI), fnum(c4$TMI)))
      t$nbi <- sprintf("%s pertenece al cuartil %s de pobreza estructural (NBI, censo %s), %s. En %d, la tasa de ese grupo de provincias fue %s por 1.000, %s.",
                       R$nombre, substr(k, 2, 2), R$censo_nbi, grupo, max(q$anio), fnum(ck$TMI), frente)
    }
  }
  ca <- R$causas; ca <- ca[ca$causa_cod != "OT", ]
  t$causas <- if (sum(R$causas$defunciones) > 0)
    sprintf("En %d, el %s %% de las defunciones se debió a %s y el %s %% a %s.%s", R$anio_causas,
            fnum(ca$pct[1], 0), CAUSAS[[ca$causa_cod[1]]]$frase, fnum(ca$pct[2], 0), CAUSAS[[ca$causa_cod[2]]]$frase,
            if (sum(R$causas$defunciones) < 50) " Con tan pocas defunciones, los porcentajes varían mucho de un año a otro." else "")
  else "No hay defunciones con causa registrada para ese año."
  t$componentes_tend <- vapply(c("TMN", "TMPN"), function(k) texto_tendencia(R$tend[[k]], k), "")
  t
}

reporte_notas <- function(R) {
  c(
    "Las defunciones y los nacimientos se asignan a la jurisdicción de residencia de la madre.",
    "Tendencia: quiebres recientes ponderados. Busca cambios de ritmo desde el último año hacia atrás, en ventanas de 12 años, y confirma cada corte reciente con las tasas observadas mediante un contraste que tiene en cuenta la búsqueda entre años candidatos. Cada año pesa según la precisión que dan sus defunciones. El período anterior se divide con BIC y dentro de los descensos y los aumentos se identifican pausas de cuatro a ocho años. Al final de una tendencia larga se revisa si se detuvo en los últimos años. La variación anual de cada tramo se estima por regresión log-lineal ponderada sobre las tasas observadas. Los intervalos y los valores p de los tramos dependen de los cortes elegidos.",
    "Tasa de referencia: valor que, según el análisis estadístico de la serie, representa la situación actual de cada jurisdicción. Puede coincidir con el último año o resumir un período reciente.",
    "Causas de defunción: Clasificación Internacional de Enfermedades, 10.ª revisión (CIE-10), en siete grandes grupos.",
    sprintf("Fuentes: Dirección de Estadísticas e Información de Salud (DEIS), Ministerio de Salud de la Nación, %d–%d. Cuartiles de pobreza estructural: INDEC, censo %s.", R$ini, R$ult, R$censo_nbi),
    reporte_cita(R)
  )
}
reporte_cita <- function(R) {
  sprintf("Cita sugerida: Observatorio de Mortalidad Infantil. Mortalidad infantil en %s: situación y tendencia. Cátedra de Epidemiología y Salud Pública, Facultad de Bioquímica y Ciencias Biológicas, Universidad Nacional del Litoral; %s.",
          R$nombre, format(Sys.Date(), "%Y"))
}

.cifras_reporte <- function(R) {
  u <- R$u; u0 <- R$u0
  if (R$cod == "00") {
    list(list("MORTALIDAD INFANTIL", fnum(u$TMI), "por 1.000 nacidos vivos", texto_cambio_corto(u$TMI, u0$TMI, R$ult - 1), COL$azul),
         list("MORTALIDAD NEONATAL", fnum(u$TMN), "primeros 27 días de vida", texto_cambio_corto(u$TMN, u0$TMN, R$ult - 1), COL$naranja),
         list("MORTALIDAD POSNEONATAL", fnum(u$TMPN), "de 28 días a 11 meses", texto_cambio_corto(u$TMPN, u0$TMPN, R$ult - 1), COL$aqua),
         list("DEFUNCIONES", fent(u$def_infantiles), sprintf("sobre %s nacidos vivos", fent(u$nacidos_vivos)),
              texto_cambio_corto(u$def_infantiles, u0$def_infantiles, R$ult - 1, 0), REP$pizarra))
  } else {
    rf <- R$ref[R$ref$indicador == "TMI", ]
    list(list("TASA REGISTRADA", fnum(u$TMI), sprintf("por 1.000 nacidos vivos en %d", R$ult), texto_cambio_corto(u$TMI, u0$TMI, R$ult - 1), COL$azul),
         list("TASA DE REFERENCIA", fnum(rf$tasa_referencia), "situación actual, por 1.000",
              sprintf("IC 95 %%: %s a %s", fnum(rf$referencia_ic95_li), fnum(rf$referencia_ic95_ls)), REP$petroleo),
         list("NEONATAL / POSNEONATAL", sprintf("%s / %s", fnum(u$TMN), fnum(u$TMPN)), "por 1.000 nacidos vivos", NULL, COL$naranja),
         list("DEFUNCIONES", fent(u$def_infantiles), sprintf("sobre %s nacidos vivos", fent(u$nacidos_vivos)),
              texto_cambio_corto(u$def_infantiles, u0$def_infantiles, R$ult - 1, 0), REP$pizarra))
  }
}

# ---- gráficos (gráficos base de R, sirven para PDF y para imágenes) ------------------
.txt_dispositivo <- function(x) {
  if (identical(names(grDevices::dev.cur()), "pdf")) .pdf_txt(x) else x
}
rep_par <- function(mar = c(2.4, 3.4, 2.2, 0.8), cex = 1) {
  graphics::par(mar = mar, mgp = c(2, 0.45, 0), tcl = -0.2, las = 1, cex = cex, bty = "n",
                col.axis = REP$tinta2, col.lab = REP$tinta2, fg = REP$linea, xpd = FALSE)
}
rep_ejes <- function(xlim, ylim, ylab = NULL) {
  yt <- pretty(ylim, 5); yt <- yt[yt >= ylim[1] & yt <= ylim[2]]
  graphics::abline(h = yt, col = "#e8ecef", lwd = 0.8)
  graphics::axis(2, at = yt, labels = fnum(yt, if (all(yt == round(yt))) 0 else 1), lwd = 0, cex.axis = 0.78)
  xt <- pretty(xlim, 8); xt <- xt[xt >= xlim[1] & xt <= xlim[2]]
  graphics::axis(1, at = xt, labels = xt, lwd = 0, lwd.ticks = 0.8, col.ticks = REP$linea, cex.axis = 0.78)
  graphics::segments(xlim[1], ylim[1], xlim[2], ylim[1], col = "#b9c2c9", lwd = 0.9)
  if (!is.null(ylab)) graphics::mtext(ylab, side = 2, line = 2.3, las = 0, cex = 0.72, col = REP$tinta2)
}
rep_leyenda <- function(etq, cols, lwd = 2.4, lty = 1, pch = NA) {
  graphics::legend("bottomleft", legend = .txt_dispositivo(etq), col = cols, lwd = lwd, lty = lty, pch = pch, bty = "n",
                   cex = 0.78, text.col = REP$tinta2, seg.len = 1.6, inset = c(0, 1), horiz = TRUE, xpd = NA,
                   x.intersp = 0.6, text.width = NA)
}

rg_evolucion <- function(R) {
  s <- R$s; rep_par()
  ylim <- c(0, max(s$TMI, na.rm = TRUE) * 1.06); xlim <- range(s$anio)
  graphics::plot.new(); graphics::plot.window(xlim, ylim, xaxs = "i", yaxs = "i")
  rep_ejes(xlim, ylim, "Por 1.000 nacidos vivos")
  for (k in c("TMPN", "TMN", "TMI")) graphics::lines(s$anio, s[[k]], col = COL_INDICADOR[[k]], lwd = if (k == "TMI") 2.6 else 1.9)
  rep_leyenda(c("Infantil", "Neonatal", "Posneonatal"), COL_INDICADOR[c("TMI", "TMN", "TMPN")])
}

rg_tendencia <- function(R, ind = "TMI") {
  r <- R$tend[[ind]]; s <- R$s; rep_par()
  y <- s[[ind]]; xlim <- c(min(s$anio) - 0.5, max(s$anio) + 0.5)
  tr <- r$tramos
  clase <- .clase_vista(tr)
  lineas <- .lineas_tendencia(r)
  ylim <- c(0, max(y, lineas$ajustado, na.rm = TRUE) * 1.08)
  graphics::plot.new(); graphics::plot.window(xlim, ylim, xaxs = "i", yaxs = "i")
  if (nrow(tr)) {
    limites <- .limites_bandas(r)
    graphics::rect(limites$desde, ylim[1], limites$hasta, ylim[2], border = NA, col = .fondo_tramo(clase))
  }
  quiebres <- r$quiebres - if (isTRUE(r$ajuste_por_tramo)) 0.5 else 0
  for (q in quiebres) graphics::abline(v = q, col = COL$eje, lwd = 1)
  rep_ejes(range(s$anio), ylim, "Por 1.000 nacidos vivos")
  graphics::lines(s$anio, y, col = COLOR_LINEA_OBSERVADA, lwd = 1)
  for (k in seq_len(nrow(tr))) {
    l <- lineas[lineas$tramo == k, ]
    if (!NROW(l)) next
    graphics::lines(l$anio, l$ajustado, col = .color_tramo(clase[k]), lwd = 2.8)
  }
  graphics::points(s$anio, y, pch = 16, cex = 0.55, col = "#59656e")
  presentes <- intersect(c("DESCENSO", "ESTABLE", "DETENIDO", "AUMENTO"), clase)
  rep_leyenda(c(.etq_tend[presentes], "Valores observados"), c(.color_tramo(presentes), "#59656e"),
              lwd = c(rep(2.6, length(presentes)), 1),
              pch = c(rep(NA, length(presentes)), 16))
}

rg_causas <- function(R) {
  ca <- R$causas; ca <- ca[order(ca$causa_cod != "OT", ca$pct), ]
  rep_par(mar = c(1.2, 12.5, 0.4, 3.6))
  n <- nrow(ca); xlim <- c(0, max(ca$pct, 1) * 1.08)
  graphics::plot.new(); graphics::plot.window(xlim, c(0.4, n + 0.6), xaxs = "i", yaxs = "i")
  graphics::rect(0, seq_len(n) - 0.32, ca$pct, seq_len(n) + 0.32, col = COL_CAUSA[ca$causa_cod], border = NA)
  etq <- vapply(ca$causa_cod, function(k) CAUSAS[[k]]$corto, "")
  graphics::mtext(.txt_dispositivo(etq), side = 2, at = seq_len(n), line = 0.4, las = 1, adj = 1, cex = 0.74, col = REP$tinta)
  graphics::par(xpd = NA)
  graphics::text(ca$pct, seq_len(n), sprintf(" %s %% (%s)", fnum(ca$pct, 0), fent(ca$defunciones)), adj = 0, cex = 0.72, col = REP$tinta2)
  graphics::par(xpd = FALSE)
}

rg_ranking <- function(R) {
  rk <- R$ranking; rk <- rk[order(rk$tasa_referencia), ]; n <- nrow(rk)
  rep_par(mar = c(2.2, 8.6, 1.4, 2.8))
  xlim <- c(0, max(rk$tasa_referencia, R$nacional_ult) * 1.12)
  graphics::plot.new(); graphics::plot.window(xlim, c(0.4, n + 0.6), xaxs = "i", yaxs = "i")
  xt <- pretty(xlim, 5); xt <- xt[xt <= xlim[2]]
  graphics::abline(v = xt, col = "#e8ecef", lwd = 0.8)
  graphics::axis(1, at = xt, labels = fnum(xt, 0), lwd = 0, cex.axis = 0.72)
  sel <- rk$cod == R$cod
  cols <- if (any(sel)) ifelse(sel, COL$azul, "#c9d6e3") else rep(COL$azul, n)
  graphics::rect(0, seq_len(n) - 0.34, rk$tasa_referencia, seq_len(n) + 0.34, col = cols, border = NA)
  graphics::mtext(.txt_dispositivo(rk$jurisdiccion), side = 2, at = seq_len(n), line = 0.3, las = 1, adj = 1, cex = 0.68,
                  col = ifelse(sel, REP$tinta, REP$tinta2), font = ifelse(sel, 2, 1))
  graphics::par(xpd = NA)
  graphics::text(rk$tasa_referencia, seq_len(n), paste0(" ", fnum(rk$tasa_referencia)), adj = 0, cex = 0.62,
                 col = REP$tinta2, font = ifelse(sel, 2, 1))
  graphics::segments(R$nacional_ult, 0.4, R$nacional_ult, n + 0.6, col = REP$tinta, lwd = 1.4)
  graphics::text(R$nacional_ult, n + 0.9, sprintf("Argentina %s", fnum(R$nacional_ult)), cex = 0.64, col = REP$tinta, font = 2)
  graphics::par(xpd = FALSE)
}

rg_cuartiles <- function(R) {
  q <- R$cuart_serie; rep_par()
  xlim <- range(q$anio); ylim <- c(0, max(q$TMI, na.rm = TRUE) * 1.08)
  graphics::plot.new(); graphics::plot.window(xlim, ylim, xaxs = "i", yaxs = "i")
  rep_ejes(xlim, ylim, "Por 1.000 nacidos vivos")
  for (k in names(REP_CUARTIL_COL)) {
    s <- q[q$cuartil == k, ]; s <- s[order(s$anio), ]
    graphics::lines(s$anio, s$TMI, col = REP_CUARTIL_COL[[k]], lwd = if (identical(k, R$cuartil)) 3.2 else 2.2)
  }
  rep_leyenda(c("C1 (menor NBI)", "C2", "C3", "C4 (mayor NBI)"), REP_CUARTIL_COL)
}

rg_tabla <- function(df, anchos, alinear = NULL, cex = 0.78, resaltar_ultima = FALSE) {
  graphics::par(mar = c(0, 0, 0, 0), xpd = NA)
  n <- nrow(df); m <- ncol(df)
  graphics::plot.new(); graphics::plot.window(c(0, 1), c(n + 1, 0), xaxs = "i", yaxs = "i")
  x <- c(0, cumsum(anchos) / sum(anchos))
  if (is.null(alinear)) alinear <- c(0, rep(0, m - 1))
  if (resaltar_ultima) graphics::rect(0, n, 1, n + 1, col = "#eef3f6", border = NA)
  for (j in seq_len(m)) {
    xx <- if (alinear[j] == 0) x[j] + 0.012 else x[j + 1] - 0.012
    graphics::text(xx, 0.5, .txt_dispositivo(toupper(names(df)[j])), adj = c(alinear[j], 0.5), cex = cex * 0.82, font = 2, col = REP$tinta2)
    graphics::text(rep(xx, n), seq_len(n) + 0.5, .txt_dispositivo(df[[j]]), adj = c(alinear[j], 0.5), cex = cex, col = REP$tinta)
  }
  graphics::segments(0, 1, 1, 1, col = REP$verde, lwd = 1.6)
  if (n > 1) graphics::segments(0, 2:n, 1, 2:n, col = "#e3e8ec", lwd = 0.8)
  graphics::segments(0, n + 1, 1, n + 1, col = "#c9d2d9", lwd = 0.8)
}

tabla_tramos_reporte <- function(r) {
  tr <- r$tramos
  data.frame(`Período` = sprintf("%d–%d", tr$desde, tr$hasta),
             `Variación anual` = sprintf("%s %%", fsig(tr$VAP)),
             `IC 95 %` = sprintf("%s a %s", fsig(tr$LI), fsig(tr$LS)),
             Tendencia = .etq_tend[.clase_vista(tr)], check.names = FALSE)
}
tabla_componentes_reporte <- function(R) {
  filas <- lapply(c("TMI", "TMN", "TMPN"), function(k) {
    tr <- R$tend[[k]]$tramos; ul <- tr[nrow(tr), ]
    data.frame(Indicador = c(TMI = "Infantil", TMN = "Neonatal", TMPN = "Posneonatal")[[k]],
               `Tasa` = fnum(R$u[[k]]), `Último tramo` = sprintf("%d–%d", ul$desde, ul$hasta),
               `Variación anual` = sprintf("%s %%", fsig(ul$VAP)), Tendencia = .etq_tend[[tail(.clase_vista(tr), 1L)]],
               check.names = FALSE)
  })
  do.call(rbind, filas)
}

# ---- PDF: utilidades de dibujo (coordenadas en mm, eje y hacia abajo) -------------------
.pdf_txt <- function(x) {
  x <- gsub("−", "-", x, fixed = TRUE)
  x <- gsub("[↑↓≈→]", "", x)
  x
}
.pdf_pagina <- function() {
  graphics::par(mar = c(0, 0, 0, 0), fig = c(0, 1, 0, 1), xpd = NA)
  graphics::plot.new(); graphics::plot.window(c(0, 210), c(297, 0), xaxs = "i", yaxs = "i")
}
.pdf_volver <- function() {
  graphics::par(fig = c(0, 1, 0, 1), mar = c(0, 0, 0, 0), new = TRUE, xpd = NA)
  graphics::plot.new(); graphics::plot.window(c(0, 210), c(297, 0), xaxs = "i", yaxs = "i")
}
.pdf_region <- function(x, y, w, h, dibujar) {
  graphics::par(fig = c(x / 210, (x + w) / 210, 1 - (y + h) / 297, 1 - y / 297), new = TRUE)
  dibujar()
  .pdf_volver()
}
.pdf_lineas <- function(txt, ancho, cex, font = 1) {
  palabras <- strsplit(.pdf_txt(txt), " ", fixed = TRUE)[[1]]
  lineas <- character(0); actual <- ""
  for (w in palabras) {
    prueba <- if (nzchar(actual)) paste(actual, w) else w
    if (nzchar(actual) && graphics::strwidth(prueba, cex = cex, font = font) > ancho) {
      lineas <- c(lineas, actual); actual <- w
    } else actual <- prueba
  }
  c(lineas, actual)
}
.pdf_interlinea <- function(cex, interlinea = 1.42) 12 * cex * interlinea * 25.4 / 72
.pdf_parrafo <- function(txt, x, y, ancho, cex = 0.82, col = REP$tinta, font = 1, interlinea = 1.42) {
  l <- .pdf_lineas(txt, ancho, cex, font)
  alto <- .pdf_interlinea(cex, interlinea)
  for (i in seq_along(l)) graphics::text(x, y + (i - 1) * alto, l[i], adj = c(0, 1), cex = cex, col = col, font = font)
  y + length(l) * alto
}
.pdf_alto <- function(txt, ancho, cex = 0.82, font = 1, interlinea = 1.42) {
  length(.pdf_lineas(txt, ancho, cex, font)) * .pdf_interlinea(cex, interlinea)
}
# Logo de la FBCB: la versión blanca (para fondos oscuros) se obtiene de la oscura conservando la transparencia.
.rep_logo_png <- function(pieza, oscuro = TRUE) {
  f <- file.path(REP_LOGOS, sprintf("fbcb_%s_oscura.png", pieza))
  if (oscuro) return(f)
  destino <- file.path(tempdir(), sprintf("fbcb_%s_blanca.png", pieza))
  if (!file.exists(destino)) {
    a <- png::readPNG(f)
    if (dim(a)[3] == 2) a <- array(c(rep(1, 3 * length(a[, , 1])), a[, , 2]), c(dim(a)[1:2], 4))
    else a[, , 1:3] <- 1
    png::writePNG(a, destino)
  }
  destino
}
.pdf_logo <- function(x, y, alto, oscuro = TRUE) {
  m <- png::readPNG(.rep_logo_png("marca", oscuro))
  d <- png::readPNG(.rep_logo_png("denominacion", oscuro))
  graphics::rasterImage(m, x, y + alto, x + alto, y)
  ad <- alto * 0.43; wd <- ad * ncol(d) / nrow(d)
  graphics::rasterImage(d, x + alto * 1.12, y + alto / 2 + ad / 2, x + alto * 1.12 + wd, y + alto / 2 - ad / 2)
}
.pdf_titulo_seccion <- function(txt, y) {
  graphics::text(18, y, .pdf_txt(txt), adj = c(0, 1), cex = 1.08, font = 2, col = REP$petroleo)
  graphics::segments(18, y + 6.2, 30, y + 6.2, col = REP$verde, lwd = 2.2)
  y + 10
}
.pdf_pie <- function(pag, total) {
  graphics::segments(18, 282, 192, 282, col = REP$linea, lwd = 0.8)
  l <- .pdf_lineas(REP_FUENTE, 150, 0.6)
  for (i in seq_along(l)) graphics::text(18, 284 + (i - 1) * 3.4, l[i], adj = c(0, 1), cex = 0.6, col = REP$tenue)
  graphics::text(192, 284, if (is.na(total)) as.character(pag) else sprintf("%d / %d", pag, total), adj = c(1, 1), cex = 0.6, col = REP$tenue)
}
.pdf_cifra <- function(x, y, w, h, etiqueta, valor, detalle, cambio = NULL, color = REP$petroleo) {
  graphics::rect(x, y, x + w, y + h, col = "white", border = REP$linea, lwd = 0.8)
  graphics::rect(x, y, x + w, y + 1.2, col = color, border = NA)
  graphics::text(x + 3.5, y + 5, .pdf_txt(etiqueta), adj = c(0, 1), cex = 0.58, col = REP$tinta2, font = 2)
  graphics::text(x + 3.5, y + 10, .pdf_txt(valor), adj = c(0, 1), cex = 1.75, col = REP$petroleo, font = 2)
  graphics::text(x + 3.5, y + 19.5, .pdf_txt(detalle), adj = c(0, 1), cex = 0.6, col = REP$tinta2)
  if (!is.null(cambio)) graphics::text(x + 3.5, y + 23.6, .pdf_txt(cambio), adj = c(0, 1), cex = 0.6, col = REP$tinta2, font = 2)
}
.pdf_encabezado <- function(R, tipo) {
  graphics::rect(0, 0, 210, 44, col = REP$petroleo, border = NA)
  graphics::rect(0, 44, 210, 45.4, col = REP$lima, border = NA)
  .pdf_logo(18, 9, 11, oscuro = FALSE)
  graphics::text(18, 26, .pdf_txt(sprintf("Mortalidad infantil en %s", R$nombre)), adj = c(0, 1), cex = 1.75, font = 2, col = "white")
  graphics::text(18, 35.5, .pdf_txt(sprintf("%s · Situación %d y tendencia %d–%d · Observatorio de Mortalidad Infantil",
                                            REP_TIPO[[tipo]], R$ult, R$ini, R$ult)),
                 adj = c(0, 1), cex = 0.8, col = "#d7e6ec")
  graphics::text(192, 11.5, fecha_larga(), adj = c(1, 1), cex = 0.66, col = "#d7e6ec")
}

# ---- PDF: composición con saltos de página automáticos ----------------------------------
.doc <- function(total = NA) { D <- new.env(); D$y <- 53; D$pag <- 1; D$total <- total; D }
.doc_salto <- function(D) {
  .pdf_pie(D$pag, D$total)
  graphics::plot.new(); .pdf_volver()
  D$pag <- D$pag + 1; D$y <- 18
}
.doc_lugar <- function(D, alto) if (D$y + alto > 277) .doc_salto(D)
.doc_cerrar <- function(D) .pdf_pie(D$pag, D$total)
.doc_titulo <- function(D, txt, siguiente = 30) {
  .doc_lugar(D, 12 + siguiente)
  if (D$y > 20) D$y <- D$y + 3
  D$y <- .pdf_titulo_seccion(txt, D$y)
}
.doc_subtitulo <- function(D, txt, siguiente = 12) {
  .doc_lugar(D, 6 + siguiente)
  graphics::text(18, D$y, .pdf_txt(txt), adj = c(0, 1), cex = 0.86, font = 2, col = REP$tinta)
  D$y <- D$y + 5.6
}
.doc_parrafo <- function(D, txt, cex = 0.82, col = REP$tinta, sep = 2.2) {
  if (is.null(txt) || !length(txt) || !nzchar(txt)) return(invisible())
  .doc_lugar(D, .pdf_alto(txt, 174, cex))
  D$y <- .pdf_parrafo(txt, 18, D$y, 174, cex, col) + sep
}
.doc_figura <- function(D, alto, dibujar, pie = NULL) {
  h_pie <- if (is.null(pie)) 0 else .pdf_alto(pie, 174, 0.68) + 2
  .doc_lugar(D, alto + 2 + h_pie)
  .pdf_region(14, D$y, 182, alto, dibujar)
  D$y <- D$y + alto + 2
  if (!is.null(pie)) D$y <- .pdf_parrafo(pie, 18, D$y, 174, 0.68, REP$tinta2) + 2.2
}
# Reserva lugar para un bloque (subtítulo, texto y figura) para que no quede partido entre páginas
.doc_bloque <- function(D, textos, alto_figura, cex = 0.82) {
  .doc_lugar(D, 8 + sum(vapply(textos, function(t) .pdf_alto(t, 174, cex) + 2.2, 0)) + alto_figura + 2)
}
.doc_tabla <- function(D, df, anchos, alinear) {
  h <- 6.2 * (nrow(df) + 1)
  .doc_lugar(D, h + 2)
  .pdf_region(18, D$y, 174, h, function() rg_tabla(df, anchos, alinear))
  D$y <- D$y + h + 4
}
.doc_cifras <- function(D, cif) {
  .doc_lugar(D, 29)
  w <- (174 - 3 * 4) / 4
  for (i in seq_along(cif)) {
    cc <- cif[[i]]
    .pdf_cifra(18 + (i - 1) * (w + 4), D$y, w, 27, cc[[1]], cc[[2]], cc[[3]], cc[[4]], cc[[5]])
  }
  D$y <- D$y + 33
}
# Recuadro con fondo suave, barra lateral y título; los ítems van como párrafos o con viñetas.
.doc_recuadro <- function(D, titulo, items, vinetas = FALSE, cex = 0.8, fondo = REP$recuadro, barra = REP$petroleo,
                          destacado = NULL, cex_destacado = 1.05) {
  items <- items[nzchar(items)]
  ancho <- if (vinetas) 174 - 14 else 174 - 10
  lh <- .pdf_interlinea(cex)
  altos <- vapply(items, function(t) .pdf_alto(t, ancho, cex), 0)
  h_dest <- if (length(destacado) && nzchar(destacado)) .pdf_alto(destacado, 164, cex_destacado, font = 2, interlinea = 1.3) + 3.2 else 0
  h <- 5 + 7 + h_dest + sum(altos) + 1.8 * (length(items) - 1) + 4.5
  .doc_lugar(D, h)
  y0 <- D$y
  graphics::rect(18, y0, 192, y0 + h, col = fondo, border = NA)
  graphics::rect(18, y0, 19.3, y0 + h, col = barra, border = NA)
  graphics::text(23.5, y0 + 5, .pdf_txt(titulo), adj = c(0, 1), cex = 0.92, font = 2, col = REP$petroleo)
  y <- y0 + 12
  if (h_dest > 0) {
    .pdf_parrafo(destacado, 23.5, y - 0.6, 164, cex_destacado, REP$tinta, font = 2, interlinea = 1.3)
    y <- y + h_dest
  }
  for (i in seq_along(items)) {
    if (vinetas) {
      graphics::rect(24, y + lh * 0.32 - 0.8, 25.6, y + lh * 0.32 + 0.8, col = REP$verde, border = NA)
      .pdf_parrafo(items[i], 28.5, y, ancho, cex)
    } else .pdf_parrafo(items[i], 23.5, y, ancho, cex)
    y <- y + altos[i] + 1.8
  }
  D$y <- y0 + h + 4
}
.doc_glosario <- function(D, cex = 0.76) {
  for (k in names(GLOSARIO)) {
    h <- 4.4 + .pdf_alto(GLOSARIO[[k]], 174, cex)
    .doc_lugar(D, h)
    graphics::text(18, D$y, .pdf_txt(k), adj = c(0, 1), cex = cex + 0.02, font = 2, col = REP$tinta)
    D$y <- .pdf_parrafo(GLOSARIO[[k]], 18, D$y + 4.2, 174, cex, REP$tinta2) + 1.6
  }
}

.pdf_breve <- function(R, T, D) {
  .pdf_encabezado(R, "breve")
  .doc_recuadro(D, "Mensajes clave", T$mensajes, vinetas = TRUE, cex = 0.82, destacado = T$titular)
  .doc_cifras(D, .cifras_reporte(R))
  # el gráfico ocupa el espacio que queda en la primera página (entre 58 y 78 mm), para que el reporte tenga dos páginas
  h_pie <- .pdf_alto(EXPLICA$grafico, 174, 0.68) + 2
  libre <- 277 - D$y - 16 - 2 - h_pie
  alto <- if (libre >= 58) min(78, libre) else 78
  .doc_titulo(D, sprintf("Tendencia de la mortalidad infantil, %d–%d", R$ini, R$ult), alto + 2 + h_pie)
  .doc_figura(D, alto, function() rg_tendencia(R, "TMI"), pie = EXPLICA$grafico)
  .doc_recuadro(D, "¿Qué es la mortalidad infantil y por qué importa?",
                c(EXPLICA$que_es[1], EXPLICA$importa[1], EXPLICA$importa[2]), cex = 0.78)
  .doc_recuadro(D, "¿Por qué mirar la tendencia y no solo el último año?",
                c(EXPLICA$azar, EXPLICA$significancia, EXPLICA$referencia), cex = 0.78)
  txt <- if (R$cod == "00") c(T$comparacion, T$nbi) else c(T$referencia, T$comparacion)
  .doc_bloque(D, txt, 86)
  .doc_titulo(D, if (R$cod == "00") "Desigualdad entre provincias" else "Comparación con las demás jurisdicciones", 0)
  for (t in txt) .doc_parrafo(D, t)
  .doc_figura(D, 86, function() rg_ranking(R))
  .doc_parrafo(D, reporte_cita(R), cex = 0.62, col = REP$tinta2)
  .doc_cerrar(D)
}

.pdf_extendido <- function(R, T, D) {
  .pdf_encabezado(R, "extendido")
  .doc_recuadro(D, "Mensajes clave", T$mensajes, vinetas = TRUE, cex = 0.82, destacado = T$titular)
  .doc_titulo(D, sprintf("La situación en %d", R$ult), 35)
  .doc_cifras(D, .cifras_reporte(R))
  for (txt in Filter(Negate(is.null), list(T$situacion, T$largo, T$referencia, T$comparacion))) .doc_parrafo(D, txt)

  .doc_titulo(D, "Qué es la mortalidad infantil y por qué importa", 40)
  for (txt in EXPLICA$que_es) .doc_parrafo(D, txt)
  .doc_subtitulo(D, "Sus dos componentes")
  for (txt in EXPLICA$componentes) .doc_parrafo(D, txt)
  .doc_subtitulo(D, "Por qué lo esperable es que siga bajando")
  for (txt in EXPLICA$importa) .doc_parrafo(D, txt)

  .doc_titulo(D, sprintf("Evolución %d–%d", R$ini, R$ult), 82)
  .doc_figura(D, 80, function() rg_evolucion(R))
  .doc_parrafo(D, T$componentes)

  .doc_bloque(D, c(T$tendencia, EXPLICA$grafico), 78)
  .doc_titulo(D, "Tendencia de la mortalidad infantil", 0)
  .doc_parrafo(D, T$tendencia)
  .doc_figura(D, 78, function() rg_tendencia(R, "TMI"), pie = EXPLICA$grafico)
  .doc_subtitulo(D, "Tramos identificados", 6.2 * (nrow(R$tend$TMI$tramos) + 1))
  .doc_tabla(D, tabla_tramos_reporte(R$tend$TMI), c(1.1, 1.1, 1.4, 1.7), c(0, 1, 1, 0))
  .doc_recuadro(D, "Cómo leer la tendencia", unname(EXPLICA$lectura), vinetas = TRUE, cex = 0.76)
  .doc_recuadro(D, "Por qué hace falta un análisis estadístico",
                c(EXPLICA$azar, EXPLICA$tramos, EXPLICA$significancia), cex = 0.78)

  .doc_titulo(D, "Tendencia de cada componente", 30)
  .doc_tabla(D, tabla_componentes_reporte(R), c(1.2, 0.7, 1.1, 1.1, 1.7), c(0, 1, 1, 1, 0))
  for (txt in T$componentes_tend) .doc_parrafo(D, txt, cex = 0.78)

  .doc_titulo(D, sprintf("Causas de defunción, %d", R$anio_causas), 55)
  .doc_parrafo(D, T$causas)
  .doc_figura(D, 50, function() rg_causas(R))

  if (R$cod == "00") {
    .doc_bloque(D, c(EXPLICA$desigualdad, T$comparacion), 90)
    .doc_titulo(D, "Desigualdad", 0)
    .doc_parrafo(D, EXPLICA$desigualdad)
    .doc_subtitulo(D, sprintf("Entre provincias: tasa de referencia, %d", R$anio_ref), 0)
    .doc_parrafo(D, T$comparacion)
    .doc_figura(D, 90, function() rg_ranking(R))
  } else {
    .doc_bloque(D, c(EXPLICA$referencia, T$comparacion), 90)
    .doc_titulo(D, "Comparación con las demás jurisdicciones", 0)
    .doc_parrafo(D, EXPLICA$referencia)
    .doc_parrafo(D, T$comparacion)
    .doc_figura(D, 90, function() rg_ranking(R))
  }
  if (!is.null(T$nbi)) {
    .doc_bloque(D, T$nbi, 74)
    .doc_subtitulo(D, "Según la pobreza estructural", 0)
    .doc_parrafo(D, T$nbi)
    .doc_figura(D, 74, function() rg_cuartiles(R))
  }

  .doc_titulo(D, "Glosario", 20)
  .doc_glosario(D)
  .doc_titulo(D, "Notas metodológicas y fuentes", 20)
  for (n in reporte_notas(R)) .doc_parrafo(D, n, cex = 0.7, col = REP$tinta2, sep = 1.4)
  .doc_cerrar(D)
}

reporte_pdf <- function(archivo, R, tipo = c("breve", "extendido")) {
  tipo <- match.arg(tipo)
  T <- reporte_textos(R)
  componer <- if (tipo == "breve") .pdf_breve else .pdf_extendido
  abrir <- function(f) grDevices::pdf(f, width = 210 / 25.4, height = 297 / 25.4, family = "Helvetica", encoding = "WinAnsi",
                                       title = sprintf("Mortalidad infantil en %s", R$nombre), pointsize = 12)
  # primera pasada sin archivo para contar las páginas
  abrir(NULL); .pdf_pagina(); D <- .doc(); componer(R, T, D); grDevices::dev.off()
  abrir(archivo); on.exit(grDevices::dev.off(), add = TRUE)
  .pdf_pagina(); componer(R, T, .doc(total = D$pag))
  invisible(archivo)
}

# ---- PowerPoint ------------------------------------------------------------------------
.ppt_img <- function(dibujar, ancho, alto, res = 200) {
  f <- tempfile(fileext = ".png")
  ragg::agg_png(f, width = round(ancho * res), height = round(alto * res), res = res, background = "white", scaling = 1.15)
  tryCatch(dibujar(), finally = grDevices::dev.off())
  f
}
.ppt_figura <- function(x, dibujar, izq, arriba, ancho, alto) {
  img <- .ppt_img(dibujar, ancho, alto)
  officer::ph_with(x, officer::external_img(img, ancho, alto),
                   location = officer::ph_location(left = izq, top = arriba, width = ancho, height = alto))
}
.ppt_texto <- function(txt, tam = 14, col = REP$tinta, negrita = FALSE, alinear = "left", fuente = "Calibri", espacio = 4) {
  officer::fpar(officer::ftext(txt, officer::fp_text(font.size = tam, color = col, bold = negrita, font.family = fuente)),
                fp_p = officer::fp_par(text.align = alinear, padding.bottom = espacio))
}
.ppt_vacio <- function() officer::fpar(officer::ftext(" ", officer::fp_text(font.size = 1)))
.ppt_caja <- function(x, valor, izq, arriba, ancho, alto, fondo = NULL, borde = NULL) {
  if (identical(valor, "")) valor <- .ppt_vacio()
  loc <- officer::ph_location(left = izq, top = arriba, width = ancho, height = alto, bg = fondo,
                              ln = if (!is.null(borde)) officer::sp_line(color = borde, lwd = 0.75) else NULL)
  officer::ph_with(x, valor, location = loc)
}
.ppt_logo <- function(x, izq, arriba, alto, oscuro = TRUE) {
  m <- .rep_logo_png("marca", oscuro)
  d <- .rep_logo_png("denominacion", oscuro)
  x <- officer::ph_with(x, officer::external_img(m, alto, alto), location = officer::ph_location(left = izq, top = arriba, width = alto, height = alto))
  ad <- alto * 0.43; dim_d <- dim(png::readPNG(d)); wd <- ad * dim_d[2] / dim_d[1]
  officer::ph_with(x, officer::external_img(d, wd, ad),
                   location = officer::ph_location(left = izq + alto * 1.12, top = arriba + alto / 2 - ad / 2, width = wd, height = ad))
}
.ppt_diapo <- function(x, titulo, n) {
  x <- officer::add_slide(x, layout = "Blank", master = "Office Theme")
  x <- .ppt_caja(x, "", 0, 0, 13.333, 0.12, fondo = REP$petroleo)
  x <- .ppt_caja(x, .ppt_texto(titulo, 26, REP$petroleo, TRUE), 0.6, 0.35, 9.3, 0.75)
  x <- .ppt_caja(x, "", 0.65, 1.1, 0.7, 0.05, fondo = REP$verde)
  x <- .ppt_logo(x, 10.05, 0.4, 0.55, oscuro = TRUE)
  x <- .ppt_caja(x, "", 0.6, 6.95, 12.13, 0.01, fondo = REP$linea)
  x <- .ppt_caja(x, .ppt_texto(REP_FUENTE, 9, REP$tenue), 0.6, 7.0, 11.2, 0.35)
  .ppt_caja(x, .ppt_texto(as.character(n), 9, REP$tenue, alinear = "right"), 12.0, 7.0, 0.73, 0.35)
}
.ppt_parrafos <- function(textos, tam = 14, col = REP$tinta, espacio = 8) {
  do.call(officer::block_list, lapply(textos, function(t) .ppt_texto(t, tam, col, espacio = espacio)))
}
.ppt_vinetas <- function(textos, tam = 16, col = REP$tinta, espacio = 10) {
  do.call(officer::block_list, lapply(textos, function(t)
    officer::fpar(officer::ftext("■  ", officer::fp_text(font.size = tam * 0.6, color = REP$verde, font.family = "Calibri")),
                  officer::ftext(t, officer::fp_text(font.size = tam, color = col, font.family = "Calibri")),
                  fp_p = officer::fp_par(padding.bottom = espacio))))
}
# Recuadro con fondo suave, barra lateral, título y párrafos
.ppt_recuadro <- function(x, titulo, textos, izq, arriba, ancho, alto, tam = 13) {
  x <- .ppt_caja(x, "", izq, arriba, ancho, alto, fondo = REP$recuadro)
  x <- .ppt_caja(x, "", izq, arriba, 0.06, alto, fondo = REP$petroleo)
  bl <- do.call(officer::block_list, c(list(.ppt_texto(titulo, tam + 3, REP$petroleo, TRUE, espacio = 6)),
                                       lapply(textos, function(t) .ppt_texto(t, tam, REP$tinta, espacio = 6))))
  .ppt_caja(x, bl, izq + 0.2, arriba + 0.12, ancho - 0.32, alto - 0.2)
}
.ppt_cifra <- function(x, izq, arriba, ancho, etiqueta, valor, detalle, cambio, color) {
  x <- .ppt_caja(x, "", izq, arriba, ancho, 1.75, fondo = "#FFFFFF", borde = REP$linea)
  x <- .ppt_caja(x, "", izq, arriba, ancho, 0.07, fondo = color)
  bl <- officer::block_list(.ppt_texto(etiqueta, 11, REP$tinta2, TRUE, espacio = 2),
                            .ppt_texto(valor, 30, REP$petroleo, TRUE, espacio = 2),
                            .ppt_texto(detalle, 11, REP$tinta2, espacio = 2),
                            if (!is.null(cambio)) .ppt_texto(cambio, 11, REP$tinta2, TRUE, espacio = 0) else .ppt_texto(" ", 11))
  .ppt_caja(x, bl, izq + 0.12, arriba + 0.12, ancho - 0.24, 1.6)
}

# Diapositivas reutilizadas por los dos tipos de reporte
.ppt_portada <- function(x, R, tipo) {
  x <- officer::add_slide(x, layout = "Blank", master = "Office Theme")
  x <- .ppt_caja(x, "", 0, 0, 13.333, 7.5, fondo = REP$petroleo)
  x <- .ppt_caja(x, "", 0, 5.55, 13.333, 0.08, fondo = REP$lima)
  x <- .ppt_logo(x, 0.8, 0.7, 0.85, oscuro = FALSE)
  x <- .ppt_caja(x, officer::block_list(
         .ppt_texto(sprintf("Observatorio de Mortalidad Infantil · %s", REP_TIPO[[tipo]]), 16, "#CFE2EA", espacio = 10),
         .ppt_texto(sprintf("Mortalidad infantil en %s", R$nombre), 40, "#FFFFFF", TRUE, espacio = 10),
         .ppt_texto(sprintf("Situación %d y tendencia %d–%d", R$ult, R$ini, R$ult), 22, "#FFFFFF")),
         0.8, 2.3, 11.5, 2.6)
  .ppt_caja(x, .ppt_texto(sprintf("Cátedra de Epidemiología y Salud Pública, FBCB-UNL · %s", fecha_larga()), 13, "#CFE2EA"),
            0.8, 5.85, 11.5, 0.5)
}
.ppt_mensajes <- function(x, T, n) {
  x <- .ppt_diapo(x, "Mensajes clave", n)
  x <- .ppt_caja(x, "", 0.6, 1.45, 12.13, 5.3, fondo = REP$recuadro)
  x <- .ppt_caja(x, "", 0.6, 1.45, 0.06, 5.3, fondo = REP$petroleo)
  bl <- .ppt_vinetas(T$mensajes, 17)
  if (length(T$titular)) bl <- do.call(officer::block_list, c(list(.ppt_texto(T$titular, 22, REP$petroleo, TRUE, espacio = 14)), bl))
  .ppt_caja(x, bl, 0.9, 1.6, 11.6, 5.05)
}
.ppt_situacion <- function(x, R, T, n, textos) {
  x <- .ppt_diapo(x, sprintf("La situación en %d", R$ult), n)
  cif <- .cifras_reporte(R); w <- (12.13 - 3 * 0.25) / 4
  for (i in seq_along(cif)) {
    cc <- cif[[i]]
    x <- .ppt_cifra(x, 0.6 + (i - 1) * (w + 0.25), 1.45, w, cc[[1]], cc[[2]], cc[[3]], cc[[4]], cc[[5]])
  }
  .ppt_caja(x, .ppt_parrafos(textos, 14), 0.6, 3.5, 12.13, 3.35)
}
.ppt_que_es <- function(x, n) {
  x <- .ppt_diapo(x, "¿Qué es la mortalidad infantil y por qué importa?", n)
  w <- (12.13 - 2 * 0.25) / 3
  x <- .ppt_recuadro(x, "Qué mide", EXPLICA$que_es, 0.6, 1.45, w, 5.3, tam = 15)
  x <- .ppt_recuadro(x, "Sus dos componentes", EXPLICA$componentes, 0.6 + w + 0.25, 1.45, w, 5.3, tam = 15)
  .ppt_recuadro(x, "Por qué debería seguir bajando", EXPLICA$importa, 0.6 + 2 * (w + 0.25), 1.45, w, 5.3, tam = 15)
}
.ppt_por_que <- function(x, n) {
  x <- .ppt_diapo(x, "¿Por qué hace falta un análisis estadístico?", n)
  w <- (12.13 - 0.25) / 2; h <- (5.3 - 0.25) / 2
  x <- .ppt_recuadro(x, "La tasa de un año varía por azar", EXPLICA$azar, 0.6, 1.45, w, h, tam = 15)
  x <- .ppt_recuadro(x, "Tramos y puntos de quiebre", EXPLICA$tramos, 0.6 + w + 0.25, 1.45, w, h, tam = 15)
  x <- .ppt_recuadro(x, "Cambios estadísticamente significativos", EXPLICA$significancia, 0.6, 1.45 + h + 0.25, w, h, tam = 15)
  .ppt_recuadro(x, "Tasa de referencia", EXPLICA$referencia, 0.6 + w + 0.25, 1.45 + h + 0.25, w, h, tam = 15)
}
.ppt_tendencia <- function(x, R, T, n) {
  x <- .ppt_diapo(x, "Tendencia de la mortalidad infantil", n)
  x <- .ppt_figura(x, function() rg_tendencia(R, "TMI"), 0.5, 1.3, 8.3, 4.0)
  tt <- tabla_tramos_reporte(R$tend$TMI); alto_t <- min(0.27 * (nrow(tt) + 1), 1.45)
  x <- .ppt_figura(x, function() rg_tabla(tt, c(1.1, 1.1, 1.4, 1.7), c(0, 1, 1, 0), cex = 0.9), 0.5, 5.4, 8.3, alto_t)
  bl <- do.call(officer::block_list, c(list(.ppt_texto(T$tendencia, 14, espacio = 10),
                                            .ppt_texto("Cómo leer la tendencia", 13, REP$petroleo, TRUE, espacio = 4)),
                                       lapply(unname(EXPLICA$lectura), function(t) .ppt_texto(t, 12, REP$tinta2, espacio = 4))))
  .ppt_caja(x, bl, 9.1, 1.5, 3.65, 5.3)
}
.ppt_comparacion <- function(x, R, T, n) {
  titulo <- if (R$cod == "00") "Desigualdad entre provincias" else "Comparación con las demás jurisdicciones"
  x <- .ppt_diapo(x, titulo, n)
  x <- .ppt_figura(x, function() rg_ranking(R), 0.5, 1.3, 8.3, 5.45)
  txt <- if (R$cod == "00") list(T$comparacion, "Tasas de referencia: valores que, según el análisis estadístico de cada serie, representan la situación actual.", T$nbi)
         else Filter(Negate(is.null), list(T$comparacion, T$nbi))
  .ppt_caja(x, .ppt_parrafos(txt, 14), 9.1, 1.6, 3.65, 5.1)
}

# Convierte los marcadores de posición que crea officer en formas comunes, para que PowerPoint
# no les aplique estilos del patrón (viñetas, autoajuste) y todas tengan geometría propia.
.pptx_normalizar <- function(archivo) {
  dir <- tempfile("pptx_"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  zip::unzip(archivo, exdir = dir)
  for (f in list.files(file.path(dir, "ppt", "slides"), pattern = "\\.xml$", full.names = TRUE)) {
    s <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    m <- gregexpr("(?s)<p:sp>.*?</p:sp>", s, perl = TRUE)
    bloques <- regmatches(s, m)[[1]]
    sin_geom <- !grepl("prstGeom", bloques, fixed = TRUE)
    bloques[sin_geom] <- sub("</a:xfrm>", "</a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom>",
                             bloques[sin_geom], fixed = TRUE)
    regmatches(s, m) <- list(bloques)
    s <- gsub("<p:ph/>", "", s, fixed = TRUE)
    con <- file(f, open = "wb"); writeBin(charToRaw(enc2utf8(s)), con); close(con)
  }
  archivos <- list.files(dir, recursive = TRUE, all.files = TRUE)
  archivos <- c("[Content_Types].xml", setdiff(archivos, "[Content_Types].xml"))
  destino <- normalizePath(archivo, mustWork = FALSE)
  unlink(destino)
  zip::zip(destino, files = archivos, root = dir, mode = "mirror")
  invisible(archivo)
}

reporte_pptx <- function(archivo, R, tipo = c("breve", "extendido")) {
  tipo <- match.arg(tipo)
  T <- reporte_textos(R)
  x <- officer::read_pptx()
  pres <- x$presentation$get()
  tam <- xml2::xml_find_first(pres, "p:sldSz")
  xml2::xml_attr(tam, "cx") <- "12192000"; xml2::xml_attr(tam, "cy") <- "6858000"; xml2::xml_attr(tam, "type") <- NULL
  n <- 1
  x <- .ppt_portada(x, R, tipo)
  n <- n + 1; x <- .ppt_mensajes(x, T, n)

  if (tipo == "breve") {
    txt <- if (R$cod == "00") list(T$situacion, T$largo, T$componentes) else list(T$situacion, T$referencia, T$comparacion)
    n <- n + 1; x <- .ppt_situacion(x, R, T, n, txt)
    n <- n + 1; x <- .ppt_tendencia(x, R, T, n)
    n <- n + 1; x <- .ppt_por_que(x, n)
    n <- n + 1; x <- .ppt_comparacion(x, R, T, n)
    n <- n + 1; x <- .ppt_que_es(x, n)
    n <- n + 1
    x <- .ppt_diapo(x, "Fuentes y cita", n)
    x <- .ppt_caja(x, .ppt_parrafos(as.list(reporte_notas(R)), 13, REP$tinta2), 0.6, 1.45, 12.13, 5.4)
  } else {
    n <- n + 1; x <- .ppt_situacion(x, R, T, n, Filter(Negate(is.null), list(T$situacion, T$largo, T$referencia, T$comparacion)))
    n <- n + 1; x <- .ppt_que_es(x, n)
    n <- n + 1; x <- .ppt_por_que(x, n)

    n <- n + 1
    x <- .ppt_diapo(x, sprintf("Evolución %d–%d", R$ini, R$ult), n)
    x <- .ppt_figura(x, function() rg_evolucion(R), 0.5, 1.4, 8.3, 5.3)
    x <- .ppt_caja(x, .ppt_parrafos(list(T$largo, T$componentes), 14), 9.1, 1.55, 3.65, 5.2)

    n <- n + 1; x <- .ppt_tendencia(x, R, T, n)

    n <- n + 1
    x <- .ppt_diapo(x, "Tendencia de cada componente", n)
    tc <- tabla_componentes_reporte(R)
    x <- .ppt_figura(x, function() rg_tabla(tc, c(1.2, 0.7, 1.1, 1.1, 1.7), c(0, 1, 1, 1, 0), cex = 0.95), 0.6, 1.5, 12.1, 1.5)
    x <- .ppt_caja(x, .ppt_parrafos(as.list(c(T$componentes_tend, EXPLICA$componentes[1])), 14), 0.6, 3.3, 12.13, 3.5)

    n <- n + 1
    x <- .ppt_diapo(x, sprintf("Causas de defunción, %d", R$anio_causas), n)
    x <- .ppt_figura(x, function() rg_causas(R), 0.5, 1.6, 8.3, 4.6)
    x <- .ppt_caja(x, .ppt_parrafos(list(T$causas, "Porcentaje de las defunciones de menores de un año con causa registrada; entre paréntesis, la cantidad. Grupos de causas según la CIE-10."), 14),
                   9.1, 1.6, 3.65, 5.1)

    n <- n + 1; x <- .ppt_comparacion(x, R, T, n)

    if (!is.null(T$nbi)) {
      n <- n + 1
      x <- .ppt_diapo(x, "Mortalidad infantil y pobreza estructural", n)
      x <- .ppt_figura(x, function() rg_cuartiles(R), 0.5, 1.4, 8.3, 5.3)
      x <- .ppt_caja(x, .ppt_parrafos(list(T$nbi, EXPLICA$desigualdad), 14), 9.1, 1.55, 3.65, 5.2)
    }

    n <- n + 1
    x <- .ppt_diapo(x, "Glosario", n)
    g <- names(GLOSARIO); mitad <- ceiling(length(g) / 2)
    columna <- function(k) do.call(officer::block_list, unlist(lapply(k, function(t) list(
      .ppt_texto(t, 14, REP$petroleo, TRUE, espacio = 1), .ppt_texto(GLOSARIO[[t]], 13, REP$tinta2, espacio = 8))), recursive = FALSE))
    x <- .ppt_caja(x, columna(g[seq_len(mitad)]), 0.6, 1.45, 5.95, 5.4)
    x <- .ppt_caja(x, columna(g[-seq_len(mitad)]), 6.78, 1.45, 5.95, 5.4)

    n <- n + 1
    x <- .ppt_diapo(x, "Notas metodológicas y fuentes", n)
    x <- .ppt_caja(x, .ppt_parrafos(as.list(reporte_notas(R)), 13, REP$tinta2), 0.6, 1.45, 12.13, 5.4)
  }
  print(x, target = archivo)
  .pptx_normalizar(archivo)
  invisible(archivo)
}
