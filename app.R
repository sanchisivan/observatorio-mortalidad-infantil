# =============================================================================
#  Observatorio de Mortalidad Infantil en Argentina — aplicación Shiny
#
#  Ejecutar:  shiny::runApp("observatorio_tmi")
#  Paquetes: shiny, bslib, plotly, DT, strucchange, jsonlite, writexl, KernSmooth, forecast, MASS
#  Los archivos de R/ (métodos, gráficos, textos, utilidades) se cargan solos.
# =============================================================================
library(shiny)
library(bslib)
library(plotly)

VERSION <- "0.9 (diciembre de 2026)"
PUBLICAR_OBSERVADAS_ESPERADAS <- FALSE

if (!PUBLICAR_OBSERVADAS_ESPERADAS) {
  BASES$oe <- NULL
  AYUDA_GRAFICOS$o_graf <- NULL
}

# ---- datos ---------------------------------------------------------------------
cod2 <- function(v) sprintf("%02d", as.integer(v))
leer <- function(f) {
  d <- utils::read.csv(file.path("data", f), fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  for (k in intersect(c("cod", "prov"), names(d))) d[[k]] <- cod2(d[[k]])   # conserva el cero inicial
  d
}

tmi <- leer("tmi_jurisdicciones_1980_2025.csv"); tmi$cod <- cod2(tmi$cod)
situacion_actual <- leer("situacion_actual_jurisdicciones.csv")
ANIO_SITUACION <- max(situacion_actual$anio)
causas <- leer("causas_2005_2025.csv"); causas$cod <- cod2(causas$cod)
desig <- leer("desigualdad_2005_2025.csv")
indices <- leer("indices_desigualdad.csv")
ANIOS_GINI <- range(indices$anio[indices$medida == "gini"])
# Cuartiles de NBI: seis jurisdicciones cada uno, fijos para toda la serie 2005-2025. Por defecto, censo 2022
# (el más cercano a la situación actual); el censo 2010 queda disponible para comparar.
nbi_det <- leer("determinantes_2005_2025.csv")
nombres_prov <- leer("cuartiles_nbi_provincias.csv")[, c("prov", "provincia")]; names(nombres_prov)[1] <- "cod"
CENSOS_NBI <- c("2022", "2010"); CENSO_NBI <- "2022"
CUARTILES <- stats::setNames(lapply(CENSOS_NBI, function(cz) cuartiles_nbi(tmi, nbi_det, nombres_prov, cz, min(nbi_det$anio))), CENSOS_NBI)
cuart <- CUARTILES[[CENSO_NBI]]$serie
cuart_prov <- CUARTILES[[CENSO_NBI]]$prov
nbi_censo <- lapply(stats::setNames(CENSOS_NBI, CENSOS_NBI), function(a) nbi_det[nbi_det$anio == as.integer(a), c("cod", "pct_poblacion_nbi")])
CUARTILES_BASE <- do.call(rbind, lapply(CENSOS_NBI, function(cz) cbind(censo = as.integer(cz), CUARTILES[[cz]]$serie)))
if (PUBLICAR_OBSERVADAS_ESPERADAS) {
  oe <- leer("observadas_esperadas_2020_2024.csv")
  oe_periodo <- range(oe$anio, na.rm = TRUE)
  oe_periodo_txt <- paste(oe_periodo, collapse = "–")
  oe$periodo <- ifelse(is.na(oe$anio), paste("Total", oe_periodo_txt), as.character(oe$anio))
  oe$tipo <- ifelse(is.na(oe$anio), "Acumulado", "Anual")
  oe$referencia <- "2005–2019"
}
igme <- leer("igme_americas_2000_2024.csv")
GEO <- jsonlite::fromJSON(file.path("data", "provincias.geojson"), simplifyVector = FALSE)

# Polígonos de las provincias en proyección Mercator (se dibujan como áreas, sin servicios externos)
mercator <- function(lat) log(tan(pi / 4 + lat * pi / 360)) * 180 / pi
MAPA <- lapply(GEO$features, function(f) {
  g <- f$geometry
  pol <- if (g$type == "Polygon") list(g$coordinates) else g$coordinates
  x <- unlist(lapply(pol, function(pl) c(vapply(pl[[1]], function(p) p[[1]], 0), NA)))
  y <- unlist(lapply(pol, function(pl) c(mercator(vapply(pl[[1]], function(p) p[[2]], 0)), NA)))
  list(iso = f$properties$iso_3166_2, x = x, y = y)
})
names(MAPA) <- vapply(MAPA, function(m) m$iso, "")
rampa_mapa <- grDevices::colorRamp(vapply(ESCALA_MAPA, function(e) e[[2]], ""))
color_valor <- function(v, lim) {
  t <- pmin(pmax((v - lim[1]) / max(diff(lim), 1e-9), 0), 1)
  grDevices::rgb(rampa_mapa(t), maxColorValue = 255)
}

ANIO0 <- min(tmi$anio); ULT <- max(tmi$anio)
nac <- tmi[tmi$cod == "00", ]
prov <- unique(tmi[tmi$cod != "00", c("cod", "jurisdiccion", "iso", "region")])
prov <- prov[order(prov$jurisdiccion), ]
OP_JUR <- c("Argentina (total país)" = "00", stats::setNames(prov$cod, prov$jurisdiccion))
OP_IND <- c("Mortalidad infantil" = "TMI", "Mortalidad neonatal" = "TMN", "Mortalidad posneonatal" = "TMPN")
COL_DEF <- c(TMI = "def_infantiles", TMN = "def_neonatales", TMPN = "def_posneonatales")
ORDEN_CAUSAS <- c("Afecciones perinatales", "Malformaciones congénitas", "Respiratorias",
                  "Infecciosas y parasitarias", "Causas externas", "Mal definidas", "Otras causas")
OP_PAISES <- sort(unique(igme$pais))

trienio <- function(anio, ind) {
  s <- tmi[tmi$anio %in% (anio - 2):anio & tmi$cod != "00", ]
  a <- stats::aggregate(cbind(def = s[[COL_DEF[[ind]]]], nv = s$nacidos_vivos), by = list(cod = s$cod), FUN = sum)
  a$valor <- a$def / a$nv * 1000
  merge(a, prov, by = "cod")
}

# cifras de la portada (calculadas con los datos, no escritas a mano)
u <- nac[nac$anio == ULT, ]; u0 <- nac[nac$anio == ULT - 1, ]; p0 <- nac[nac$anio == ANIO0, ]
ajuste_nac <- m_quiebres_recientes(nac$anio, nac$TMI, def = nac$def_infantiles)
ANUARIO <- "https://www.argentina.gob.ar/sites/default/files/anuario_estadisticas_vitales_2025_16122026.pdf"
resumen_tramo <- local({
  tramo <- tail(ajuste_nac$tramos, 1L)
  if (NROW(tramo) && tramo$tendencia != "SIN DATOS") {
    list(periodo = sprintf("%d–%d", tramo$desde, tramo$hasta), titulo = .etq_tend[[tail(.clase_vista(ajuste_nac$tramos), 1L)]], texto = sprintf(
      "Entre %d y %d, la variación anual estimada fue %s.",
      tramo$desde, tramo$hasta, fvap(tramo$VAP, tramo$LI, tramo$LS)))
  } else {
    list(periodo = "—", titulo = "Tendencia sin estimar", texto = "La serie disponible tiene pocas tasas para estimar el último tramo.")
  }
})
q_ult <- cuart[cuart$anio == max(cuart$anio), ]
q_ini <- cuart[cuart$anio == min(cuart$anio), ]
nbi_tmi <- function(q, k) q$TMI[q$cuartil == k]
nbi_exceso <- sum((q_ult$TMI - nbi_tmi(q_ult, "Q1")) * q_ult$nv / 1000)
gini_tmi <- indices[indices$medida == "gini" & indices$indicador == "TMI", ]
gini_tmi <- gini_tmi[order(gini_tmi$anio), ]
ETQ_CUARTIL <- c(Q1 = "C1 · menor NBI", Q2 = "C2", Q3 = "C3", Q4 = "C4 · mayor NBI")
ref_tmi <- situacion_actual[situacion_actual$indicador == "TMI" & situacion_actual$anio == ANIO_SITUACION &
                            situacion_actual$cod != "00" & is.finite(situacion_actual$tasa_referencia), ]
ref_tmi <- ref_tmi[order(-ref_tmi$tasa_referencia), ]
# Cuánto más alta es la tasa de referencia mayor que la menor, en porcentaje
brecha_pct <- (ref_tmi$tasa_referencia[1] / ref_tmi$tasa_referencia[nrow(ref_tmi)] - 1) * 100
# Tasas por jurisdicción con tres años agrupados (defunciones y nacidos vivos del año y los dos anteriores)
COL_DEF_TRI <- c(TMI = "def_infantiles", TMN = "def_neonatales", TMPN = "def_posneonatales")
tmi_tri <- do.call(rbind, lapply(split(tmi[tmi$cod != "00", ], tmi$cod[tmi$cod != "00"]), function(s) {
  s <- s[order(s$anio), ]; n <- nrow(s); i <- 3:n
  o <- s[i, c("anio", "cod", "jurisdiccion")]
  for (k in names(COL_DEF_TRI)) o[[k]] <- vapply(i, function(j)
    sum(s[[COL_DEF_TRI[[k]]]][(j - 2):j]) / sum(s$nacidos_vivos[(j - 2):j]) * 1000, 0)
  o
}))
pct_neonatal <- as.integer(round(u$def_neonatales / (u$def_neonatales + u$def_posneonatales) * 100))
# Resultados del análisis por jurisdicción para la portada
sa_jur <- situacion_actual[situacion_actual$anio == ANIO_SITUACION & situacion_actual$cod != "00", ]
sa_tmi <- sa_jur[sa_jur$indicador == "TMI" & is.finite(sa_jur$tasa_referencia), ]
ej_ref <- sa_tmi[which.max(abs(sa_tmi$tasa_registrada - sa_tmi$tasa_referencia) / sa_tmi$tasa_referencia), ]
n_tend <- function(ind, k) sum(sa_jur$indicador == ind & sa_jur$tendencia_tramo %in% k)
n_arriba <- sum(sa_tmi$referencia_ic95_li > u$TMI, na.rm = TRUE)
n_abajo <- sum(sa_tmi$referencia_ic95_ls < u$TMI, na.rm = TRUE)
LENG_DT <- list(thousands = ".", decimal = ",", search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas", info = "_START_ a _END_ de _TOTAL_",
                infoEmpty = "Sin datos", zeroRecords = "Sin resultados", infoFiltered = "(de _MAX_)",
                paginate = list(previous = "Anterior", `next` = "Siguiente"))

# ---- interfaz ------------------------------------------------------------------
tema <- bs_theme(version = 5, primary = "#009F2F", secondary = "#333C4E", bg = "#ffffff", fg = "#2b3140",
                 base_font = font_collection("Lato", "system-ui", "-apple-system", "Segoe UI", "Roboto",
                                             "Helvetica Neue", "Arial", "sans-serif"),
                 "border-radius" = ".5rem", "border-radius-sm" = ".375rem", "border-radius-lg" = ".75rem",
                 "font-size-base" = "0.97rem", "link-color" = "#00802a")

# Logos institucionales opcionales: archivos colocados en www/logos
LOGOS <- list.files(file.path("www", "logos"), pattern = "\\.(svg|png|jpe?g)$", ignore.case = TRUE)
LOGO_ENCABEZADO <- LOGOS[grepl("^encabezado\\.", LOGOS, ignore.case = TRUE)]
LOGO_FBCB <- c(marca = "FBCB_UNL_marca.svg", denominacion = "FBCB_UNL_denominacion.svg")

logo_fbcb <- function(en_pie = FALSE) {
  diametro <- if (en_pie) 71L else 44L
  ancho_nombre <- if (en_pie) 317L else 232L
  tags$a(class = "firma-fbcb", href = "https://www.fbcb.unl.edu.ar/", target = "_blank", rel = "noopener",
    tags$img(src = paste0("logos/", LOGO_FBCB[["marca"]]),
             width = diametro, height = diametro, alt = ""),
    tags$img(src = paste0("logos/", LOGO_FBCB[["denominacion"]]),
             width = ancho_nombre, height = round(ancho_nombre * 36.46 / 316.964),
             alt = "Facultad de Bioquímica y Ciencias Biológicas, Universidad Nacional del Litoral"))
}

info_grafico <- function(id) {
  titulo <- AYUDA_GRAFICOS[[id]][1]
  tags$button(type = "button", class = "info-grafico", title = titulo,
    "aria-label" = titulo, "aria-haspopup" = "dialog",
    "data-bs-toggle" = "modal", "data-bs-target" = paste0("#ayuda-", id),
    span("aria-hidden" = "true", "i"))
}

ventana_grafico <- function(id) {
  texto <- AYUDA_GRAFICOS[[id]]
  titulo_id <- paste0("titulo-ayuda-", id)
  div(class = "modal ayuda-grafico", id = paste0("ayuda-", id), tabindex = "-1",
    "aria-labelledby" = titulo_id, "aria-hidden" = "true",
    div(class = "modal-dialog modal-dialog-centered modal-dialog-scrollable",
      div(class = "modal-content",
        div(class = "modal-header",
          h2(class = "modal-title", id = titulo_id, texto[1]),
          tags$button(type = "button", class = "btn-close", "data-bs-dismiss" = "modal",
                      "aria-label" = "Cerrar")),
        div(class = "modal-body", lapply(texto[-1], p)))))
}

tarjeta <- function(titulo, sub = NULL, ..., pie = NULL, alto = NULL, ayuda = NULL) {
  card(height = alto, full_screen = TRUE,
       card_header(div(class = "titular-grafico",
         div(titulo, if (!is.null(sub)) span(class = "sub", sub)),
         if (!is.null(ayuda)) info_grafico(ayuda))),
       card_body(...), if (!is.null(pie)) card_footer(pie))
}
pregunta_guia <- function(pregunta, respuesta) {
  div(class = "pregunta-guia", h2(pregunta), p(respuesta))
}
# Enlace de navegación con ícono y texto corto: se ve como un botón chico, más fácil de encontrar que una frase subrayada
enlace <- function(id, texto, icono, clase = NULL, ...) {
  actionLink(id, tagList(icon(icono, class = "enlace-icono"), span(texto), span(class = "enlace-flecha", "aria-hidden" = "true", "→")),
             class = paste(c("enlace-accion", clase), collapse = " "), ...)
}
aporte <- function(etiqueta, titulo, texto, cifra, detalle, id, enlace_txt, icono) {
  div(class = "aporte",
    span(class = "aporte-etiqueta", etiqueta),
    h3(titulo),
    p(class = "aporte-texto", texto),
    div(class = "aporte-dato", span(class = "aporte-cifra", cifra), span(class = "aporte-detalle", detalle)),
    enlace(id, enlace_txt, icono))
}
acceso <- function(id, titulo, texto, color) {
  actionLink(id, tagList(tags$b(titulo), span(texto), span(class = "flecha", "→")), class = paste("acceso", color))
}
ficha_metodo <- function(k) {
  m <- METODOS[[k]]
  cl <- switch(m$estado, "Por defecto" = "defecto", "Nuevo" = "nuevo", "otro")
  div(class = "metodo-ficha",
      h4(m$nombre, span(class = paste("estado-metodo", cl), m$estado)),
      p(m$que), p(tags$b("Cómo elige los quiebres. "), m$elige),
      p(tags$b("Fortalezas. "), m$fortalezas), p(tags$b("Limitaciones. "), m$limites),
      p(class = "ref", m$ref))
}

panel_inicio <- div(class = "contenedor",
  div(class = "hero",
    div(logo_fbcb(),
        h1("La mortalidad infantil en la Argentina, ", tags$b("en datos abiertos")),
        p(class = "bajada", "Estadísticas públicas de todo el país, para consultar y descargar.")),
    div(class = "hero-cifra",
        div(class = "hero-dato",
            div(class = "num", fnum(u$TMI)),
            div(class = "txt", sprintf("muertes de menores de un año por cada 1.000 nacidos vivos en %d", ULT))),
        div(class = "hero-dato secundario",
            div(class = "num", fent(u$def_infantiles)),
            div(class = "txt", sprintf("muertes en total, sobre %s nacidos vivos", fent(u$nacidos_vivos)))))
  ),
  h2(class = "seccion", "¿Qué es la mortalidad infantil y por qué es importante?"),
  p(class = "seccion-bajada", "Es uno de los indicadores más usados en el mundo para conocer el estado de salud de una población y las condiciones en que vive."),
  layout_columns(col_widths = c(4, 4, 4), class = "explica",
    card(card_body(h3("Qué mide"),
      p("La ", tags$b("tasa de mortalidad infantil"), " indica cuántos niños y niñas mueren ",
        tags$b("antes de cumplir un año"), " por cada ", tags$b("1.000 nacidos vivos", .noWS = "after"), ", en un lugar y un año determinados."),
      p("Se calcula con las estadísticas vitales: los registros de nacimientos y de defunciones. Cada muerte se asigna al lugar donde vive la madre, no al lugar donde ocurrió."))),
    card(card_body(h3("Por qué es importante"),
      p("Refleja a la vez las ", tags$b("condiciones de vida"), " de las familias, el ", tags$b("acceso a los servicios de salud"),
        " y la ", tags$b("calidad de la atención"), " del embarazo, el parto y el recién nacido."),
      p(tags$b("Gran parte de estas muertes puede evitarse."),
        " La meta 3.2 de los Objetivos de Desarrollo Sostenible propone terminar, para 2030, con las muertes evitables de recién nacidos y de menores de cinco años."))),
    card(card_body(h3("Sus dos componentes"),
      div(class = "componente", style = sprintf("--c:%s", COL_INDICADOR[["TMN"]]),
        div(class = "componente-titulo", tags$b("Neonatal"), span("primeros 27 días")),
        p("Depende sobre todo de la salud de la madre y de la atención del embarazo, el parto y el recién nacido.")),
      div(class = "componente", style = sprintf("--c:%s", COL_INDICADOR[["TMPN"]]),
        div(class = "componente-titulo", tags$b("Posneonatal"), span("de 28 días a 11 meses")),
        p("Es más sensible a las condiciones de vida del hogar.")),
      div(class = "barra-partes",
          div(style = sprintf("background:%s;width:%d%%", COL_INDICADOR[["TMN"]], pct_neonatal),
              sprintf("Neonatal %d %%", pct_neonatal)),
          div(style = sprintf("background:%s;flex:1", COL_INDICADOR[["TMPN"]]),
              sprintf("Posneonatal %d %%", 100L - pct_neonatal))),
      div(class = "barra-leyenda", style = sprintf("grid-template-columns:%d%% 1fr", pct_neonatal),
          span("Nacimiento"), div(span("28 días"), span("1 año"))),
      p(class = "fuente", sprintf("Distribución de las defunciones infantiles de %d.", ULT))))
  ),
  h2(class = "seccion", sprintf("La situación en %d", ULT)),
  div(class = "cifras",
    cifra(fnum(u$TMI), "Mortalidad infantil", "por 1.000 nacidos vivos", "tmi",
          cambio = cambio_anual(u$TMI, u0$TMI, ULT - 1)),
    cifra(fnum(u$TMN), "Mortalidad neonatal", "primeros 27 días de vida", "tmn",
          cambio = cambio_anual(u$TMN, u0$TMN, ULT - 1)),
    cifra(fnum(u$TMPN), "Mortalidad posneonatal", "de 28 días a 11 meses", "tmpn",
          cambio = cambio_anual(u$TMPN, u0$TMPN, ULT - 1)),
    cifra(fent(u$def_infantiles), "Defunciones de menores de un año", sprintf("sobre %s nacidos vivos", fent(u$nacidos_vivos)), "neutra",
          cambio = cambio_anual(u$def_infantiles, u0$def_infantiles, ULT - 1, decimales = 0))
  ),
  p(class = "fuente cifras-fuente", "Fuente: DEIS, Ministerio de Salud de la Nación. ",
    tags$a("Anuario de estadísticas vitales 2025", href = ANUARIO, target = "_blank", rel = "noopener",
           .noWS = "after"), "."),
  layout_columns(col_widths = c(7, 5),
    tarjeta(sprintf("Mortalidad infantil por jurisdicción · %d", ULT),
      sprintf("Tasa registrada en %d por 1.000 nacidos vivos", ULT),
      plotlyOutput("ini_mapa", height = "445px"),
      pie = tagList(
        enlace("ini_ir_provincias", "Comparar provincias", "map-location-dot"),
        div(class = "fuente", "Fuente: DEIS. Cartografía: Natural Earth.")),
      ayuda = "ini_mapa"),
    tarjeta("En resumen", NULL,
      tags$ul(class = "claves",
        tags$li(span(class = "dato", sprintf("−%s %%", fnum((1 - u$TMI / p0$TMI) * 100, 0))),
                div(class = "texto", tags$b(sprintf("Un gran descenso desde %d", ANIO0)),
                    p(sprintf("La tasa bajó de %s por 1.000 nacidos vivos en %d a %s en %d.",
                              fnum(p0$TMI), ANIO0, fnum(u$TMI), ULT)))),
        tags$li(span(class = "dato", resumen_tramo$periodo),
                div(class = "texto", tags$b(resumen_tramo$titulo), p(resumen_tramo$texto),
                    enlace("ver_tend_nacional", "Ver la tendencia", "chart-line"))),
        tags$li(span(class = "dato", sprintf("+%s %%", fnum(brecha_pct, 0))),
                div(class = "texto", tags$b("Brecha entre provincias"),
                    p(sprintf("En %d, la tasa de referencia más alta, la de %s (%s por 1.000), fue %s %% mayor que la más baja, la de %s (%s).",
                              ANIO_SITUACION, ref_tmi$jurisdiccion[1], fnum(ref_tmi$tasa_referencia[1]), fnum(brecha_pct, 0),
                              ref_tmi$jurisdiccion[nrow(ref_tmi)], fnum(ref_tmi$tasa_referencia[nrow(ref_tmi)]))))),
        tags$li(span(class = "dato", sprintf("+%s %%", fnum((nbi_tmi(q_ult, "Q4") / nbi_tmi(q_ult, "Q1") - 1) * 100, 0))),
                div(class = "texto", tags$b("Más mortalidad donde hay más pobreza"),
                    p(sprintf("En %d, en las provincias con mayor pobreza estructural (NBI) la tasa fue %s por 1.000, frente a %s en las de menor pobreza.",
                              max(cuart$anio), fnum(nbi_tmi(q_ult, "Q4")), fnum(nbi_tmi(q_ult, "Q1")))),
                    enlace("ini_ir_desig", "Ver la desigualdad", "scale-balanced")))
      ))
  ),
  h2(class = "seccion", "Qué aporta el observatorio"),
  p(class = "seccion-bajada", "No se limita a mostrar tasas: analiza estadísticamente la serie de cada provincia y de cada componente para separar los cambios reales de las variaciones por azar, que son grandes donde hay pocos nacimientos. Los resultados se descargan como bases o como reportes en PDF y PowerPoint."),
  div(class = "aportes",
    aporte("Situación actual", "Una tasa que representa hoy a cada provincia",
      "Para la mortalidad infantil, neonatal y posneonatal, la tasa de referencia se estima con el último tramo de la tendencia y tiene su intervalo de confianza. Según lo que indique el análisis, coincide con el último año o resume un período reciente.",
      fnum(ej_ref$tasa_referencia),
      sprintf("tasa de referencia de %s, estimada con %d–%d. La registrada en %d fue %s, con %d defunciones.",
              ej_ref$jurisdiccion, ej_ref$inicio_ajuste, ej_ref$fin_ajuste, ANIO_SITUACION,
              fnum(ej_ref$tasa_registrada), as.integer(ej_ref$defunciones_registradas)),
      "ap_situacion", "Situación actual", "location-dot"),
    aporte("Tendencia", "Cuándo cambió y hacia dónde va",
      "Detecta los puntos de quiebre de cada serie y evalúa si el tramo actual muestra un descenso, estabilidad o un aumento estadísticamente significativo, con su variación anual. También por separado para la neonatal y la posneonatal.",
      sprintf("%d de %d", n_tend("TMI", "AUMENTO"), nrow(sa_tmi)),
      sprintf("jurisdicciones con la mortalidad infantil en aumento en el último tramo; %d en descenso.", n_tend("TMI", "DESCENSO")),
      "ap_tendencia", "Tendencia por provincia", "chart-line"),
    aporte("Desigualdad", "Brechas entre provincias",
      "Cada provincia se compara con el total del país según el intervalo de confianza de su tasa de referencia. También se mide la distancia entre provincias y su relación con la pobreza estructural.",
      as.character(n_arriba),
      sprintf("jurisdicciones por encima del total del país aun considerando el intervalo de confianza; %d por debajo.", n_abajo),
      "ap_desigualdad", "Desigualdad", "scale-balanced"),
    div(class = "aporte aporte-destacado",
      span(class = "aporte-etiqueta", "Reportes"),
      h3("Reportes para descargar y compartir"),
      p(class = "aporte-texto", "Del país o de cada provincia, con gráficos, textos en lenguaje sencillo, la fuente de los datos y la cita sugerida."),
      div(class = "aporte-dato aporte-formatos",
        div(class = "formato", icon("newspaper"), div(tags$b("Breve"), span("tipo parte de prensa"))),
        div(class = "formato", icon("book-open"), div(tags$b("Extendido"), span("tendencia, causas y desigualdad"))),
        div(class = "formato-archivos", span(icon("file-pdf"), "PDF"), span(icon("file-powerpoint"), "PowerPoint"))),
      actionLink("ap_reportes", tagList(icon("file-arrow-down"), span("Descargar un reporte")), class = "boton-reportes"))),
  h2(class = "seccion", "Explorar"),
  div(class = "accesos",
    acceso("ir_arg", "Argentina", "Seguir la evolución nacional desde 1980 y ver de qué mueren los menores de un año.", "t-verde"),
    acceso("ir_prov", "Provincias", "Comparar las 24 jurisdicciones en mapa y ranking, con la tasa registrada o la de referencia.", "t-petroleo"),
    acceso("ir_tend", "Tendencias", "Detectar quiebres y medir la variación anual de cada provincia e indicador.", "t-pizarra"),
    acceso("ir_proy", "Proyección", "Estimar escenarios para los próximos años a partir de la tendencia reciente.", "t-lima"),
    acceso("ir_desig", "Desigualdad", "Medir la brecha entre provincias y su relación con la pobreza estructural.", "t-verde"),
    acceso("ir_pais", "Países", "Ubicar a la Argentina entre los países de América.", "t-petroleo"),
    acceso("ir_datos", "Datos y reportes", "Descargar las bases y reportes en PDF o PowerPoint del país o de una provincia.", "t-pizarra"),
    acceso("ir_met", "Metodología", "Conocer las fuentes, las definiciones y los métodos de análisis.", "t-lima"))
)

panel_argentina <- div(class = "contenedor",
  navset_card_tab(id = "arg_tab",
    nav_panel("Evolución",
      pregunta_guia("¿Bajó la mortalidad o hubo menos nacimientos?",
        "Si nacen menos bebés, puede haber menos defunciones aunque la tasa siga igual. Mirá las defunciones para conocer la cantidad y la tasa por 1.000 nacidos vivos para comparar años con distinto número de nacimientos."),
      div(class = "filtros internos",
        radioButtons("a_modo", "Mostrar", inline = TRUE,
                     c("Tasas por 1.000 nacidos vivos" = "tasa", "Defunciones" = "def", "Nacidos vivos" = "nv")),
        deslizador("a_per", ANIO0, ULT),
        sel_escala("a_esc"),
        div(class = "acciones-filtros", boton_descarga("a_desc"), info_grafico("a_serie"))),
      plotlyOutput("a_serie", height = "420px"),
      p(class = "fuente", "Fuente: DEIS, Ministerio de Salud de la Nación. Total país.")),
    nav_panel("Causas",
      div(class = "cabecera-causas",
        div(h3(class = "subseccion", "¿De qué mueren los niños y niñas menores de un año?"),
            p(class = "subseccion-bajada", "Cada defunción se registra con la causa que la originó. Para compararlas, las causas se agrupan en siete grandes grupos. Elegí un lugar y un año para ver cuánto pesa cada uno.")),
        div(class = "filtros internos",
          selectInput("c_jur", "Lugar", OP_JUR, width = "240px"),
          sel_anio("c_anio", "Año", min(causas$anio), max(causas$anio)),
          boton_descarga("c_desc"))),
      uiOutput("c_frase"),
      uiOutput("c_tarjetas"),
      p(class = "fuente", "En cada tarjeta: el porcentaje es la parte de las defunciones del año elegido que corresponde a ese grupo; el gráfico chico muestra cómo cambió su tasa desde 2005 (el punto marca el año elegido)."),
      h3(class = "subseccion titular-grafico", "Comparar la evolución de las causas", info_grafico("c_serie")),
      p(class = "subseccion-bajada", "Las franjas se apilan: la altura total es la tasa de mortalidad infantil y el grosor de cada franja es lo que aporta cada grupo de causas. Así se ve qué causas explican la baja. La tasa por 1.000 nacidos vivos permite comparar años con distinta cantidad de nacimientos."),
      div(class = "filtros internos",
        radioButtons("c_modo", "Mostrar", inline = TRUE,
                     c("Tasa por 1.000 nacidos vivos" = "tasa", "% de las defunciones" = "pct", "Defunciones" = "def")),
        deslizador("c_per", min(causas$anio), max(causas$anio), ancho = "260px"),
        radioButtons("c_graf", "Gráfico", inline = TRUE, c("Apilado" = "apilado", "Líneas" = "lineas")),
        conditionalPanel("input.c_graf === 'lineas'", sel_escala("c_esc"))),
      plotlyOutput("c_serie", height = "420px"),
      p(class = "fuente", "Fuente: DEIS, Ministerio de Salud de la Nación. Total país, 2005–2025; jurisdicciones, 2005–2024. Clasificación Internacional de Enfermedades, 10.ª revisión (CIE-10).")),
    if (PUBLICAR_OBSERVADAS_ESPERADAS) nav_panel("Observadas y esperadas", value = "esperadas",
        tagList(
          div(class = "filtros internos",
            radioButtons("o_ind", "Indicador", inline = TRUE, OP_IND),
            div(class = "acciones-filtros", boton_descarga("o_desc"), info_grafico("o_graf"))),
          layout_columns(col_widths = c(7, 5),
            div(plotlyOutput("o_graf", height = "380px")),
            div(h3(class = "subseccion", style = "margin-top:0", "¿Hubo más muertes que las esperadas?"),
                p(class = "subseccion-bajada", "Se fijó 2020 como inicio de la comparación por el comienzo de la pandemia de COVID-19 en Argentina. Los valores esperados prolongan la tendencia de 2005–2019 con los nacimientos registrados en cada año."),
                if (length(ajuste_nac$quiebres)) p(class = "subseccion-bajada", sprintf(
                  "El análisis de tendencias es independiente y ubicó el último quiebre de la tasa infantil nacional en %d.",
                  tail(ajuste_nac$quiebres, 1L))),
                p(class = "subseccion-bajada", "La franja muestra el intervalo de predicción del 95 %. Una razón observadas/esperadas mayor que 1 indica más defunciones que las esperadas."),
                div(class = "tabla-tramos", uiOutput("o_tabla")))),
          p(class = "fuente", "Elaboración propia con datos de la DEIS. Modelo cuasi-Poisson ajustado a 2005–2019.")))
  )
)

panel_tasas_provinciales <- div(
  div(class = "filtros",
    selectInput("p_ind", "Indicador", OP_IND, width = "230px"),
    div(class = "d-flex align-items-center gap-2",
      checkboxInput("p_ref", "Usar tasa de referencia", TRUE, width = "auto"),
      info_grafico("p_ref")),
    conditionalPanel("input.p_ref === false",
      div(class = "filtros internos",
        sel_anio("p_anio", "Año", ANIO0, ULT),
        div(class = "pila-casillas", checkboxInput("p_tri", "Agrupar tres años hasta el año elegido", TRUE),
            checkboxInput("p_fija", "Misma escala de color para todos los años", FALSE))))),
  conditionalPanel("input.p_ref",
    pregunta_guia("¿Cómo comparar provincias cuando la tasa varía de un año a otro?",
      "Unas pocas defunciones pueden cambiar mucho la tasa anual cuando hay pocos nacimientos. Por eso el mapa muestra la tasa de referencia: un valor que, según el análisis estadístico de la serie, representa bien la situación actual de cada provincia. Puede ser el último año o resumir un período reciente; los años de cada provincia figuran en el mapa y en la tabla.")),
  conditionalPanel("input.p_ref === false",
    pregunta_guia("¿Qué cambia al agrupar tres años?",
      "La tasa de un año muestra lo registrado ese año. Al agrupar tres, se suman las defunciones y los nacimientos del período para calcular una sola tasa. Así, una variación aislada suele pesar menos en la comparación.")),
  layout_columns(col_widths = c(5, 7),
    tarjeta(textOutput("p_tit_mapa", inline = TRUE), textOutput("p_sub_mapa", inline = TRUE),
            plotlyOutput("p_mapa", height = "560px"),
            pie = tagList(
              enlace("p_ir_tramos", "Tendencia por provincia", "chart-line"),
              div(class = "fuente", "Cartografía: Natural Earth.")),
            ayuda = "p_mapa"),
    tarjeta("Ranking de jurisdicciones", textOutput("p_sub_rank", inline = TRUE),
            plotlyOutput("p_rank", height = "560px"), ayuda = "p_rank")),
  tarjeta("Evolución por provincia", "Tasas anuales registradas de hasta cuatro jurisdicciones y del total del país",
    div(class = "filtros internos",
      selectizeInput("p_sel", "Jurisdicciones", stats::setNames(prov$cod, prov$jurisdiccion), multiple = TRUE,
                     selected = c("82", "34"), options = list(maxItems = 4, plugins = list("remove_button")), width = "440px"),
      deslizador("p_per", ANIO0, ULT),
      sel_escala("p_esc"),
      boton_descarga("p_desc", "Todas las provincias (CSV)", "Descargar las tasas anuales de todas las jurisdicciones (CSV)")),
    plotlyOutput("p_serie", height = "380px"),
    pie = "En provincias con pocos nacimientos la tasa anual varía mucho de un año a otro por azar: conviene mirar la tendencia y no un año aislado.",
    ayuda = "p_serie"),
  tarjeta(textOutput("p_tit_tabla", inline = TRUE), NULL, DT::DTOutput("p_tabla", fill = FALSE))
)

panel_situacion_actual <- div(
  pregunta_guia("¿Por qué aparecen dos tasas para la misma provincia?",
    sprintf("La tasa registrada se calcula con las defunciones y los nacidos vivos de %d. La tasa de referencia es un valor que, según el análisis estadístico de la serie, representa bien la situación actual: puede coincidir con el último año o resumir un período reciente. Verlas juntas ayuda a reconocer cuándo el registro anual se aparta de la tendencia.", ANIO_SITUACION)),
  div(class = "filtros",
    selectInput("sa_ind", "Indicador", OP_IND, width = "250px"),
    div(class = "acciones-filtros",
      boton_descarga("sa_desc", "Indicador (CSV)", "Descargar la situación actual del indicador elegido (CSV)"),
      enlace("sa_ir_tramos", "Tendencia por provincia", "chart-line", clase = "enlace-filtros"))),
  tarjeta(sprintf("Tasa de referencia y tasa registrada en %d", ANIO_SITUACION),
    "Tasas por 1.000 nacidos vivos. Jurisdicciones ordenadas por la tasa de referencia",
    plotlyOutput("sa_graf", height = "645px"), ayuda = "sa_graf"),
  tarjeta("Tasas e intervalos por jurisdicción", NULL,
    DT::DTOutput("sa_tabla", fill = FALSE),
    pie = "Fuente: Observatorio de Mortalidad Infantil con estadísticas vitales de la DEIS. El intervalo de confianza del 95 % corresponde a la estimación dentro del tramo seleccionado.")
)

panel_provincias <- div(class = "contenedor",
  navset_tab(id = "p_tab",
    nav_panel("Mapa y evolución", value = "registradas", panel_tasas_provinciales),
    nav_panel("Situación actual", value = "situacion_actual", panel_situacion_actual))
)

panel_desigualdad <- div(class = "contenedor",
  pregunta_guia("¿La mortalidad infantil es igual en todo el país?",
    "No. Depende de la provincia y de las condiciones de vida. Esta sección mide cuánto se separan las provincias entre sí y cómo se relaciona la mortalidad con la pobreza estructural, medida por las necesidades básicas insatisfechas (NBI)."),
  div(class = "cifras",
    cifra(sprintf("+%s %%", fnum((nbi_tmi(q_ult, "Q4") / nbi_tmi(q_ult, "Q1") - 1) * 100, 0)), "Más mortalidad donde hay más pobreza",
          sprintf("Provincias con mayor NBI (%s) frente a las de menor NBI (%s) en %d. En %d: %s %%.", fnum(nbi_tmi(q_ult, "Q4")),
                  fnum(nbi_tmi(q_ult, "Q1")), max(cuart$anio), min(cuart$anio),
                  fsig((nbi_tmi(q_ini, "Q4") / nbi_tmi(q_ini, "Q1") - 1) * 100, 0)), "acento"),
    cifra(sprintf("%s", fent(round(nbi_exceso, -1))), "Defunciones asociadas a la desigualdad",
          sprintf("Menos en %d si todas las provincias tuvieran la tasa de las de menor NBI (%s %% del total)",
                  max(cuart$anio), fnum(nbi_exceso / sum(q_ult$def) * 100, 0)), "acento"),
    cifra(sprintf("+%s %%", fnum(brecha_pct, 0)), "Brecha entre provincias",
          sprintf("%s (%s) frente a %s (%s), tasa de referencia de mortalidad infantil", ref_tmi$jurisdiccion[1], fnum(ref_tmi$tasa_referencia[1]),
                  ref_tmi$jurisdiccion[nrow(ref_tmi)], fnum(ref_tmi$tasa_referencia[nrow(ref_tmi)])), "acento"),
    cifra(fnum(tail(gini_tmi$valor, 1), 2), "Índice de Gini entre jurisdicciones",
          sprintf("Mortalidad infantil, %d (%s en %d). 0 indica igualdad entre provincias", max(gini_tmi$anio),
                  fnum(gini_tmi$valor[1], 2), min(gini_tmi$anio)), "acento")),
  p(class = "fuente cifras-fuente", sprintf("Fuente: DEIS e INDEC. Cuartiles de NBI según el censo %s; tasas de referencia de Provincias.", CENSO_NBI)),
  h2(class = "seccion", "Según la pobreza estructural"),
  div(class = "filtros internos selector-censo",
    radioButtons("nbi_censo", "NBI según el censo", stats::setNames(CENSOS_NBI, CENSOS_NBI), inline = TRUE),
    p(class = "selector-nota", "Los cuartiles agrupan seis jurisdicciones cada uno según su porcentaje de población con NBI y se mantienen fijos para toda la serie 2005–2025. Entre un censo y otro, algunas jurisdicciones cambian de cuartil.")),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    tarjeta("Pobreza estructural y situación actual", textOutput("d_nbi_sub", inline = TRUE),
      div(class = "filtros internos", selectInput("d_ind_n", "Indicador", OP_IND, width = "230px")),
      plotlyOutput("d_nbi", height = "400px"),
      pie = "Fuente: DEIS e INDEC. Tasas de referencia de Provincias. El color indica el cuartil de NBI del mismo censo.",
      ayuda = "d_nbi"),
    tarjeta("Mortalidad infantil y pobreza estructural", textOutput("q_sub", inline = TRUE),
      div(class = "filtros internos",
          selectInput("q_ind", "Indicador", OP_IND, width = "230px"),
          deslizador("q_per", min(cuart$anio), max(cuart$anio), ancho = "240px"),
          sel_escala("q_esc"),
          boton_descarga("q_desc")),
      plotlyOutput("q_graf", height = "330px"),
      pie = "Fuente: DEIS e INDEC. C1 = provincias con menor NBI; C4 = provincias con mayor NBI.", ayuda = "q_graf")),
  tarjeta("Provincias de cada cuartil de NBI", textOutput("q_provs_sub", inline = TRUE),
    div(class = "tabla-tramos", uiOutput("q_provs"))),
  h2(class = "seccion", "Entre provincias"),
  tarjeta("La brecha entre provincias", "Tasas provinciales más alta y más baja de cada año, total del país y razón entre los extremos",
    div(class = "filtros internos",
      selectInput("d_ind_b", "Indicador", OP_IND, width = "230px"),
      radioButtons("d_tri", "Tasas", inline = TRUE, c("Trienales" = "tri", "Anuales" = "anual")),
      deslizador("d_per", ANIO0, ULT),
      sel_escala("d_esc"),
      boton_descarga("d_b_desc")),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      div(div(class = "titular-mini", "Rango de las tasas provinciales", info_grafico("d_brecha")),
          plotlyOutput("d_brecha", height = "340px")),
      div(div(class = "titular-mini", "Diferencia entre la tasa más alta y la más baja (%)", info_grafico("d_razon")),
          plotlyOutput("d_razon", height = "340px"))),
    pie = "Fuente: DEIS. Las tasas trienales suman las defunciones y los nacidos vivos del año y de los dos anteriores."),
  tarjeta("Desigualdad territorial y social", "Índices que resumen, en un solo número por año, cuán desigual es la distribución de la mortalidad",
    div(class = "filtros internos",
      selectInput("d_medida", "Medida", MEDIDAS_DESIGUALDAD, width = "310px"),
      selectInput("d_ind", "Componente", OP_IND),
      conditionalPanel("input.d_medida === 'gini'",
        deslizador("d_gini_per", ANIOS_GINI[1], ANIOS_GINI[2], etiqueta = "Rango de años")),
      boton_descarga("d_desc", "Serie (CSV)", "Descargar la serie de la medida elegida (CSV)")),
    plotlyOutput("d_indices", height = "350px"),
    uiOutput("d_nota"), ayuda = "d_indices")
)

panel_paises <- div(class = "contenedor",
  pregunta_guia("¿Cómo se ubica la Argentina frente a otros países de América?",
    "Las líneas permiten comparar el ritmo de descenso y las barras muestran la posición de cada país en el año elegido. Para que la comparación sea consistente se usan estimaciones de Naciones Unidas calculadas con una metodología común."),
  div(class = "filtros",
    radioButtons("i_ind", "Indicador", inline = TRUE, c("Mortalidad infantil" = "TMI", "Mortalidad neonatal" = "TMN")),
    selectizeInput("i_sel", "Comparar la Argentina con", setdiff(OP_PAISES, "Argentina"), multiple = TRUE,
                   selected = c("Chile", "Uruguay", "Brasil"), options = list(maxItems = 4, plugins = list("remove_button")), width = "400px"),
    boton_descarga("i_desc")),
  layout_columns(col_widths = c(7, 5),
    tarjeta("La Argentina y otros países de América", "Tasa por 1.000 nacidos vivos. En gris, el resto de los países",
            div(class = "filtros internos", deslizador("i_per", min(igme$anio), max(igme$anio)), sel_escala("i_esc")),
            plotlyOutput("i_serie", height = "480px"), ayuda = "i_serie"),
    tarjeta(textOutput("i_tit_rank", inline = TRUE), "Tasa por 1.000 nacidos vivos, de menor a mayor",
            div(class = "filtros internos", sel_anio("i_anio", "Año", min(igme$anio), max(igme$anio))),
            plotlyOutput("i_rank", height = "480px"), ayuda = "i_rank")),
  p(class = "fuente", "Fuente: Grupo Interinstitucional de las Naciones Unidas para la Estimación de la Mortalidad en la Niñez (UN IGME), consulta del 6 de octubre de 2026. Son estimaciones armonizadas para comparar países: no coinciden exactamente con las cifras oficiales de la DEIS que se usan en el resto del observatorio. Incluye 27 países de América.")
)

panel_tendencias <- div(class = "contenedor",
  layout_sidebar(fillable = FALSE, border = FALSE,
    sidebar = sidebar(width = 330, open = "always", bg = "#ffffff",
      selectInput("t_jur", "Jurisdicción", OP_JUR),
      selectInput("t_ind", "Indicador", OP_IND),
      deslizador("t_per", ANIO0, ULT, ancho = "100%"),
      selectInput("t_met", "Método", OPCIONES_METODO, selected = "recientes"),
      uiOutput("t_estado"),
      conditionalPanel("input.t_met == 'baiperron'",
        numericInput("t_h", "Mínimo de años por tramo (h)", 5, 3, 10, 1)),
      conditionalPanel("input.t_met == 'jp_perm' || input.t_met == 'jp_bic'",
        numericInput("t_maxjp", "Máximo de quiebres", 3, 1, 4, 1),
        numericInput("t_minseg", "Mínimo de años por tramo", 4, 2, 8, 1),
        radioButtons("t_vap", "VAP de cada tramo", c("Pendientes del modelo continuo" = "modelo",
                                                    "Regresión por período (Bossio et al. 2020)" = "tramo"))),
      conditionalPanel("input.t_met == 'jp_perm'",
        selectInput("t_nperm", "Permutaciones", c("999" = 999, "4.499" = 4499)),
        checkboxInput("t_bonf", "Calcular la corrección de Bonferroni para un máximo de 5 quiebres", TRUE)),
      conditionalPanel("input.t_met == 'jp_bic'",
        radioButtons("t_bic", "Criterio", c("BIC con penalización por pendiente y ubicación" = "bic_nci", "BIC sin contar la ubicación (más permisivo)" = "bic_simple"))),
      conditionalPanel("input.t_met == 'its'",
        sel_anio("t_corte", "Año de corte", 2010, ULT - 2, 2020),
        helpText("El corte es elegido de antemano. El valor inicial de 2020 corresponde al inicio de la pandemia. Se usan datos desde 2005.")),
      conditionalPanel("input.t_met == 'manual'",
        textInput("t_cortes", "Años de corte (separados por coma)", "1994, 2006"))
    ),
    navset_card_tab(id = "t_tab",
      nav_panel("Resultado",
        div(class = "cabecera-tendencia",
          uiOutput("t_guia"),
          div(class = "resumen-actual resumen-tendencia",
            div(class = "detalle-tendencia", uiOutput("t_resumen")),
            actionButton("t_ir_pr", "Proyectar esta serie", icon = icon("chart-line"), class = "btn-proyectar"))),
        div(class = "filtros internos",
          selectInput("t_sombreado", "Fondo del gráfico",
                      c("Sombrear por tendencia" = "tendencia", "Alternar por tramo" = "tramo",
                        "Sin sombreado" = "ninguno"), width = "245px"),
          sel_escala("t_esc")),
        plotlyOutput("t_graf", height = "430px"),
        div(class = "tabla-tramos", uiOutput("t_tabla")),
        uiOutput("t_notas"),
        div(style = "display:flex;gap:.6rem;flex-wrap:wrap;margin-top:1rem",
            boton_descarga("t_desc", "Descargar resultado (CSV)"),
            boton_descarga("t_informe", "Descargar informe con explicación (HTML)"))),
      nav_panel("Comparar métodos",
        div(class = "titular-grafico",
            p(class = "subseccion-bajada", "Cada fila muestra el ajuste de un método sobre la misma serie, con sus parámetros habituales. Compará los quiebres y las pendientes para ver cuánto dependen del método elegido."),
            info_grafico("t_comp")),
        plotlyOutput("t_comp", height = "360px"),
        div(class = "tabla-tramos", uiOutput("t_comp_tabla")),
        div(style = "margin-top:1rem", boton_descarga("t_comp_desc", "Descargar comparación (CSV)"))),
      nav_panel("Tendencia por provincia", value = "por_provincia",
        div(class = "titular-grafico",
            p(class = "subseccion-bajada", "El mapa y la tabla muestran el último tramo detectado en cada jurisdicción. Seleccioná una jurisdicción en el mapa para abrir su serie."),
            info_grafico("t_mapa")),
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(4, 8)), class = "tramo-provincias",
          div(class = "tramo-mapa", plotlyOutput("t_mapa", height = "540px"),
              div(class = "leyenda-situacion", lapply(names(COL_SITUACION), function(k)
                span(tags$i(style = paste0("background:", COL_SITUACION[[k]])), .etq_tend[[k]])))),
          div(class = "tabla-tramos compacta tabla-desplazable", uiOutput("t_act_tabla"))),
        enlace("t_ir_referencia", "Situación actual por provincia", "location-dot", style = "margin-top:.7rem"),
        p(class = "fuente", style = "margin-top:.8rem", "Los quiebres recientes ponderados se estiman para el indicador y el rango de años seleccionados. Cartografía: Natural Earth."),
        div(style = "margin-top:.6rem", boton_descarga("t_act_desc", "Descargar resultados por provincia (CSV)"))),
      nav_panel("¿En qué se diferencian?",
        p(class = "subseccion-bajada", "El método principal, adaptado de la aplicación de proyecciones de tuberculosis, busca primero los quiebres en los últimos años, tiene en cuenta las defunciones de cada año y usa regresión segmentada con BIC para el período anterior."),
        lapply(names(METODOS), ficha_metodo))
    )
  )
)

panel_proyeccion <- div(class = "contenedor",
  pregunta_guia("¿Qué podría pasar en los próximos años si continúa el patrón reciente?",
    "El procedimiento busca primero el último tramo de la serie y lo usa para proyectar. Podés cambiar cuántos años mirar hacia adelante y cuántos nacimientos suponer. Así podés explorar, por ejemplo, cómo cambiaría el número de defunciones si nacieran menos bebés y la tasa siguiera el mismo recorrido."),
  layout_sidebar(fillable = FALSE, border = FALSE,
    sidebar = sidebar(width = 330, open = "always", bg = "#ffffff",
      selectInput("pr_jur", "Jurisdicción", OP_JUR),
      selectInput("pr_ind", "Indicador", OP_IND),
      deslizador("pr_per", ANIO0, ULT, etiqueta = "Período de ajuste", ancho = "100%"),
      numericInput("pr_h", "Años a proyectar", 5, min = 1, max = 10, step = 1),
      numericInput("pr_nv", "Cambio anual supuesto de nacimientos (%)", 0, min = -99, step = 0.5),
      helpText("Con 0 %, los nacidos vivos se mantienen en el nivel del último año del período de ajuste."),
      radioButtons("pr_mostrar", "Mostrar en el gráfico",
                   c("Tasa por 1.000 nacidos vivos" = "tasa", "Número de defunciones" = "def"))),
    tarjeta("Proyección de la mortalidad", "Escenario calculado a partir del último tramo de la serie seleccionada",
      uiOutput("pr_resumen"),
      plotlyOutput("pr_graf", height = "420px"),
      div(class = "tabla-tramos", uiOutput("pr_tabla")),
      boton_descarga("pr_desc", "Descargar proyección (CSV)"), ayuda = "pr_graf"))
)

panel_datos <- div(class = "contenedor",
  tarjeta("Reportes de situación", "Resumen del país o de una jurisdicción con textos, gráficos y la evaluación estadística de la tendencia",
    div(class = "reporte",
      div(class = "reporte-contenido",
        tags$ul(class = "reporte-lista",
          tags$li(tags$b("Reporte breve. "), "Pensado para difusión: mensajes clave en lenguaje sencillo, situación actual, tendencia, comparación con las demás jurisdicciones y una explicación de qué es la mortalidad infantil y por qué importa analizar su tendencia."),
          tags$li(tags$b("Reporte extendido. "), "Agrega la evolución de los componentes neonatal y posneonatal, los tramos de la tendencia, las causas de defunción, la desigualdad según la pobreza estructural, un glosario y las notas metodológicas."),
          tags$li(tags$b("En PDF o PowerPoint. "), "La tendencia se evalúa con el método de quiebres recientes ponderados. Incluye la fuente de los datos y la cita sugerida."))),
      div(class = "reporte-acciones",
        selectInput("r_jur", "Jurisdicción", OP_JUR, width = "100%"),
        radioButtons("r_tipo", "Tipo de reporte", c("Breve" = "breve", "Extendido" = "extendido"), inline = TRUE),
        div(class = "reporte-botones",
          downloadButton("r_pdf", "Reporte en PDF", class = "btn-reporte"),
          downloadButton("r_pptx", "Presentación en PowerPoint", class = "btn-reporte secundario")),
        p(class = "fuente", "Breve: 2 páginas A4 u 8 diapositivas. Extendido: unas 6 páginas o 13 diapositivas (16:9). Se generan con los datos publicados en el observatorio.")))),
  tarjeta("Bases de datos", "Todas provienen de fuentes públicas y pueden descargarse y reutilizarse citando la fuente",
    div(class = "filtros internos",
      selectInput("b_base", "Base", stats::setNames(names(BASES), vapply(BASES, function(b) b$titulo, "")), width = "560px"),
      boton_descarga("b_csv", "CSV"), boton_descarga("b_xlsx", "Excel"),
      boton_descarga("b_todo", "Todas las bases (Excel)")),
    uiOutput("b_desc"),
    DT::DTOutput("b_tabla", fill = FALSE))
)

panel_metodologia <- div(class = "contenedor", style = "max-width:920px",
  h2(class = "seccion", style = "margin-top:.4rem", "Metodología"),
  p(class = "seccion-bajada", "Fuentes, definiciones y métodos que usa el observatorio. Cada tema se despliega con un clic."),
  accordion(open = "Fuentes de datos", multiple = TRUE,
    accordion_panel("Fuentes de datos",
      p("Todos los datos son públicos, agregados y anónimos."),
      tags$ul(
        tags$li(tags$b("Nacidos vivos y defunciones: "), "Dirección de Estadísticas e Información de Salud (DEIS), Ministerio de Salud de la Nación. Estadísticas vitales (anuarios y datos abiertos), 1980–2025, por jurisdicción de residencia de la madre. La serie nacional corresponde al total del país."),
        tags$li(tags$b("Necesidades básicas insatisfechas: "), "INDEC, censos nacionales de población."),
        tags$li(tags$b("Comparación entre países: "), "UN IGME (UNICEF, OMS, Banco Mundial, División de Población de la ONU)."),
        tags$li(tags$b("Cartografía: "), "Natural Earth, de dominio público."))),
    accordion_panel("Definiciones",
      tags$ul(
        tags$li(tags$b("Tasa de mortalidad infantil (TMI): "), "defunciones de menores de un año por 1.000 nacidos vivos."),
        tags$li(tags$b("Tasa de mortalidad neonatal (TMN): "), "defunciones de 0 a 27 días por 1.000 nacidos vivos."),
        tags$li(tags$b("Tasa de mortalidad posneonatal (TMPN): "), "defunciones de 28 días a menos de un año por 1.000 nacidos vivos."),
        tags$li(tags$b("Variación anual porcentual (VAP): "), "cambio promedio de la tasa por año, en porcentaje, estimado con una regresión del logaritmo de la tasa sobre el año. Una VAP de −3 % significa que la tasa baja, en promedio, 3 % cada año."),
        tags$li(tags$b("Punto de quiebre: "), "año en el que cambia el ritmo de la tendencia."),
        tags$li(tags$b("Tendencia «estable»: "), "no se detecta un cambio estadísticamente significativo (p ≥ 0,05); no quiere decir que la tasa sea constante."),
        tags$li(tags$b("«Dejó de bajar» (amarillo): "), "tramo estable que viene después de un descenso. También se marca una meseta que queda más de 5 % por debajo de la anterior, porque entre las dos hubo una baja."))),
    accordion_panel("Grupos de causas de defunción",
      lapply(names(CAUSAS), function(k) div(class = "metodo-ficha", h4(CAUSAS[[k]]$nombre), p(CAUSAS[[k]]$texto), p(class = "ref", CAUSAS[[k]]$cie)))),
    accordion_panel("Métodos de análisis de tendencia", lapply(names(METODOS), ficha_metodo)),
    accordion_panel("Situación actual por jurisdicción",
      p(sprintf("Para estimar la tasa de referencia en %d, el observatorio aplica «Quiebres recientes ponderados» a la serie completa de cada jurisdicción e indicador. Toma el último tramo y su clasificación tal como aparecen en Tendencias con esa configuración.", ANIO_SITUACION)),
      p("Si el tramo presenta un aumento o descenso significativo, se conserva su variación anual porcentual (VAP). Con ese ritmo fijo, se calcula qué tasa en el último año reproduce el total de defunciones del tramo teniendo en cuenta cuántos bebés nacieron cada año. Si el cambio no es significativo, se usa un nivel común: las defunciones del tramo por cada 1.000 nacidos vivos del mismo período."),
      p("El intervalo del 95 % expresa la incertidumbre sobre la tasa con el tramo y el ritmo de cambio ya fijados. Se usa un intervalo de Poisson y se amplía la incertidumbre con cuasi-Poisson si la variabilidad entre años supera la esperada. Si el método no identifica un tramo evaluable que llegue al año de referencia, la estimación queda sin informar.")),
    accordion_panel("Proyección",
      p("La adaptación del modelo de tuberculosis proyecta el último tramo. En series con 20 defunciones o más en todos los años se usa suavizado exponencial simple u Holt según la pendiente del tramo. Holt estima amortiguación si el tramo tiene suficientes datos. En series con algún año por debajo de 20 se ajusta una regresión binomial negativa o de Poisson con los nacidos vivos como exposición."),
      p("El escenario de nacimientos se define como un cambio porcentual anual a partir del último dato del período seleccionado. Los intervalos condicionan a los quiebres y al escenario elegido. En el modo de conteos, el intervalo describe la incertidumbre de la media.")),
    accordion_panel("Limitaciones",
      tags$ul(
        tags$li("Las tasas de provincias con pocos nacimientos fluctúan mucho por azar. Para mapas y rankings se ofrece el promedio de tres años."),
        tags$li("La calidad y la cobertura del registro de nacimientos y defunciones variaron en el tiempo y entre jurisdicciones."),
        tags$li("Los valores p de los análisis de tendencia son orientativos cuando los cortes se eligen mirando los mismos datos."),
        tags$li("El observatorio implementa la regresión segmentada en R. El Joinpoint Regression Program es el software del National Cancer Institute."))),
    accordion_panel("Referencias", tags$ol(lapply(REFERENCIAS, tags$li))))
)

contacto_item <- function(titulo, ...) div(class = "contacto-item", div(class = "contacto-item-titulo", titulo), p(...))

contacto_persona <- function(nombre, ...) {
  div(class = "contacto-persona",
      p(class = "contacto-nombre", nombre),
      p(paste(c(...), collapse = " · ")))
}
AFILIACION_INER <- "Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni» (INER–ANLIS)"
AFILIACION_FBCB <- "Facultad de Bioquímica y Ciencias Biológicas, Universidad Nacional del Litoral (FBCB–UNL)"

panel_contacto <- div(class = "contenedor",
  div(class = "contacto-cabecera",
    div(class = "antetitulo", "Observatorio de Mortalidad Infantil"),
    h1("Contacto y equipo"),
    p("Información institucional, propósito del observatorio, aspectos técnicos y datos de contacto.")),
  layout_columns(col_widths = c(7, 5),
    card(card_body(class = "contacto-tarjeta",
      div(class = "contacto-kicker", "Desarrollo y propósito"),
      h2("Un observatorio para seguir la mortalidad infantil en la Argentina"),
      p("Este sitio retoma el Observatorio de mortalidad infantil en Argentina, una línea de trabajo de la Cátedra de Epidemiología y Salud Pública de la Facultad de Bioquímica y Ciencias Biológicas (FBCB-UNL), desarrollada en coordinación con el Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni» (ANLIS) y la Dirección de Estadísticas e Información de Salud."),
      p("Su objetivo es describir la situación de la mortalidad infantil en el país, por lugar y características de la población, y su evolución en el tiempo, con estadísticas públicas que cualquiera puede consultar y descargar."))),
    card(card_body(class = "contacto-tarjeta contacto-acento",
      div(class = "contacto-kicker", "Conceptualización y desarrollo del sistema"),
      h2("Equipo responsable"),
      contacto_persona("Dr. Juan Carlos Bossio", AFILIACION_INER,
                       paste0("Cátedra de Epidemiología y Salud Pública, ", AFILIACION_FBCB)),
      contacto_persona("Dr. Iván Sanchis", AFILIACION_FBCB),
      contacto_persona("Dr. Sergio Arias", AFILIACION_INER, AFILIACION_FBCB),
      contacto_persona("Dr. Gustavo Armando", AFILIACION_INER),
      div(class = "contacto-consultas",
        div(class = "contacto-kicker", "Consultas y sugerencias"),
        p(style = "margin-bottom:0", "Para consultas, sugerencias o comentarios sobre el observatorio, escribinos a ",
          tags$a(href = "mailto:sanchisivan@fbcb.unl.edu.ar", "sanchisivan@fbcb.unl.edu.ar"), " o a ",
          tags$a(href = "mailto:jcbossio29@gmail.com", "jcbossio29@gmail.com", .noWS = "after"), "."))))),
  card(card_body(class = "contacto-tarjeta",
    div(class = "contacto-kicker", "Aspectos técnicos"),
    h2("Componentes principales de la plataforma"),
    div(class = "contacto-grilla",
      contacto_item("Datos públicos y descargables", "Series de la DEIS, el INDEC y UN IGME, disponibles en CSV y Excel."),
      contacto_item("Provincias y desigualdad", "Mapa, ranking y evolución por jurisdicción; brecha entre provincias y cuartiles de NBI."),
      contacto_item("Análisis de tendencias", "Puntos de quiebre y variación anual porcentual con distintos métodos, comparación e informe descargable."),
      contacto_item("Código abierto", "Aplicación desarrollada en R Shiny. Código disponible en ",
                    tags$a(href = "https://github.com/sanchisivan/observatorio-mortalidad-infantil", target = "_blank", rel = "noopener", "GitHub"))))),
  h2(class = "seccion", "Institución"),
  div(class = "contacto-item institucion-fbcb", logo_fbcb(),
    div(tags$b("Cátedra de Epidemiología y Salud Pública"), tags$br(),
        tags$a(href = "https://www.fbcb.unl.edu.ar/investigacion/epidemiologia-y-salud-publica/",
               target = "_blank", rel = "noopener", "Visitar el sitio de la cátedra")))
)

ui <- page_navbar(
  title = tagList(
    if (length(LOGO_ENCABEZADO)) tags$img(class = "marca-logo", src = file.path("logos", LOGO_ENCABEZADO[1]), alt = ""),
    span(class = "marca-texto", span("Observatorio de Mortalidad Infantil"),
         span("Cátedra de Epidemiología y Salud Pública, FBCB-UNL"))),
  window_title = "Observatorio de Mortalidad Infantil · Argentina",
  id = "nav", theme = tema, lang = "es", fillable = FALSE, bg = "#ffffff", inverse = FALSE,
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", href = paste0("estilos.css?v=", tools::md5sum(file.path("www", "estilos.css")))),
      tags$script(HTML("document.addEventListener('DOMContentLoaded', function () {
        Shiny.addCustomMessageHandler('ir-al-inicio', function (ir) {
          if (ir) requestAnimationFrame(function () { window.scrollTo(0, 0); });
        });
        document.addEventListener('shown.bs.tab', function () {
          requestAnimationFrame(function () { window.dispatchEvent(new Event('resize')); });
        });
      });"))),
    lapply(names(AYUDA_GRAFICOS), ventana_grafico)),
  footer = div(class = "pie", div(class = "pie-interior",
    div(class = "pie-logos", logo_fbcb(en_pie = TRUE)),
    div(tags$b("Observatorio de Mortalidad Infantil"),
        "Cátedra de Epidemiología y Salud Pública, FBCB–UNL", tags$br(),
        "Datos: DEIS, INDEC y UN IGME · Versión ", VERSION))),
  nav_panel("Inicio", value = "inicio", panel_inicio),
  nav_panel("Argentina", value = "argentina", panel_argentina),
  nav_panel("Provincias", value = "provincias", panel_provincias),
  nav_panel("Tendencias", value = "tendencias", panel_tendencias),
  nav_panel("Proyección", value = "proyeccion", panel_proyeccion),
  nav_panel("Desigualdad", value = "desigualdad", panel_desigualdad),
  nav_panel("Países", value = "paises", panel_paises),
  nav_spacer(),
  nav_panel("Datos y reportes", value = "datos", panel_datos),
  nav_panel("Metodología", value = "metodologia", panel_metodologia),
  nav_panel("Contacto", value = "contacto", panel_contacto)
)

# ---- servidor ------------------------------------------------------------------
# Asigna a cada elemento elegido un color que conserva mientras siga elegido.
asignar_colores <- function(actual, elegidos, paleta) {
  actual <- actual[names(actual) %in% elegidos]
  for (e in setdiff(elegidos, names(actual))) {
    libres <- setdiff(paleta, actual)
    actual[e] <- if (length(libres)) libres[1] else paleta[1]
  }
  actual
}

graf_tres_tasas <- function(d) {
  p <- plot_ly(d, x = ~anio)
  etiquetas <- c(TMI = "Infantil", TMN = "Neonatal", TMPN = "Posneonatal")
  for (k in names(etiquetas)) {
    p <- add_trace(p, y = d[[k]], type = "scatter", mode = "lines", name = etiquetas[[k]],
                   line = linea(COL_INDICADOR[[k]], if (k == "TMI") 3.1 else 2.3), hovertemplate = "%{y:.2f}")
  }
  layout(estilo(p, margen = list(l = 42, r = 16, t = 44, b = 34)),
         xaxis = list(tickformat = "d"))
}

server <- function(input, output, session) {
  ir <- function(id, destino) observeEvent(input[[id]], nav_select("nav", destino))
  ir("ir_arg", "argentina"); ir("ir_prov", "provincias"); ir("ir_pais", "paises"); ir("ir_tend", "tendencias")
  ir("ir_proy", "proyeccion"); ir("ir_desig", "desigualdad"); ir("ir_datos", "datos"); ir("ir_met", "metodologia")
  observeEvent(input$ini_ir_desig, {
    nav_select("nav", "desigualdad")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  ir_tramos <- function(ind) {
    updateSelectInput(session, "t_ind", selected = ind)
    nav_select("nav", "tendencias")
    nav_select("t_tab", "por_provincia")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  }
  observeEvent(input$p_ir_tramos, ir_tramos(input$p_ind))
  observeEvent(input$sa_ir_tramos, ir_tramos(input$sa_ind))
  observeEvent(input$ap_tendencia, ir_tramos("TMI"))
  observeEvent(input$ap_situacion, {
    updateSelectInput(session, "sa_ind", selected = "TMI")
    nav_select("nav", "provincias")
    nav_select("p_tab", "situacion_actual")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  observeEvent(input$ap_reportes, {
    nav_select("nav", "datos")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  observeEvent(input$ap_desigualdad, {
    nav_select("nav", "desigualdad")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  observeEvent(input$t_ir_referencia, {
    updateSelectInput(session, "sa_ind", selected = input$t_ind)
    nav_select("nav", "provincias")
    nav_select("p_tab", "situacion_actual")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  observeEvent(input$ini_ir_provincias, {
    updateSelectInput(session, "p_ind", selected = "TMI")
    updateCheckboxInput(session, "p_ref", value = FALSE)
    updateSelectInput(session, "p_anio", selected = ULT)
    updateCheckboxInput(session, "p_tri", value = FALSE)
    nav_select("nav", "provincias")
    nav_select("p_tab", "registradas")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  observeEvent(input$ver_tend_nacional, {
    updateSelectInput(session, "t_jur", selected = "00")
    updateSelectInput(session, "t_ind", selected = "TMI")
    updateSelectInput(session, "t_met", selected = "recientes")
    updateSliderInput(session, "t_per", value = c(ANIO0, ULT))
    nav_select("nav", "tendencias")
    nav_select("t_tab", "Resultado")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })
  descarga <- function(nombre, datos) downloadHandler(
    filename = function() paste0(nombre, ".csv"), content = function(f) escribir_csv(datos(), f))

  # ---- Inicio y Argentina -------------------------------------------------------
  a_datos <- reactive(recortar(nac, input$a_per))
  output$a_serie <- renderPlotly({
    d <- a_datos()
    validate(need(nrow(d) >= 2, "Elegí un período de al menos dos años."))
    if (input$a_modo == "tasa") return(escala_y(graf_tres_tasas(d), input$a_esc))
    if (input$a_modo == "nv") {
      p <- add_trace(plot_ly(d, x = ~anio), y = ~nacidos_vivos, type = "scatter", mode = "lines", name = "Nacidos vivos",
                     line = linea(COL$azul, 2.5), fill = "tozeroy", fillcolor = rgba(COL$azul, 0.10),
                     hovertemplate = "%{y:,.0f} nacidos vivos<extra></extra>")
      return(escala_y(estilo(p, ytitulo = "Nacidos vivos", leyenda = FALSE), input$a_esc))
    }
    p <- plot_ly(d, x = ~anio)
    p <- add_trace(p, y = ~def_infantiles, type = "scatter", mode = "lines", name = "Total de menores de un año",
                   line = linea(COL_INDICADOR[["TMI"]], 2.5), hovertemplate = "%{y:,.0f}")
    p <- add_trace(p, y = ~def_neonatales, type = "scatter", mode = "lines", name = "Neonatales",
                   line = linea(COL_INDICADOR[["TMN"]], 2.5), hovertemplate = "%{y:,.0f}")
    p <- add_trace(p, y = ~def_posneonatales, type = "scatter", mode = "lines", name = "Posneonatales",
                   line = linea(COL_INDICADOR[["TMPN"]], 2.5), hovertemplate = "%{y:,.0f}")
    escala_y(estilo(p, ytitulo = "Defunciones"), input$a_esc)
  })
  output$a_desc <- descarga("argentina_mortalidad_infantil", a_datos)

  # Causas: peso de cada grupo en el año elegido y evolución de su tasa
  c_datos <- reactive(causas[causas$cod == input$c_jur, ])
  # El total del país y las jurisdicciones pueden llegar a años distintos: el selector sigue al lugar elegido
  c_ultimo <- reactiveVal(max(causas$anio[causas$cod == "00"]))
  observeEvent(input$c_jur, {
    anios <- sort(unique(causas$anio[causas$cod == input$c_jur]), decreasing = TRUE)
    actual <- as.integer(input$c_anio)
    elegido <- if (actual == c_ultimo() || !actual %in% anios) anios[1] else actual
    c_ultimo(anios[1])
    updateSelectInput(session, "c_anio", choices = anios, selected = elegido)
  })
  c_del_anio <- reactive({
    d <- c_datos(); d <- d[d$anio == as.integer(input$c_anio), ]
    req(nrow(d) > 0)
    d$pct <- if (sum(d$defunciones) > 0) d$defunciones / sum(d$defunciones) * 100 else 0
    d[order(d$causa_cod == "OT", -d$defunciones), ]
  })
  output$c_frase <- renderUI({
    d <- c_del_anio(); total <- sum(d$defunciones)
    validate(need(total > 0, "No hay defunciones registradas para ese lugar y año."))
    lugar <- if (input$c_jur == "00") "la Argentina" else d$jurisdiccion[1]
    de10 <- function(pct) if (round(pct / 10) < 1) "menos de 1" else as.character(round(pct / 10))
    n <- d[d$causa_cod != "OT", ]
    p(class = "frase-clave",
      HTML(sprintf("En %s, en %s, <b>%s de cada 10</b> defunciones de menores de un año se debieron a %s y <b>%s de cada 10</b> a %s.",
                   input$c_anio, lugar, de10(n$pct[1]), CAUSAS[[n$causa_cod[1]]]$frase, de10(n$pct[2]), CAUSAS[[n$causa_cod[2]]]$frase)),
      if (total < 50) span(class = "aviso-chico", sprintf(
        "Ese año hubo %s defunciones: con tan pocos casos los porcentajes cambian mucho de un año a otro.", fent(total))))
  })
  output$c_tarjetas <- renderUI({
    d <- c_del_anio(); req(sum(d$defunciones) > 0)
    todo <- c_datos(); anio <- as.integer(input$c_anio)
    div(class = "causas", lapply(seq_len(nrow(d)), function(i) {
      k <- d$causa_cod[i]; info <- CAUSAS[[k]]
      s <- todo[todo$causa_cod == k, ]; s <- s[order(s$anio), ]; m <- nrow(s)
      t0 <- sum(s$defunciones[1:3]) / sum(s$nacidos_vivos[1:3]) * 1000
      t1 <- sum(s$defunciones[(m - 2):m]) / sum(s$nacidos_vivos[(m - 2):m]) * 1000
      cambio <- if (t0 > 0) sprintf(" (%s %%)", fsig((t1 / t0 - 1) * 100, 0)) else ""
      div(class = "causa", style = sprintf("--c:%s", COL_CAUSA[[k]]),
          div(class = "causa-nombre", info$nombre),
          div(class = "causa-cifra", sprintf("%s %%", fnum(d$pct[i], 0)),
              span(sprintf("%s de %s defunciones", fent(d$defunciones[i]), fent(sum(d$defunciones))))),
          div(class = "causa-barra", div(style = sprintf("width:%.1f%%", d$pct[i]))),
          p(class = "causa-texto", info$texto),
          div(class = "causa-evol", sprintf("Evolución %d–%d", min(s$anio), max(s$anio))),
          HTML(chispa(s$anio, s$tasa, anio, COL_CAUSA[[k]])),
          div(class = "causa-tasa", HTML(sprintf("Por cada 1.000 nacidos vivos: <b>%s</b> en %d–%d y <b>%s</b> en %d–%d%s",
                                                 fnum(t0, 2), s$anio[1], s$anio[3], fnum(t1, 2), s$anio[m - 2], s$anio[m], cambio))),
          div(class = "causa-cie", info$cie))
    }))
  })
  # Por defecto, franjas apiladas: la altura total es la tasa de mortalidad infantil (o el total de
  # defunciones) y cada franja es lo que aporta un grupo de causas. Con líneas, cada grupo va por separado.
  output$c_serie <- renderPlotly({
    d <- recortar(c_datos(), input$c_per)
    validate(need(length(unique(d$anio)) >= 2, "Elegí un período de al menos dos años."))
    modo <- input$c_modo; apilado <- !identical(input$c_graf, "lineas")
    tot <- tapply(d$defunciones, d$anio, sum); nv <- tapply(d$nacidos_vivos, d$anio, max)
    d$valor <- switch(modo, tasa = d$tasa, def = d$defunciones,
                      pct = ifelse(tot[as.character(d$anio)] > 0, d$defunciones / tot[as.character(d$anio)] * 100, 0))
    fmt <- switch(modo, tasa = "%{y:.2f}", def = "%{y:,.0f}", pct = "%{y:.1f} %")
    p <- plot_ly()
    for (k in names(CAUSAS)) {
      s <- d[d$causa_cod == k, ]; s <- s[order(s$anio), ]
      p <- if (apilado)
        add_trace(p, x = s$anio, y = s$valor, type = "scatter", mode = "lines", stackgroup = "causas", name = CAUSAS[[k]]$corto,
                  line = list(color = "#ffffff", width = 0.8), fillcolor = rgba(COL_CAUSA[[k]], 0.85), hovertemplate = fmt)
      else add_trace(p, x = s$anio, y = s$valor, type = "scatter", mode = "lines", name = CAUSAS[[k]]$corto,
                     line = linea(COL_CAUSA[[k]], 2.2), hovertemplate = fmt)
    }
    if (apilado && modo != "pct") {
      a <- as.integer(names(tot))
      p <- add_trace(p, x = a, y = if (modo == "tasa") as.numeric(tot / nv * 1000) else as.numeric(tot), type = "scatter",
                     mode = "lines", name = "Total", line = linea(COL$tinta, 1.6), hovertemplate = fmt)
    }
    p <- estilo(p, ytitulo = switch(modo, tasa = "Defunciones por 1.000 nacidos vivos", def = "Defunciones",
                                    pct = "Porcentaje de las defunciones"),
                margen = list(l = 48, r = 16, t = 66, b = 36))
    if (modo == "pct") p <- layout(p, yaxis = list(range = if (apilado) c(0, 100) else NULL, ticksuffix = " %"))
    if (modo == "def") p <- layout(p, yaxis = list(tickformat = ",d"))
    escala_y(p, if (apilado) "lineal" else input$c_esc)
  })
  output$c_desc <- descarga("causas_mortalidad_infantil", c_datos)

  if (PUBLICAR_OBSERVADAS_ESPERADAS) {
    o_datos <- reactive(oe[oe$grupo == "Argentina" & oe$serie == input$o_ind, ])
    output$o_graf <- renderPlotly({
      d <- subset(o_datos(), tipo == "Anual")
      p <- plot_ly(d, x = ~anio)
      p <- add_ribbons(p, ymin = ~PI_LI, ymax = ~PI_LS, name = "Intervalo de predicción 95 %",
                       fillcolor = rgba(COL$azul, 0.14), line = list(color = "rgba(0,0,0,0)"), hoverinfo = "skip")
      p <- add_trace(p, y = ~esperadas, type = "scatter", mode = "lines", name = "Esperadas",
                     line = linea(COL$azul, 2.5), hovertemplate = "%{y:,.0f}")
      p <- add_trace(p, y = ~observadas, type = "scatter", mode = "markers", name = "Observadas",
                     marker = punto(COL$naranja, 11), hovertemplate = "%{y:,.0f}")
      layout(estilo(p, ytitulo = "Defunciones", y0 = FALSE), xaxis = list(dtick = 1))
    })
    output$o_tabla <- renderUI({
      d <- o_datos()
      HTML(.tabla_html(data.frame(d$periodo, fent(d$observadas), fent(d$esperadas),
                                  sprintf("%s a %s", fent(d$PI_LI), fent(d$PI_LS)), fnum(d$razon_OE, 2)),
                       c("Período", "Observadas", "Esperadas", "IP 95 %", "Razón O/E")))
    })
    output$o_desc <- descarga("observadas_esperadas", o_datos)
  }

  pr_res <- reactive({
    req(input$pr_jur, input$pr_ind, input$pr_per, input$pr_h, input$pr_nv)
    s <- recortar(tmi[tmi$cod == input$pr_jur, ], input$pr_per)
    r <- tryCatch(proyectar_mortalidad(s$anio, s[[COL_DEF[[input$pr_ind]]]], s$nacidos_vivos,
                                       input$pr_h, input$pr_nv),
                  error = function(e) e)
    validate(need(!inherits(r, "error"), if (inherits(r, "error")) conditionMessage(r)))
    r
  })
  output$pr_resumen <- renderUI({
    r <- pr_res()
    div(class = "resumen-actual",
        tags$b(r$modelo),
        p(sprintf("Último tramo utilizado: %d–%d. Proyección calculada al cierre de %d.", r$inicio, r$fin, r$fin)),
        p(r$regla))
  })
  output$pr_graf <- renderPlotly(graf_proyeccion(pr_res(), req(input$pr_mostrar)))
  output$pr_tabla <- renderUI({
    r <- pr_res()
    d <- r$tabla
    tagList(p(class = "fuente", paste0(r$tipo_intervalo, ". Los intervalos de defunciones se expresan con los nacimientos del escenario y condicionan a ese supuesto.")),
      HTML(.tabla_html(data.frame(d$anio, fent(d$nacidos_vivos_supuesto), fnum(d$tasa_proyectada, 2),
                                 sprintf("%s a %s", fnum(d$tasa_li, 2), fnum(d$tasa_ls, 2)),
                                 fent(d$defunciones_proyectadas),
                                 sprintf("%s a %s", fent(d$defunciones_li), fent(d$defunciones_ls))),
                       c("Año", "Nacidos vivos supuestos", "Tasa proyectada por 1.000", "Intervalo de la tasa",
                         "Defunciones proyectadas", "Intervalo de defunciones"))))
  })
  output$pr_desc <- descarga("proyeccion_mortalidad", reactive({
    r <- pr_res()
    data.frame(jurisdiccion = names(OP_JUR)[match(input$pr_jur, OP_JUR)], indicador = input$pr_ind,
               modelo = r$modelo, tramo_desde = r$inicio, tramo_hasta = r$fin,
               cambio_anual_nacimientos_pct = r$cambio_nv, intervalo = r$tipo_intervalo, r$tabla)
  }))
  observeEvent(input$t_ir_pr, {
    updateSelectInput(session, "pr_jur", selected = input$t_jur)
    updateSelectInput(session, "pr_ind", selected = input$t_ind)
    updateSliderInput(session, "pr_per", value = input$t_per)
    nav_select("nav", "proyeccion")
    session$sendCustomMessage("ir-al-inicio", TRUE)
  })

  # ---- Provincias ---------------------------------------------------------------
  tasas_referencia <- function(indicador) {
    req(indicador)
    d <- situacion_actual[situacion_actual$indicador == indicador & situacion_actual$anio == ANIO_SITUACION, ]
    d[order(-d$tasa_referencia, d$jurisdiccion), ]
  }
  periodo_ajuste <- function(d) {
    ifelse(is.na(d$inicio_ajuste) | is.na(d$fin_ajuste), "—",
           paste(d$inicio_ajuste, d$fin_ajuste, sep = "–"))
  }
  detalle_referencia <- function(d) {
    sprintf("<b>%s</b><br>Tasa de referencia para %d: %s por 1.000 nacidos vivos<br>Período de ajuste: %s",
            d$jurisdiccion, d$anio, fnum(d$tasa_referencia, 2), periodo_ajuste(d))
  }
  valores_referencia <- function(indicador) {
    d <- tasas_referencia(indicador)
    d$valor <- d$tasa_referencia
    d$iso <- prov$iso[match(d$cod, prov$cod)]
    d$txt <- detalle_referencia(d)
    d
  }
  p_referencia <- reactive(isTRUE(input$p_ref))
  p_anio <- reactive(as.integer(req(input$p_anio)))
  p_trienio <- reactive(isTRUE(input$p_tri) && p_anio() - 2 >= ANIO0)
  p_valores <- reactive({
    ind <- req(input$p_ind)
    if (p_referencia()) return(valores_referencia(ind))
    a <- p_anio()
    if (p_trienio()) return(trienio(a, ind))
    s <- tmi[tmi$anio == a & tmi$cod != "00", ]
    data.frame(cod = s$cod, def = s[[COL_DEF[[ind]]]], nv = s$nacidos_vivos, valor = s[[ind]],
               jurisdiccion = s$jurisdiccion, iso = s$iso, region = s$region)
  })
  p_periodo <- reactive(if (p_trienio()) sprintf("%d–%d", p_anio() - 2, p_anio()) else as.character(p_anio()))
  p_pais <- reactive({
    ind <- req(input$p_ind)
    if (p_referencia()) return(nac[[ind]][nac$anio == ANIO_SITUACION])
    if (!p_trienio()) return(nac[[ind]][nac$anio == p_anio()])
    s <- nac[nac$anio %in% (p_anio() - 2):p_anio(), ]
    sum(s[[COL_DEF[[ind]]]]) / sum(s$nacidos_vivos) * 1000
  })
  output$p_tit_mapa <- renderText({
    indicador <- NOMBRE_INDICADOR[[req(input$p_ind)]]
    if (p_referencia()) sprintf("%s · tasa de referencia (situación actual)", indicador)
    else sprintf("%s · tasa registrada %s", indicador, p_periodo())
  })
  output$p_sub_mapa <- renderText({
    if (p_referencia()) "Por 1.000 nacidos vivos, según el último tramo de la tendencia de cada jurisdicción. Clic en una provincia para ver su evolución"
    else "Tasa por 1.000 nacidos vivos. Clic en una provincia para ver su evolución"
  })
  output$p_sub_rank <- renderText({
    if (p_referencia()) sprintf("Tasas de referencia provinciales y tasa nacional registrada en %d", ANIO_SITUACION)
    else sprintf("Tasas registradas de mayor a menor · %s", p_periodo())
  })
  output$p_tit_tabla <- renderText({
    if (p_referencia()) "Tasas de referencia (situación actual) y períodos de ajuste"
    else sprintf("Tasas registradas · %s", p_periodo())
  })
  mapa_tasas <- function(d, rango, fuente) {
    d <- d[match(names(MAPA), d$iso), ]
    d$col <- rep(COL$eje, nrow(d))
    con_tasa <- is.finite(d$valor)
    d$col[con_tasa] <- color_valor(d$valor[con_tasa], rango)
    p <- plot_ly(source = fuente)
    for (i in seq_len(nrow(d))) {
      m <- MAPA[[i]]
      p <- add_trace(p, x = m$x, y = m$y, type = "scatter", mode = "lines", fill = "toself",
                     fillcolor = d$col[i], line = list(color = "#ffffff", width = 1), hoveron = "fills",
                     text = d$txt[i], hoverinfo = "text", name = d$jurisdiccion[i], showlegend = FALSE)
    }
    # CABA es demasiado chica para verse: se agrega como círculo
    k <- which(d$iso == "AR-C")
    p <- add_trace(p, x = -58.44, y = mercator(-34.61), type = "scatter", mode = "markers",
                   marker = list(size = 13, color = d$col[k], line = list(color = "#ffffff", width = 1.5)),
                   text = d$txt[k], hoverinfo = "text", name = "CABA", showlegend = FALSE)
    p <- add_trace(p, x = c(-64, -64), y = mercator(c(-40, -40)), type = "scatter", mode = "markers",
                   marker = list(size = 0.1, opacity = 0, color = rango, colorscale = ESCALA_MAPA, showscale = TRUE,
                                 cmin = rango[1], cmax = rango[2],
                                 colorbar = list(thickness = 10, len = 0.4, x = 0.8, y = 0.25, outlinewidth = 0,
                                                 tickfont = list(color = COL$tenue, size = 11), title = list(text = ""))),
                   hoverinfo = "skip", showlegend = FALSE)
    p <- layout(p, xaxis = list(visible = FALSE, fixedrange = TRUE),
                yaxis = list(visible = FALSE, fixedrange = TRUE, scaleanchor = "x", scaleratio = 1),
                margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)",
                plot_bgcolor = "rgba(0,0,0,0)", hovermode = "closest", dragmode = FALSE,
                separators = ",.", font = list(family = FUENTE),
                hoverlabel = list(bgcolor = "#ffffff", bordercolor = COL$grilla, font = list(family = FUENTE, size = 13, color = COL$tinta)))
    config(p, displayModeBar = FALSE, locale = "es")
  }
  output$ini_mapa <- renderPlotly({
    s <- tmi[tmi$anio == ULT & tmi$cod != "00", ]
    d <- data.frame(cod = s$cod, jurisdiccion = s$jurisdiccion, iso = s$iso, valor = s$TMI)
    d$txt <- sprintf("<b>%s</b><br>%s por 1.000 nacidos vivos en %d<br>%s defunciones · %s nacidos vivos",
                     s$jurisdiccion, fnum(s$TMI), ULT, fent(s$def_infantiles), fent(s$nacidos_vivos))
    mapa_tasas(d, range(d$valor, finite = TRUE), "mapa_inicio")
  })
  p_mapa_listo <- reactiveVal(FALSE)
  output$p_mapa <- renderPlotly({
    d <- p_valores()
    rango <- range(d$valor, finite = TRUE)
    if (!p_referencia()) {
      if (isTRUE(input$p_fija)) {
        rango <- c(0, unname(stats::quantile(tmi[[input$p_ind]][tmi$cod != "00"], 0.98, na.rm = TRUE)))
      }
      d$txt <- sprintf("<b>%s</b><br>%s por 1.000 nacidos vivos<br>%s defunciones · %s nacidos vivos",
                       d$jurisdiccion, fnum(d$valor), fent(d$def), fent(d$nv))
    }
    p <- mapa_tasas(d, rango, "mapa")
    p_mapa_listo(TRUE)
    event_register(p, "plotly_click")
  })
  clic_mapa <- reactive({
    req(input$nav == "provincias", input$p_tab == "registradas", p_mapa_listo())
    event_data("plotly_click", source = "mapa")
  })
  observeEvent(clic_mapa(), {
    n <- clic_mapa()$curveNumber[1]
    if (is.null(n) || is.na(n) || n > length(MAPA)) return()
    iso <- if (n == length(MAPA)) "AR-C" else names(MAPA)[n + 1]
    sel <- unique(c(input$p_sel, prov$cod[prov$iso == iso]))
    updateSelectizeInput(session, "p_sel", selected = utils::tail(sel, 4))
  })
  output$p_rank <- renderPlotly({
    d <- p_valores(); d <- d[order(d$valor), ]
    estimada <- p_referencia()
    d$detalle <- if (estimada) d$txt else
      sprintf("<b>%s</b><br>%s por 1.000 nacidos vivos", d$jurisdiccion, fnum(d$valor))
    p <- plot_ly(d, x = ~valor, y = ~jurisdiccion, type = "bar", orientation = "h",
                 marker = list(color = COL$azul), text = fnum(d$valor, if (estimada) 2 else 1),
                 textposition = "outside",
                 textfont = list(color = COL$tinta2, size = 11), cliponaxis = FALSE,
                 customdata = ~detalle, hovertemplate = "%{customdata}<extra></extra>")
    pais <- p_pais()
    p <- estilo(p, leyenda = FALSE, hover = "closest", margen = list(l = 8, r = 40, t = 28, b = 30))
    layout(p, bargap = 0.3,
                yaxis = list(categoryorder = "array", categoryarray = d$jurisdiccion, showgrid = FALSE,
                             tickfont = list(color = COL$tinta2, size = 11.5)),
           xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, showline = FALSE, ticks = "",
                        range = c(0, 1.08 * max(d$valor, pais, na.rm = TRUE))),
           shapes = list(list(type = "line", layer = "below", x0 = pais, x1 = pais, yref = "paper", y0 = 0, y1 = 1,
                              line = list(color = COL$tinta, width = 2))),
           annotations = list(list(x = pais, y = 1, yref = "paper", yanchor = "bottom", yshift = 3,
                                   showarrow = FALSE, text = sprintf("<b>Argentina %s</b>", fnum(pais, if (estimada) 2 else 1)),
                                   font = list(size = 12, color = COL$tinta))))
  })
  col_prov <- reactiveVal(character(0))
  observe(col_prov(asignar_colores(isolate(col_prov()), input$p_sel, COL_CATEG[2:5])))
  output$p_serie <- renderPlotly({
    ind <- input$p_ind; cols <- col_prov(); per <- input$p_per
    validate(need(diff(per) >= 1, "Elegí un período de al menos dos años."))
    n <- recortar(nac, per)
    p <- add_trace(plot_ly(), x = n$anio, y = n[[ind]], type = "scatter", mode = "lines", name = "Argentina",
                   line = linea(COL$azul, 3), hovertemplate = "%{y:.1f}")
    for (cd in names(cols)) {
      s <- recortar(tmi[tmi$cod == cd, ], per)
      p <- add_trace(p, x = s$anio, y = s[[ind]], type = "scatter", mode = "lines", name = s$jurisdiccion[1],
                     line = linea(cols[[cd]], 2), hovertemplate = "%{y:.1f}")
    }
    escala_y(estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[ind]], "por 1.000 nacidos vivos")), input$p_esc)
  })
  tabla_referencias <- function(d) {
    intervalo <- ifelse(is.na(d$referencia_ic95_li) | is.na(d$referencia_ic95_ls), "—",
                        paste(fnum(d$referencia_ic95_li, 2), "a", fnum(d$referencia_ic95_ls, 2)))
    calculo <- c(tasa_acumulada = "Tasa conjunta del tramo",
                 tasa_con_pendiente_de_tendencias = "Tasa al cierre según la tendencia",
                 sin_estimacion = "Sin estimación")
    tabla <- data.frame(Jurisdicción = d$jurisdiccion, `Tasa de referencia` = d$tasa_referencia,
                        `IC 95 %` = intervalo, `Tasa registrada` = d$tasa_registrada,
                        `Período de ajuste` = periodo_ajuste(d), `Cálculo de la referencia` = unname(calculo[d$modelo]),
                        check.names = FALSE)
    DT::datatable(tabla, rownames = FALSE,
                  options = list(dom = "t", pageLength = 24, order = list(list(1, "desc")),
                                 scrollX = TRUE, language = LENG_DT)) |>
      DT::formatRound(c(2, 4), 2, dec.mark = ",", mark = ".")
  }
  output$p_tabla <- DT::renderDT({
    d <- p_valores(); d <- d[order(-d$valor), ]
    if (p_referencia()) return(tabla_referencias(d))
    DT::datatable(data.frame(Jurisdicción = d$jurisdiccion, Región = d$region, `Tasa por 1.000` = round(d$valor, 1),
                             Defunciones = d$def, `Nacidos vivos` = d$nv, check.names = FALSE),
                  rownames = FALSE, options = list(dom = "t", pageLength = 24, language = LENG_DT)) |>
      DT::formatRound(3, 1, dec.mark = ",", mark = ".") |> DT::formatRound(4:5, 0, mark = ".", dec.mark = ",")
  })
  output$p_desc <- descarga("provincias_mortalidad_infantil_1980_2025", reactive(tmi))

  sa_datos <- reactive(tasas_referencia(input$sa_ind))
  output$sa_graf <- renderPlotly({
    d <- sa_datos()
    ic <- ifelse(is.na(d$referencia_ic95_li) | is.na(d$referencia_ic95_ls), "",
                 sprintf(" (IC 95 %%: %s a %s)", fnum(d$referencia_ic95_li, 2), fnum(d$referencia_ic95_ls, 2)))
    d$detalle <- sprintf("<b>%s</b><br>Tasa registrada en %d: %s por 1.000 nacidos vivos (%s defunciones)<br>Tasa de referencia para %d: %s%s<br>Período de ajuste: %s",
                         d$jurisdiccion, d$anio, fnum(d$tasa_registrada, 2), fent(d$defunciones_registradas), d$anio,
                         ifelse(is.na(d$tasa_referencia), "sin estimación", fnum(d$tasa_referencia, 2)), ic, periodo_ajuste(d))
    # Tasa registrada del total del país en el mismo año, como en el ranking de Provincias.
    pais <- nac[[input$sa_ind]][nac$anio == ANIO_SITUACION]
    p <- plot_ly(d, y = ~jurisdiccion)
    p <- add_trace(p, x = ~tasa_referencia, type = "bar", orientation = "h",
                   name = "Tasa de referencia", marker = list(color = "#5C84AF"), text = ~detalle,
                   textposition = "none", hovertemplate = "%{text}<extra></extra>")
    p <- add_trace(p, x = ~tasa_registrada, type = "scatter", mode = "markers",
                   name = "Tasa registrada", marker = list(symbol = "diamond", size = 9, color = COL$pizarra,
                                                      line = list(color = COL$superficie, width = 1)),
                   text = ~detalle, hovertemplate = "%{text}<extra></extra>")
    # La línea se dibuja detrás de las barras (shapes); esta traza de un punto solo aporta la leyenda.
    p <- add_trace(p, x = pais, y = d$jurisdiccion[1], type = "scatter", mode = "lines",
                   name = sprintf("Argentina %d: %s", ANIO_SITUACION, fnum(pais, 2)),
                   line = list(color = COL$tinta, width = 2), inherit = FALSE,
                   hovertemplate = sprintf("<b>Argentina</b><br>Tasa registrada en %d: %s por 1.000 nacidos vivos<extra></extra>",
                                           ANIO_SITUACION, fnum(pais, 2)))
    p <- estilo(p, hover = "closest", margen = list(l = 8, r = 24, t = 36, b = 30))
    layout(p, bargap = 0.34,
           legend = list(y = 1, yanchor = "bottom"),
           xaxis = list(range = c(0, 1.05 * max(d$tasa_referencia, d$tasa_registrada, pais, na.rm = TRUE)),
                        showgrid = TRUE, gridcolor = COL$grilla),
           shapes = list(list(type = "line", layer = "below", x0 = pais, x1 = pais, yref = "paper", y0 = 0, y1 = 1,
                              line = list(color = COL$tinta, width = 2))),
           yaxis = list(categoryorder = "array", categoryarray = rev(d$jurisdiccion), showgrid = FALSE,
                        tickfont = list(color = COL$tinta2, size = 11)))
  })
  output$sa_tabla <- DT::renderDT(tabla_referencias(sa_datos()))
  output$sa_desc <- descarga("situacion_actual_por_jurisdiccion", sa_datos)

  # ---- Desigualdad ---------------------------------------------------------------
  d_ext <- reactive({
    per <- input$d_per; ind <- req(input$d_ind_b)
    validate(need(diff(per) >= 1, "Elegí un período de al menos dos años."))
    s <- if (identical(input$d_tri, "tri")) tmi_tri else tmi[tmi$cod != "00", ]
    s <- recortar(s, per)
    validate(need(length(unique(s$anio)) >= 2, "Elegí un período de al menos dos años."))
    do.call(rbind, lapply(split(s, s$anio), function(a) data.frame(
      anio = a$anio[1], maxi = max(a[[ind]]), pmax = a$jurisdiccion[which.max(a[[ind]])],
      mini = min(a[[ind]]), pmin = a$jurisdiccion[which.min(a[[ind]])], razon = max(a[[ind]]) / min(a[[ind]]), diferencia_pct = (max(a[[ind]]) / min(a[[ind]]) - 1) * 100)))
  })
  output$d_brecha <- renderPlotly({
    ex <- d_ext(); ind <- input$d_ind_b; n <- recortar(nac, range(ex$anio))
    p <- plot_ly(ex, x = ~anio)
    p <- add_trace(p, y = ~mini, type = "scatter", mode = "lines", name = "Tasa provincial más baja",
                   line = linea("#86b6ef", 1.5), text = ~pmin, hovertemplate = "%{y:.1f} (%{text})")
    p <- add_trace(p, y = ~maxi, type = "scatter", mode = "lines", name = "Tasa provincial más alta",
                   line = linea("#86b6ef", 1.5), fill = "tonexty", fillcolor = rgba(COL$azul, 0.12),
                   text = ~pmax, hovertemplate = "%{y:.1f} (%{text})")
    p <- add_trace(p, x = n$anio, y = n[[ind]], type = "scatter", mode = "lines", name = "Argentina",
                   line = linea(COL$azul, 3), hovertemplate = "%{y:.1f}")
    escala_y(estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[ind]], "por 1.000"), margen = list(l = 48, r = 16, t = 30, b = 36)), input$d_esc)
  })
  output$d_razon <- renderPlotly({
    ex <- d_ext()
    p <- add_trace(plot_ly(ex, x = ~anio), y = ~diferencia_pct, type = "scatter", mode = "lines",
                   line = linea(COL$petroleo, 2.2), text = sprintf("%s frente a %s", ex$pmax, ex$pmin),
                   hovertemplate = "+%{y:.0f} % (%{text})<extra></extra>")
    layout(estilo(p, ytitulo = "% por encima de la tasa más baja", leyenda = FALSE, margen = list(l = 48, r = 12, t = 30, b = 36)),
           yaxis = list(ticksuffix = " %", rangemode = "tozero"))
  })
  output$d_b_desc <- descarga("brecha_entre_provincias", d_ext)
  d_nbi_datos <- reactive({
    ind <- req(input$d_ind_n); censo <- req(input$nbi_censo)
    r <- situacion_actual[situacion_actual$indicador == ind & situacion_actual$anio == ANIO_SITUACION &
                          situacion_actual$cod != "00" & is.finite(situacion_actual$tasa_referencia),
                          c("cod", "jurisdiccion", "nacidos_vivos", "tasa_referencia")]
    r <- merge(r, nbi_censo[[censo]], by = "cod")
    cp <- CUARTILES[[censo]]$prov
    merge(r, data.frame(cod = cp$prov, cuartil = cp$cuartil), by = "cod")
  })
  output$d_nbi_sub <- renderText({
    d <- d_nbi_datos()
    sprintf("Tasa de referencia y población con NBI (censo %s) por jurisdicción. Correlación: %s",
            input$nbi_censo, fnum(stats::cor(d$pct_poblacion_nbi, d$tasa_referencia), 2))
  })
  output$d_nbi <- renderPlotly({
    d <- d_nbi_datos(); ind <- input$d_ind_n
    f <- stats::lm(tasa_referencia ~ pct_poblacion_nbi, data = d, weights = nacidos_vivos)
    xr <- range(d$pct_poblacion_nbi); xr <- xr + c(-0.4, 0.4)
    p <- plot_ly()
    p <- add_trace(p, x = xr, y = stats::predict(f, data.frame(pct_poblacion_nbi = xr)), type = "scatter", mode = "lines",
                   line = list(color = COL$tenue, width = 1.5, dash = "dash"), hoverinfo = "skip", showlegend = FALSE)
    # se rotulan las tasas más altas y más bajas y las provincias con más NBI; el resto, al pasar el puntero
    o <- order(-d$tasa_referencia)
    rot <- unique(c(o[1:4], tail(o, 3), order(-d$pct_poblacion_nbi)[1:2]))
    d$etq <- ifelse(seq_len(nrow(d)) %in% rot, d$jurisdiccion, "")
    d$tam <- 8 + 16 * sqrt(d$nacidos_vivos / max(d$nacidos_vivos))
    # un trazo por cuartil del censo elegido, con los mismos colores que el gráfico de cuartiles
    for (k in names(ETQ_CUARTIL)) {
      s <- d[d$cuartil == k, ]
      if (!nrow(s)) next
      p <- add_trace(p, x = s$pct_poblacion_nbi, y = s$tasa_referencia, type = "scatter", mode = "markers+text", name = ETQ_CUARTIL[[k]],
                     text = s$etq, textposition = "top center", textfont = list(size = 11, color = COL$tinta2),
                     marker = list(color = RAMPA_ORDINAL[[k]], size = s$tam, line = list(color = COL$superficie, width = 1.5)),
                     customdata = paste0("<b>", s$jurisdiccion, "</b> · ", sub("Q", "C", k), "<br>", fent(s$nacidos_vivos), " nacidos vivos"),
                     hovertemplate = "%{customdata}<br>NBI: %{x:.1f} %<br>Tasa de referencia: %{y:.1f}<extra></extra>")
    }
    layout(estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[ind]], "por 1.000"), xtitulo = sprintf("Población con NBI (%%), censo %s", input$nbi_censo),
                  hover = "closest", margen = list(l = 48, r = 16, t = 30, b = 44)),
           xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, ticksuffix = " %"), legend = list(itemsizing = "constant"))
  })
  d_indices <- reactive({
    req(input$d_medida, input$d_ind)
    medidas <- if (input$d_medida == "educacion") c("educacion", "primario") else input$d_medida
    d <- indices[indices$medida %in% medidas & indices$indicador == input$d_ind, ]
    if (input$d_medida == "gini") d <- recortar(d, req(input$d_gini_per))
    d
  })
  output$d_indices <- renderPlotly({
    d <- d_indices()
    p <- plot_ly()
    if (input$d_medida != "gini") {
      a <- range(d$anio)
      p <- add_trace(p, x = a, y = c(0, 0), type = "scatter", mode = "lines",
                     line = list(color = COL$eje, dash = "dot"), hoverinfo = "skip", showlegend = FALSE)
    }
    for (k in unique(d$medida)) {
      a <- d[d$medida == k, ]
      tiene_ic <- all(is.finite(a$LI) & is.finite(a$LS))
      error_y <- if (tiene_ic) list(type = "data", symmetric = FALSE, array = pmax(0, a$LS - a$valor),
                                    arrayminus = pmax(0, a$valor - a$LI), color = rgba(COL$azul, 0.45))
      p <- add_trace(p, x = a$anio, y = a$valor, type = "scatter",
                     mode = if (k == "nbi") "markers" else "lines+markers",
                     name = if (k == "primario") "Primario incompleto" else if (k == "educacion") "Secundario incompleto" else names(MEDIDAS_DESIGUALDAD)[match(k, MEDIDAS_DESIGUALDAD)],
                     line = if (k != "nbi") linea(if (k == "primario") "#427882" else COL$azul, 2),
                     marker = punto(if (k == "primario") "#427882" else COL$azul, 6),
                     error_y = error_y, hovertemplate = "%{x} · %{y:.3f}")
    }
    estilo(p, ytitulo = if (input$d_medida == "gini") "Índice de Gini" else "Índice de concentración",
           leyenda = input$d_medida == "educacion")
  })
  output$d_nota <- renderUI({
    req(input$d_medida)
    p(class = "fuente", switch(input$d_medida,
      gini = "Gini ponderado por nacidos vivos en las 24 jurisdicciones, con IC del 95 %. Incluye 1980–2025.",
      nbi = "Las jurisdicciones se ordenan por el porcentaje de personas con NBI en cada censo. Un índice positivo indica mayor mortalidad donde el NBI es más alto. Los puntos muestran años censales e IC del 95 %.",
      educacion = "Cada año, las jurisdicciones se ordenan por el porcentaje de nacimientos de madres con secundaria incompleta o menos, entre aquellos con instrucción conocida. El primario incompleto es una medida de sensibilidad. Un valor positivo indica mayor mortalidad donde la escolaridad materna es menor. En 2025, la Ciudad de Buenos Aires tiene la instrucción sin especificar en el 92 % de los nacimientos: se la ubica según los casos conocidos."))
  })
  output$d_desc <- descarga("indices_desigualdad", d_indices)
  q_datos <- reactive(CUARTILES[[req(input$nbi_censo)]]$serie)
  output$q_sub <- renderText(sprintf("Provincias agrupadas en cuartiles según el porcentaje de población con NBI (censo %s)", req(input$nbi_censo)))
  output$q_provs_sub <- renderText(sprintf("Porcentaje de población con NBI según el censo %s, que define los cuartiles para toda la serie 2005–2025",
                                           req(input$nbi_censo)))
  output$q_graf <- renderPlotly({
    d <- recortar(q_datos(), input$q_per)
    validate(need(length(unique(d$anio)) >= 2, "Elegí un período de al menos dos años."))
    p <- plot_ly()
    et <- ETQ_CUARTIL
    for (k in names(et)) {
      s <- d[d$cuartil == k, ]
      p <- add_trace(p, x = s$anio, y = s[[req(input$q_ind)]], type = "scatter", mode = "lines", name = et[[k]],
                     line = linea(RAMPA_ORDINAL[[k]], 2.5), hovertemplate = "%{y:.1f}")
    }
    escala_y(estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[input$q_ind]], "por 1.000 nacidos vivos")), input$q_esc)
  })
  # provincias de cada cuartil, de mayor a menor NBI del censo elegido, con su porcentaje
  output$q_provs <- renderUI({
    censo <- req(input$nbi_censo); cp <- CUARTILES[[censo]]$prov
    q <- cp[order(cp$cuartil, -cp$pnbi), ]
    a <- do.call(rbind, lapply(split(q, q$cuartil), function(s)
      data.frame(cuartil = ETQ_CUARTIL[[s$cuartil[1]]], rango = sprintf("%s a %s %%", fnum(min(s$pnbi)), fnum(max(s$pnbi))),
                 provincias = paste(sprintf("%s (%s %%)", s$provincia, fnum(s$pnbi)), collapse = ", "))))
    HTML(.tabla_html(a, c("Cuartil", paste("NBI", censo), sprintf("Provincias (NBI %s)", censo))))
  })
  output$q_desc <- descarga("cuartiles_nbi", q_datos)

  # ---- Países --------------------------------------------------------------------
  col_pais <- reactiveVal(character(0))
  observe(col_pais(asignar_colores(isolate(col_pais()), input$i_sel, COL_CATEG[2:5])))
  i_datos <- reactive(igme[igme$indicador == input$i_ind, ])
  output$i_serie <- renderPlotly({
    d <- recortar(i_datos(), input$i_per); cols <- col_pais()
    validate(need(length(unique(d$anio)) >= 2, "Elegí un período de al menos dos años."))
    p <- plot_ly()
    for (pa in setdiff(unique(d$pais), c("Argentina", names(cols)))) {
      s <- d[d$pais == pa, ]
      p <- add_trace(p, x = s$anio, y = s$valor, type = "scatter", mode = "lines", name = pa, showlegend = FALSE,
                     line = linea("#d9d8d2", 1), hovertemplate = paste0(pa, ": %{y:.1f}<extra></extra>"))
    }
    for (pa in names(cols)) {
      s <- d[d$pais == pa, ]
      p <- add_trace(p, x = s$anio, y = s$valor, type = "scatter", mode = "lines", name = pa,
                     line = linea(cols[[pa]], 2.2), hovertemplate = paste0(pa, ": %{y:.1f}<extra></extra>"))
    }
    s <- d[d$pais == "Argentina", ]
    p <- add_trace(p, x = s$anio, y = s$valor, type = "scatter", mode = "lines", name = "Argentina", legendrank = 1,
                   line = linea(COL$azul, 3.2), hovertemplate = "Argentina: %{y:.1f}<extra></extra>")
    lim <- unname(stats::quantile(d$valor, 0.97))
    layout(estilo(p, hover = "closest", ytitulo = paste(NOMBRE_INDICADOR[[input$i_ind]], "por 1.000 nacidos vivos"),
                  margen = list(l = 48, r = 16, t = 30, b = 36)),
           yaxis = list(range = c(0, lim))) |>
      escala_y(input$i_esc)
  })
  output$i_tit_rank <- renderText(sprintf("Ranking de %s", input$i_anio))
  output$i_rank <- renderPlotly({
    d <- i_datos(); d <- d[d$anio == as.integer(input$i_anio), ]; d <- d[order(-d$valor), ]
    p <- plot_ly(d, x = ~valor, y = ~pais, type = "bar", orientation = "h",
                 marker = list(color = ifelse(d$pais == "Argentina", COL$azul, "#b7d3f6")),
                 text = fnum(d$valor), textposition = "outside", textfont = list(color = COL$tinta2, size = 11),
                 cliponaxis = FALSE, hovertemplate = "<b>%{y}</b><br>%{x:.1f} por 1.000 nacidos vivos<extra></extra>")
    p <- estilo(p, leyenda = FALSE, hover = "closest", margen = list(l = 8, r = 40, t = 8, b = 30))
    layout(p, bargap = 0.3,
           yaxis = list(categoryorder = "array", categoryarray = d$pais, showgrid = FALSE,
                        tickfont = list(color = COL$tinta2, size = 11.5)),
           xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, showline = FALSE, ticks = ""))
  })
  output$i_desc <- descarga("paises_un_igme", i_datos)

  # ---- Tendencias ----------------------------------------------------------------
  observeEvent(input$t_per, {
    updateNumericInput(session, "t_h", value = if (diff(input$t_per) + 1 < 30) 4 else 5)
  })
  observeEvent(input$t_met, {
    if (input$t_met == "jp_perm") updateRadioButtons(session, "t_vap", selected = "tramo")
    if (input$t_met == "jp_bic") updateRadioButtons(session, "t_vap", selected = "modelo")
  })
  output$t_guia <- renderUI({
    guia <- GUIAS_TENDENCIA[[req(input$t_met)]]
    pregunta_guia(guia[1], guia[2])
  })
  output$t_estado <- renderUI({
    m <- METODOS[[input$t_met]]
    cl <- switch(m$estado, "Por defecto" = "defecto", "Nuevo" = "nuevo", "otro")
    div(style = "margin:-.4rem 0 .8rem", span(class = paste("estado-metodo", cl), style = "margin-left:0", m$estado))
  })
  t_serie <- reactive({
    d <- tmi[tmi$cod == input$t_jur & tmi$anio >= input$t_per[1] & tmi$anio <= input$t_per[2], ]
    validate(need(nrow(d) >= 8, "Elegí un período de al menos 8 años."))
    list(x = d$anio, y = d[[input$t_ind]], def = d[[COL_DEF[[input$t_ind]]]], nv = d$nacidos_vivos,
         nombre = d$jurisdiccion[1])
  })
  num <- function(v, def) if (is.null(v) || is.na(v)) def else v
  t_res <- reactive({
    s <- t_serie()
    switch(input$t_met,
      baiperron = m_baiperron(s$x, s$y, h = num(input$t_h, 5)),
      jp_perm = withProgress(message = "Calculando permutaciones…", value = 0.5,
        m_joinpoint(s$x, s$y, num(input$t_maxjp, 3), num(input$t_minseg, 4), "permutaciones",
                    nperm = as.integer(input$t_nperm), vap = input$t_vap,
                    max_bonferroni = if (isTRUE(input$t_bonf)) 5 else NULL)),
      jp_bic = m_joinpoint(s$x, s$y, num(input$t_maxjp, 3), num(input$t_minseg, 4), if (is.null(input$t_bic)) "bic_nci" else input$t_bic,
                          vap = if (is.null(input$t_vap)) "modelo" else input$t_vap),
      recientes = m_quiebres_recientes(s$x, s$y, def = s$def),
      its = { i <- s$x >= 2005; m_its(s$x[i], s$def[i], s$nv[i], corte = as.integer(input$t_corte)) },
      manual = m_manual(s$x, s$y, suppressWarnings(as.numeric(strsplit(input$t_cortes, "[,; ]+")[[1]]))),
      lineal = m_loglineal(s$x, s$y))
  })
  t_titulo <- reactive({
    s <- t_serie(); sprintf("%s · %s, %d–%d", NOMBRE_INDICADOR[[input$t_ind]], s$nombre, min(s$x), max(s$x))
  })
  output$t_resumen <- renderUI({
    r <- t_res(); ul <- tail(r$tramos, 1L)
    validate(need(nrow(ul) > 0, paste(r$notas, collapse = " ")))
    tagList(
        div(class = "serie-tendencia", tags$b(t_titulo()), info_grafico("t_graf")),
        div(HTML(sprintf("Último tramo del método (<b>%d–%d</b>): VAP %s %s", ul$desde, ul$hasta,
                         fvap(ul$VAP, ul$LI, ul$LS),
                         chip_tendencia(if (tail(.clase_vista(r$tramos), 1L) %in% "DETENIDO") "DETENIDO" else ul$etiqueta)))))
  })
  output$t_graf <- renderPlotly({
    r <- t_res(); s <- t_serie()
    validate(need(nrow(r$tramos) > 0, ""))
    i <- s$x >= min(r$tramos$desde)
    escala_y(graf_tendencia(s$x[i], s$y[i], r, sombreado = req(input$t_sombreado)), input$t_esc)
  })
  output$t_tabla <- renderUI({
    r <- t_res()
    req(nrow(r$tramos) > 0)
    HTML(tabla_tramos_html(r$tramos, titulo = "Tramos del método"))
  })
  output$t_notas <- renderUI({
    r <- t_res()
    extra <- if (!is.null(r$detalle) && input$t_met == "jp_perm")
      sprintf("Pruebas realizadas: %s.", paste(sprintf("%d contra %d quiebres, p = %s (umbral %s): %s", r$detalle$H0, r$detalle$H1,
                                                      fp(r$detalle$p), formatC(r$detalle$alfa_corregido, format = "f", digits = 4, decimal.mark = ","),
                                                      r$detalle$decision), collapse = "; "))
    tags$ul(class = "notas-metodo", lapply(c(r$notas, extra, "VAP: variación anual porcentual. * p < 0,05."), tags$li))
  })
  output$t_desc <- downloadHandler(
    filename = function() "tendencia_resultado.csv",
    content = function(f) {
      r <- t_res(); d <- r$tramos[names(r$tramos) != "nivel"]
      escribir_csv(cbind(serie = rep(t_titulo(), nrow(d)), metodo = rep(r$metodo, nrow(d)), d), f)
    })

  t_comp <- reactive({
    s <- t_serie()
    withProgress(message = "Comparando métodos…", value = 0.5,
      comparar_metodos(s$x, s$y, s$def, h = if (length(s$x) < 30) 4 else 5))
  })
  output$t_comp <- renderPlotly(graf_comparacion(t_comp()))

  # Último tramo por provincia para el indicador y período seleccionados.
  t_actual <- reactive({
    per <- input$t_per; ind <- input$t_ind
    validate(need(diff(per) + 1 >= 8, "Elegí un período de al menos 8 años."))
    do.call(rbind, lapply(c("00", prov$cod), function(cd) {
      s <- tmi[tmi$cod == cd & tmi$anio >= per[1] & tmi$anio <= per[2], ]
      s <- s[order(s$anio), ]
      todos <- m_quiebres_recientes(s$anio, s[[ind]], def = s[[COL_DEF[[ind]]]])$tramos
      tr <- tail(todos, 1L)
      vista <- if (nrow(tr)) tail(.clase_vista(todos), 1L) else "SIN DATOS"
      if (!nrow(tr)) {
        tr <- tr[NA_integer_, ]
        tr$tendencia <- tr$etiqueta <- "SIN DATOS"
      }
      cbind(cod = cd, jurisdiccion = s$jurisdiccion[1], iso = s$iso[1], tr, vista = vista, stringsAsFactors = FALSE)
    }))
  })
  output$t_mapa <- renderPlotly({
    d <- t_actual()
    estado <- .etq_tend[d$vista]
    detalle <- ifelse(is.na(d$desde), estado,
                      sprintf("%d–%d · %s<br>VAP %s · p = %s", d$desde, d$hasta, estado,
                              fvap(d$VAP, d$LI, d$LS), fp(d$p)))
    d$txt <- sprintf("<b>%s</b><br>%s", d$jurisdiccion, detalle)
    d <- d[match(names(MAPA), d$iso), ]
    d$col <- unname(COL_SITUACION[d$vista])
    p <- plot_ly(source = "mapa_actual")
    for (i in seq_len(nrow(d))) {
      m <- MAPA[[i]]
      p <- add_trace(p, x = m$x, y = m$y, type = "scatter", mode = "lines", fill = "toself",
                     fillcolor = d$col[i], line = list(color = "#9aa1ab", width = 0.6), hoveron = "fills",
                     text = d$txt[i], hoverinfo = "text", name = d$jurisdiccion[i], showlegend = FALSE)
    }
    k <- which(d$iso == "AR-C")
    p <- add_trace(p, x = -58.44, y = mercator(-34.61), type = "scatter", mode = "markers",
                   marker = list(size = 13, color = d$col[k], line = list(color = "#9aa1ab", width = 1)),
                   text = d$txt[k], hoverinfo = "text", name = "CABA", showlegend = FALSE)
    p <- layout(p, xaxis = list(visible = FALSE, fixedrange = TRUE),
                yaxis = list(visible = FALSE, fixedrange = TRUE, scaleanchor = "x", scaleratio = 1),
                margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)",
                plot_bgcolor = "rgba(0,0,0,0)", hovermode = "closest", dragmode = FALSE,
                separators = ",.", font = list(family = FUENTE),
                hoverlabel = list(bgcolor = "#ffffff", bordercolor = COL$grilla, font = list(family = FUENTE, size = 13, color = COL$tinta)))
    mapa_actual_listo(TRUE)
    event_register(config(p, displayModeBar = FALSE, locale = "es"), "plotly_click")
  })
  mapa_actual_listo <- reactiveVal(FALSE)
  clic_actual <- reactive({ req(mapa_actual_listo()); event_data("plotly_click", source = "mapa_actual", priority = "event") })
  observeEvent(clic_actual(), {
    n <- clic_actual()$curveNumber[1]
    if (is.null(n) || is.na(n) || n > length(MAPA)) return()
    iso <- if (n == length(MAPA)) "AR-C" else names(MAPA)[n + 1]
    updateSelectInput(session, "t_jur", selected = prov$cod[prov$iso == iso])
    updateSelectInput(session, "t_met", selected = "recientes")
    nav_select("t_tab", "Resultado")
  })
  output$t_act_tabla <- renderUI({
    d <- t_actual()
    periodo <- ifelse(is.na(d$desde), "—", sprintf("%d–%d", d$desde, d$hasta))
    HTML(.tabla_html(data.frame(d$jurisdiccion, periodo, fvap(d$VAP, d$LI, d$LS), fp(d$p),
                                vapply(ifelse(d$vista %in% "DETENIDO", "DETENIDO", d$etiqueta), chip_tendencia, "")),
                     c("Jurisdicción", "Último tramo detectado", "VAP anual (IC 95 %)", "p", "Tendencia")))
  })
  output$t_act_desc <- downloadHandler(
    filename = function() "tendencia_por_provincia.csv",
    content = function(f) {
      d <- t_actual()
      escribir_csv(cbind(indicador = NOMBRE_INDICADOR[[input$t_ind]],
                         d[, c("jurisdiccion", "desde", "hasta", "n", "VAP", "LI", "LS", "p", "etiqueta")]), f)
    })
  t_comp_df <- reactive(do.call(rbind, lapply(t_comp(), resumen_metodo)))
  output$t_comp_tabla <- renderUI({
    cd <- t_comp_df()
    detenido <- vapply(t_comp(), function(r) isTRUE(tail(.clase_vista(r$tramos), 1L) == "DETENIDO"), TRUE)
    cd$tendencia[detenido] <- "DETENIDO"
    HTML(.tabla_html(data.frame(cd$metodo, cd$quiebres, sprintf("%d–%d", cd$ultimo_desde, cd$ultimo_hasta),
                                fvap(cd$VAP, cd$LI, cd$LS), vapply(cd$tendencia, chip_tendencia, "")),
                     c("Método", "Años de quiebre", "Último tramo", "VAP anual (IC 95 %)", "Tendencia")))
  })
  output$t_comp_desc <- downloadHandler(
    filename = function() "tendencia_comparacion_metodos.csv",
    content = function(f) {
      d <- do.call(rbind, lapply(t_comp(), function(r) cbind(serie = t_titulo(), metodo = r$metodo, r$tramos[names(r$tramos) != "nivel"])))
      escribir_csv(d, f)
    })
  output$t_informe <- downloadHandler(
    filename = function() "informe_tendencia.html",
    content = function(f) {
      r <- t_res(); s <- t_serie()
      i <- if (nrow(r$tramos)) s$x >= min(r$tramos$desde) else rep(TRUE, length(s$x))
      informe_html(f, "Análisis de tendencia de la mortalidad infantil", t_titulo(), s$x[i], s$y[i], r, input$t_met, t_comp())
    })

  # ---- Datos ---------------------------------------------------------------------
  base_datos <- function(k) {
    req(k, k %in% names(BASES))
    if (k == "oe") oe else if (k == "cuartiles") CUARTILES_BASE else leer(BASES[[k]]$archivo)
  }
  b_datos <- reactive(base_datos(input$b_base))
  output$b_desc <- renderUI({
    b <- BASES[[input$b_base]]
    div(style = "margin:.2rem 0 1rem", p(style = "margin-bottom:.2rem", b$desc), p(class = "fuente", "Fuente: ", b$fuente))
  })
  output$b_tabla <- DT::renderDT({
    d <- b_datos(); nums <- which(vapply(d, function(v) is.numeric(v) && any(v %% 1 != 0, na.rm = TRUE), TRUE))
    t <- DT::datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, language = LENG_DT, dom = "frtip"))
    if (length(nums)) DT::formatRound(t, nums, 2, dec.mark = ",", mark = "") else t
  })
  output$b_csv <- downloadHandler(filename = function() BASES[[input$b_base]]$archivo,
                                  content = function(f) escribir_csv(b_datos(), f))
  output$b_xlsx <- downloadHandler(filename = function() sub("csv$", "xlsx", BASES[[input$b_base]]$archivo),
                                   content = function(f) writexl::write_xlsx(b_datos(), f))
  r_datos <- reactive(reporte_datos(req(input$r_jur), tmi, situacion_actual, causas, cuart, cuart_prov, CENSO_NBI))
  nombre_reporte <- function(ext) {
    nom <- if (identical(input$r_jur, "00")) "argentina" else prov$jurisdiccion[prov$cod == input$r_jur]
    nom <- gsub("[^a-z0-9]+", "_", chartr("áéíóúüñ", "aeiouun", tolower(nom)))
    sprintf("mortalidad_infantil_%s_%d_%s.%s", nom, ULT, input$r_tipo, ext)
  }
  output$r_pdf <- downloadHandler(filename = function() nombre_reporte("pdf"), contentType = "application/pdf",
    content = function(f) withProgress(message = "Preparando el reporte", value = 0.4, reporte_pdf(f, r_datos(), req(input$r_tipo))))
  output$r_pptx <- downloadHandler(filename = function() nombre_reporte("pptx"),
    contentType = "application/vnd.openxmlformats-officedocument.presentationml.presentation",
    content = function(f) withProgress(message = "Preparando la presentación", value = 0.4, reporte_pptx(f, r_datos(), req(input$r_tipo))))
  output$b_todo <- downloadHandler(
    filename = function() "observatorio_mortalidad_infantil_bases.xlsx",
    content = function(f) writexl::write_xlsx(stats::setNames(lapply(names(BASES), base_datos), names(BASES)), f))
}

shinyApp(ui, server)
