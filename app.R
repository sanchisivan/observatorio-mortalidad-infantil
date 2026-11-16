# =============================================================================
#  Observatorio de Mortalidad Infantil en Argentina — aplicación Shiny
#
#  Ejecutar:  shiny::runApp("observatorio_tmi")
#  Paquetes:  shiny, bslib, plotly, DT, strucchange, jsonlite, writexl
#  Los archivos de R/ (métodos, gráficos, textos, utilidades) se cargan solos.
# =============================================================================
library(shiny)
library(bslib)
library(plotly)

VERSION <- "0.6 (noviembre de 2026)"

# ---- datos ---------------------------------------------------------------------
cod2 <- function(v) sprintf("%02d", as.integer(v))
leer <- function(f) {
  d <- utils::read.csv(file.path("data", f), fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  for (k in intersect(c("cod", "prov"), names(d))) d[[k]] <- cod2(d[[k]])   # conserva el cero inicial
  d
}

tmi <- leer("tmi_jurisdicciones_1980_2024.csv"); tmi$cod <- cod2(tmi$cod)
causas <- leer("causas_2005_2024.csv"); causas$cod <- cod2(causas$cod)
desig <- leer("desigualdad_2005_2024.csv")
cuart <- leer("cuartiles_nbi_2005_2024.csv")
cuart_prov <- leer("cuartiles_nbi_provincias.csv")
oe <- leer("observadas_esperadas_2020_2024.csv")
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
u <- nac[nac$anio == ULT, ]; p0 <- nac[nac$anio == ANIO0, ]
bp_nac <- m_baiperron(nac$anio, nac$TMI, h = 5)$tramos
tr_u <- bp_nac[nrow(bp_nac), ]; tr_a <- bp_nac[max(1, nrow(bp_nac) - 1), ]
t3 <- trienio(ULT, "TMI"); t3 <- t3[order(-t3$valor), ]
LENG_DT <- list(thousands = ".", decimal = ",", search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas", info = "_START_ a _END_ de _TOTAL_",
                infoEmpty = "Sin datos", zeroRecords = "Sin resultados", infoFiltered = "(de _MAX_)",
                paginate = list(previous = "Anterior", `next` = "Siguiente"))

# ---- interfaz ------------------------------------------------------------------
tema <- bs_theme(version = 5, primary = "#009F2F", secondary = "#333C4E", bg = "#ffffff", fg = "#2b3140",
                 base_font = font_collection("Lato", "system-ui", "-apple-system", "Segoe UI", "Roboto",
                                             "Helvetica Neue", "Arial", "sans-serif"),
                 "border-radius" = "0", "font-size-base" = "0.97rem", "link-color" = "#00802a")

# Logos institucionales opcionales: archivos colocados en www/logos
LOGOS <- list.files(file.path("www", "logos"), pattern = "\\.(svg|png|jpe?g)$", ignore.case = TRUE)
LOGO_ENCABEZADO <- LOGOS[grepl("^encabezado\\.", LOGOS, ignore.case = TRUE)]
LOGOS_PIE <- setdiff(LOGOS, LOGO_ENCABEZADO)

tarjeta <- function(titulo, sub = NULL, ..., pie = NULL, alto = NULL) {
  card(height = alto, full_screen = TRUE,
       card_header(titulo, if (!is.null(sub)) span(class = "sub", sub)),
       card_body(...), if (!is.null(pie)) card_footer(pie))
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
    div(div(class = "antetitulo", sprintf("Argentina · %d–%d", ANIO0, ULT)),
        h1("La mortalidad infantil en la Argentina, ", tags$b("en datos abiertos")),
        p(class = "bajada", "Estadísticas públicas de todo el país, para consultar y descargar.")),
    div(class = "hero-cifra",
        div(class = "num", fnum(u$TMI)),
        div(class = "txt", sprintf("muertes de menores de un año por cada 1.000 nacidos vivos en %d", ULT)))
  ),
  div(class = "cifras",
    cifra(fnum(u$TMI), sprintf("Mortalidad infantil, %d", ULT), "por 1.000 nacidos vivos", "tmi"),
    cifra(fnum(u$TMN), "Mortalidad neonatal", "primeros 27 días de vida", "tmn"),
    cifra(fnum(u$TMPN), "Mortalidad posneonatal", "de 28 días a 11 meses", "tmpn"),
    cifra(fent(u$def_infantiles), "Defunciones de menores de un año", sprintf("sobre %s nacidos vivos", fent(u$nacidos_vivos)), "neutra")
  ),
  layout_columns(col_widths = c(7, 5),
    tarjeta(sprintf("De %s a %s por mil en %d años", fnum(p0$TMI), fnum(u$TMI), ULT - ANIO0),
            "Tasas por 1.000 nacidos vivos. Argentina, total país",
            plotlyOutput("ini_serie", height = "340px"),
            pie = "Fuente: DEIS, Ministerio de Salud de la Nación. Dato preliminar de 2025: 8,0 por 1.000 (Ministerio de Salud, 4 de noviembre de 2026)."),
    tarjeta("En pocas palabras", NULL,
      tags$ul(class = "claves",
        tags$li(span(class = "dato", sprintf("−%s %%", fnum((1 - u$TMI / p0$TMI) * 100, 0))),
                span(class = "texto", sprintf("bajó la mortalidad infantil entre %d y %d.", ANIO0, ULT))),
        tags$li(span(class = "dato", sprintf("%d–%d", tr_u$desde, tr_u$hasta)),
                span(class = "texto", if (tr_u$tendencia == "ESTABLE")
                  sprintf("la tasa dejó de descender: cambia %s %% por año (IC 95 %% %s a %s). Entre %d y %d bajaba %s %% por año.",
                          fsig(tr_u$VAP), fsig(tr_u$LI), fsig(tr_u$LS), tr_a$desde, tr_a$hasta, fnum(abs(tr_a$VAP)))
                  else sprintf("la tasa cambia %s %% por año (IC 95 %% %s a %s).", fsig(tr_u$VAP), fsig(tr_u$LI), fsig(tr_u$LS)))),
        tags$li(span(class = "dato", sprintf("%s de 10", fnum(u$def_neonatales / u$def_infantiles * 10, 0))),
                span(class = "texto", "defunciones infantiles ocurren en el primer mes de vida (período neonatal).")),
        tags$li(span(class = "dato", sprintf("×%s", fnum(t3$valor[1] / t3$valor[nrow(t3)]))),
                span(class = "texto", sprintf("es la diferencia entre la provincia con la tasa más alta (%s, %s) y la más baja (%s, %s) en %d–%d.",
                                              t3$jurisdiccion[1], fnum(t3$valor[1]), t3$jurisdiccion[nrow(t3)], fnum(t3$valor[nrow(t3)]), ULT - 2, ULT)))
      ))
  ),
  h2(class = "seccion", "¿Qué es la mortalidad infantil y por qué importa?"),
  p(class = "seccion-bajada", "Es uno de los indicadores más usados en el mundo para conocer el estado de salud de una población y las condiciones en que vive."),
  layout_columns(col_widths = c(4, 4, 4), class = "explica",
    card(card_body(h3("Qué mide"),
      p("La tasa de mortalidad infantil es el número de niños y niñas que mueren antes de cumplir un año por cada 1.000 nacidos vivos, en un lugar y un año determinados."),
      p("Se calcula con los registros de nacimientos y defunciones (estadísticas vitales) y se asigna al lugar donde vive la madre, no al lugar donde ocurrió la muerte."))),
    card(card_body(h3("Por qué importa"),
      p("Refleja a la vez las condiciones de vida de las familias, el acceso a los servicios de salud y la calidad de la atención del embarazo, el parto y el recién nacido."),
      p("Gran parte de estas muertes puede evitarse. Los Objetivos de Desarrollo Sostenible proponen, para 2030, poner fin a las muertes evitables de recién nacidos y de menores de cinco años (meta 3.2)."))),
    card(card_body(h3("Sus dos componentes"),
      p("La mortalidad neonatal (primeros 27 días) depende sobre todo de la salud de la madre y de la atención del embarazo, el parto y el recién nacido. La posneonatal (de 28 días a 11 meses) es más sensible a las condiciones de vida."),
      div(class = "barra-partes",
          div(style = sprintf("background:%s;width:%.0f%%", COL_INDICADOR[["TMN"]], u$def_neonatales / u$def_infantiles * 100),
              sprintf("Neonatal %s %%", fnum(u$def_neonatales / u$def_infantiles * 100, 0))),
          div(style = sprintf("background:%s;flex:1", COL_INDICADOR[["TMPN"]]),
              sprintf("Posneonatal %s %%", fnum(u$def_posneonatales / u$def_infantiles * 100, 0)))),
      div(class = "barra-leyenda", span("Nacimiento"), span("28 días"), span("1 año")),
      p(class = "fuente", sprintf("Distribución de las defunciones infantiles de %d.", ULT))))
  ),
  h2(class = "seccion", "Explorar"),
  div(class = "accesos",
    acceso("ir_arg", "Argentina", "Evolución, causas y qué pasó desde 2020.", "t-verde"),
    acceso("ir_prov", "Provincias", "Mapa, ranking y evolución de cada jurisdicción.", "t-petroleo"),
    acceso("ir_tend", "Tendencias", "Análisis estadístico con distintos métodos.", "t-pizarra"),
    acceso("ir_pais", "Países", "La Argentina en el contexto de América.", "t-lima"))
)

panel_argentina <- div(class = "contenedor",
  navset_card_tab(id = "arg_tab",
    nav_panel("Evolución",
      div(class = "filtros internos",
        radioButtons("a_modo", "Mostrar", inline = TRUE,
                     c("Tasas por 1.000 nacidos vivos" = "tasa", "Defunciones" = "def", "Nacidos vivos" = "nv")),
        deslizador("a_per", ANIO0, ULT),
        boton_descarga("a_desc")),
      plotlyOutput("a_serie", height = "420px"),
      p(class = "fuente", "Fuente: DEIS, Ministerio de Salud de la Nación. Total país.")),
    nav_panel("Causas",
      h3(class = "subseccion", style = "margin-top:.6rem", "¿De qué mueren los niños y niñas menores de un año?"),
      p(class = "subseccion-bajada", "Cada defunción se registra con la causa que la originó. Para poder compararlas, las causas se agrupan en siete grandes grupos. Elegí un lugar y un año para ver cuánto pesa cada uno."),
      div(class = "filtros internos",
        selectInput("c_jur", "Lugar", OP_JUR, width = "260px"),
        sel_anio("c_anio", "Año", min(causas$anio), max(causas$anio)),
        boton_descarga("c_desc")),
      uiOutput("c_frase"),
      uiOutput("c_tarjetas"),
      p(class = "fuente", "En cada tarjeta: el porcentaje es la parte de las defunciones del año elegido que corresponde a ese grupo; el gráfico chico muestra cómo cambió su tasa entre 2005 y 2024 (el punto marca el año elegido)."),
      h3(class = "subseccion", "Comparar la evolución de las causas"),
      p(class = "subseccion-bajada", "La tasa indica cuántas defunciones por esa causa hubo por cada 1.000 nacidos vivos: permite comparar años con distinta cantidad de nacimientos."),
      div(class = "filtros internos",
        radioButtons("c_modo", "Mostrar", inline = TRUE, c("Tasa por 1.000 nacidos vivos" = "tasa", "Número de defunciones" = "def")),
        deslizador("c_per", min(causas$anio), max(causas$anio))),
      plotlyOutput("c_serie", height = "420px"),
      p(class = "fuente", "Fuente: DEIS, Ministerio de Salud de la Nación, 2005–2024. Clasificación Internacional de Enfermedades, 10.ª revisión (CIE-10).")),
    nav_panel("Desde 2020",
      div(class = "filtros internos",
        radioButtons("o_ind", "Indicador", inline = TRUE, OP_IND),
        boton_descarga("o_desc")),
      layout_columns(col_widths = c(7, 5),
        div(plotlyOutput("o_graf", height = "380px")),
        div(h3(class = "subseccion", style = "margin-top:0", "¿Hubo más muertes que las esperadas?"),
            p(class = "subseccion-bajada", "La línea muestra cuántas defunciones se habrían registrado si la tasa hubiera seguido bajando al ritmo de 2005–2019; la franja es el intervalo de predicción del 95 %. Los puntos son las defunciones registradas."),
            div(class = "tabla-tramos", uiOutput("o_tabla")))),
      p(class = "fuente", "Elaboración propia con datos de la DEIS. Modelo cuasi-Poisson ajustado a 2005–2019."))
  )
)

panel_provincias <- div(class = "contenedor",
  div(class = "filtros",
    selectInput("p_ind", "Indicador", OP_IND, width = "230px"),
    sel_anio("p_anio", "Año", ANIO0, ULT),
    div(class = "pila-casillas", checkboxInput("p_tri", "Promedio de tres años (más estable)", TRUE),
        checkboxInput("p_fija", "Misma escala de color para todos los años", FALSE))),
  layout_columns(col_widths = c(5, 7),
    tarjeta(textOutput("p_tit_mapa", inline = TRUE), "Tasa por 1.000 nacidos vivos. Clic en una provincia para ver su evolución",
            plotlyOutput("p_mapa", height = "560px"),
            pie = "Cartografía: Natural Earth."),
    tarjeta("Ranking de jurisdicciones", "De mayor a menor tasa. La línea marca el valor del país",
            plotlyOutput("p_rank", height = "560px"))),
  tarjeta("Evolución por provincia", "Hasta cuatro jurisdicciones, comparadas con el total del país",
    div(class = "filtros internos",
      selectizeInput("p_sel", "Jurisdicciones", stats::setNames(prov$cod, prov$jurisdiccion), multiple = TRUE,
                     selected = c("82", "34"), options = list(maxItems = 4, plugins = list("remove_button")), width = "440px"),
      deslizador("p_per", ANIO0, ULT),
      boton_descarga("p_desc", "Descargar todas las provincias (CSV)")),
    plotlyOutput("p_serie", height = "380px"),
    pie = "En provincias con pocos nacimientos la tasa anual varía mucho de un año a otro por azar: conviene mirar la tendencia y no un año aislado."),
  tarjeta("Tabla", NULL, DT::DTOutput("p_tabla", fill = FALSE))
)

panel_desigualdad <- div(class = "contenedor",
  layout_columns(col_widths = c(7, 5),
    tarjeta("La brecha entre provincias", "Tasa de mortalidad infantil más alta y más baja de cada año y total del país",
            div(class = "filtros internos", deslizador("d_per", ANIO0, ULT)),
            plotlyOutput("d_brecha", height = "340px")),
    tarjeta("¿Se achica la desigualdad?", "Razón entre la tasa más alta y la más baja, e índice de Gini entre provincias",
            div(class = "filtros internos", deslizador("d_per2", min(desig$anio), max(desig$anio))),
            plotlyOutput("d_razon", height = "160px"), plotlyOutput("d_gini", height = "160px"),
            pie = "Gini: 0 = todas las provincias con la misma tasa; valores mayores, más desigualdad.")),
  tarjeta("Mortalidad infantil y pobreza estructural", "Provincias agrupadas en cuartiles según el porcentaje de población con necesidades básicas insatisfechas (NBI, censo 2010)",
    div(class = "filtros internos",
        radioButtons("q_ind", "Indicador", inline = TRUE, OP_IND),
        deslizador("q_per", min(cuart$anio), max(cuart$anio)),
        boton_descarga("q_desc")),
    layout_columns(col_widths = c(8, 4),
      plotlyOutput("q_graf", height = "360px"),
      div(class = "tabla-tramos", uiOutput("q_provs"))),
    pie = "Fuente: DEIS e INDEC. C1 = provincias con menor NBI; C4 = provincias con mayor NBI.")
)

panel_paises <- div(class = "contenedor",
  div(class = "filtros",
    radioButtons("i_ind", "Indicador", inline = TRUE, c("Mortalidad infantil" = "TMI", "Mortalidad neonatal" = "TMN")),
    selectizeInput("i_sel", "Comparar la Argentina con", setdiff(OP_PAISES, "Argentina"), multiple = TRUE,
                   selected = c("Chile", "Uruguay", "Brasil"), options = list(maxItems = 4, plugins = list("remove_button")), width = "400px"),
    boton_descarga("i_desc")),
  layout_columns(col_widths = c(7, 5),
    tarjeta("La Argentina y otros países de América", "Tasa por 1.000 nacidos vivos. En gris, el resto de los países",
            div(class = "filtros internos", deslizador("i_per", min(igme$anio), max(igme$anio))),
            plotlyOutput("i_serie", height = "480px")),
    tarjeta(textOutput("i_tit_rank", inline = TRUE), "Tasa por 1.000 nacidos vivos, de menor a mayor",
            div(class = "filtros internos", sel_anio("i_anio", "Año", min(igme$anio), max(igme$anio))),
            plotlyOutput("i_rank", height = "480px"))),
  p(class = "fuente", "Fuente: Grupo Interinstitucional de las Naciones Unidas para la Estimación de la Mortalidad en la Niñez (UN IGME), consulta del 6 de octubre de 2026. Son estimaciones armonizadas para comparar países: no coinciden exactamente con las cifras oficiales de la DEIS que se usan en el resto del observatorio. Incluye 27 países de América.")
)

panel_tendencias <- div(class = "contenedor",
  layout_sidebar(fillable = FALSE, border = FALSE,
    sidebar = sidebar(width = 330, open = "always", bg = "#ffffff",
      selectInput("t_jur", "Jurisdicción", OP_JUR),
      selectInput("t_ind", "Indicador", OP_IND),
      deslizador("t_per", ANIO0, ULT, ancho = "100%"),
      selectInput("t_met", "Método", OPCIONES_METODO, selected = "baiperron"),
      uiOutput("t_estado"),
      conditionalPanel("input.t_met == 'baiperron'",
        numericInput("t_h", "Mínimo de años por tramo (h)", 5, 3, 10, 1)),
      conditionalPanel("input.t_met == 'jp_perm' || input.t_met == 'jp_bic'",
        numericInput("t_maxjp", "Máximo de quiebres", 3, 1, 4, 1),
        numericInput("t_minseg", "Mínimo de años por tramo", 4, 2, 8, 1),
        radioButtons("t_vap", "VAP de cada tramo", c("Regresión por período (Bossio et al. 2020)" = "tramo",
                                                    "Pendientes del modelo continuo" = "modelo"))),
      conditionalPanel("input.t_met == 'jp_perm'",
        selectInput("t_nperm", "Permutaciones", c("999 (rápido)" = 999, "4.499 (como en 2020)" = 4499)),
        checkboxInput("t_bonf", "Corrección de Bonferroni para un máximo de 5 quiebres (valor por defecto del programa Joinpoint)", TRUE)),
      conditionalPanel("input.t_met == 'jp_bic'",
        radioButtons("t_bic", "Criterio", c("BIC del programa Joinpoint" = "bic_nci", "BIC sin contar la ubicación (más permisivo)" = "bic_simple"))),
      conditionalPanel("input.t_met == 'its'",
        sel_anio("t_corte", "Año de corte", 2010, ULT - 2, 2020),
        helpText("Usa los datos desde 2005.")),
      conditionalPanel("input.t_met == 'manual'",
        textInput("t_cortes", "Años de corte (separados por coma)", "1994, 2006"))
    ),
    navset_card_tab(id = "t_tab",
      nav_panel("Resultado",
        uiOutput("t_resumen"),
        plotlyOutput("t_graf", height = "430px"),
        div(class = "tabla-tramos", uiOutput("t_tabla")),
        uiOutput("t_notas"),
        div(style = "display:flex;gap:.6rem;flex-wrap:wrap;margin-top:1rem",
            boton_descarga("t_desc", "Descargar resultado (CSV)"),
            downloadButton("t_informe", "Descargar informe con explicación (HTML)", class = "btn-sm btn-primary btn-descarga"))),
      nav_panel("Comparar métodos",
        p(class = "subseccion-bajada", "La misma serie analizada con cada método, con sus parámetros habituales. Cada fila es un método y cada segmento, un tramo de tendencia. Cuando los métodos coinciden, el resultado es robusto; cuando no, conviene ser prudente con las conclusiones."),
        plotlyOutput("t_comp", height = "360px"),
        div(class = "tabla-tramos", uiOutput("t_comp_tabla")),
        div(style = "margin-top:1rem", boton_descarga("t_comp_desc", "Descargar comparación (CSV)"))),
      nav_panel("Situación actual",
        p(class = "subseccion-bajada", "Qué está pasando ahora en cada jurisdicción: el tramo más reciente según las rachas de signo, para el indicador y el período elegidos. Clic en una provincia para ver todos sus tramos."),
        layout_columns(col_widths = c(5, 7),
          div(plotlyOutput("t_mapa", height = "540px"),
              div(class = "leyenda-situacion", lapply(names(COL_SITUACION), function(k)
                span(tags$i(style = paste0("background:", COL_SITUACION[[k]])), .etq_tend[[k]])))),
          div(class = "tabla-tramos compacta", uiOutput("t_act_tabla"))),
        p(class = "fuente", style = "margin-top:.8rem", "Descenso y aumento: tramos de 3 años o más con p < 0,05. n.s.: una misma dirección, sin significación estadística. Breve: tramo de 2 años. Estable: la tasa alterna subas y bajas. Cartografía: Natural Earth."),
        div(style = "margin-top:.6rem", boton_descarga("t_act_desc", "Descargar situación actual (CSV)"))),
      nav_panel("¿En qué se diferencian?",
        p(class = "subseccion-bajada", "El método por defecto es el del manuscrito en preparación. Las rachas de signo son el método nuevo desarrollado por el equipo. Los demás permiten comparar los resultados con otros criterios."),
        lapply(names(METODOS), ficha_metodo))
    )
  )
)

panel_datos <- div(class = "contenedor",
  tarjeta("Bases de datos", "Todas provienen de fuentes públicas y pueden descargarse y reutilizarse citando la fuente",
    div(class = "filtros internos",
      selectInput("b_base", "Base", stats::setNames(names(BASES), vapply(BASES, function(b) b$titulo, "")), width = "560px"),
      boton_descarga("b_csv", "CSV"), boton_descarga("b_xlsx", "Excel"),
      boton_descarga("b_todo", "Todas las bases (Excel)")),
    uiOutput("b_desc"),
    DT::DTOutput("b_tabla", fill = FALSE))
)

panel_metodologia <- div(class = "contenedor", style = "max-width:920px",
  accordion(open = "Fuentes de datos", multiple = TRUE,
    accordion_panel("Fuentes de datos",
      p("Todos los datos son públicos, agregados y anónimos."),
      tags$ul(
        tags$li(tags$b("Nacidos vivos y defunciones: "), "Dirección de Estadísticas e Información de Salud (DEIS), Ministerio de Salud de la Nación. Estadísticas vitales (anuarios y datos abiertos), 1980–2024, por jurisdicción de residencia de la madre. La serie nacional corresponde al total del país."),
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
        tags$li(tags$b("Tendencia «estable»: "), "no se detecta un cambio estadísticamente significativo (p ≥ 0,05); no quiere decir que la tasa sea constante."))),
    accordion_panel("Grupos de causas de defunción",
      lapply(names(CAUSAS), function(k) div(class = "metodo-ficha", h4(CAUSAS[[k]]$nombre), p(CAUSAS[[k]]$texto), p(class = "ref", CAUSAS[[k]]$cie)))),
    accordion_panel("Métodos de análisis de tendencia", lapply(names(METODOS), ficha_metodo)),
    accordion_panel("Limitaciones",
      tags$ul(
        tags$li("Las tasas de provincias con pocos nacimientos fluctúan mucho por azar. Para mapas y rankings se ofrece el promedio de tres años."),
        tags$li("La calidad y la cobertura del registro de nacimientos y defunciones variaron en el tiempo y entre jurisdicciones."),
        tags$li("Los valores p de los análisis de tendencia son orientativos cuando los cortes se eligen mirando los mismos datos."),
        tags$li("La implementación del test de permutaciones de Joinpoint es propia; para publicaciones se recomienda verificar con el programa del National Cancer Institute."))),
    accordion_panel("Referencias", tags$ol(lapply(REFERENCIAS, tags$li))))
)

contacto_item <- function(titulo, ...) div(class = "contacto-item", div(class = "contacto-item-titulo", titulo), p(...))
contacto_org <- function(titulo, texto, enlaces) {
  div(class = "contacto-item", div(class = "contacto-item-titulo", titulo), p(texto),
      div(class = "contacto-enlaces", lapply(names(enlaces), function(n)
        tags$a(href = enlaces[[n]], target = "_blank", rel = "noopener", n))))
}

panel_contacto <- div(class = "contenedor",
  div(class = "contacto-cabecera",
    div(class = "antetitulo", "Observatorio de Mortalidad Infantil"),
    h1("Contacto, desarrollo e instituciones"),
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
      div(class = "contacto-persona",
        p(class = "contacto-nombre", "Dr. Juan Carlos Bossio"),
        p("Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni» (ANLIS) · Cátedra de Epidemiología y Salud Pública, FBCB-UNL.")),
      div(class = "contacto-persona",
        p(class = "contacto-nombre", "Dr. Iván Sanchis"),
        p("Facultad de Bioquímica y Ciencias Biológicas, FBCB-UNL.")),
      div(class = "contacto-consultas",
        div(class = "contacto-kicker", "Consultas y sugerencias"),
        p(style = "margin-bottom:0", "Para consultas, sugerencias o comentarios sobre el observatorio, escribinos a ",
          tags$a(href = "mailto:sanchisivan@fbcb.unl.edu.ar", "sanchisivan@fbcb.unl.edu.ar"), " o a ",
          tags$a(href = "mailto:jcbossio29@gmail.com", "jcbossio29@gmail.com"), "."))))),
  card(card_body(class = "contacto-tarjeta",
    div(class = "contacto-kicker", "Aspectos técnicos"),
    h2("Componentes principales de la plataforma"),
    div(class = "contacto-grilla",
      contacto_item("Datos públicos y descargables", "Series de la DEIS, el INDEC y UN IGME, disponibles en CSV y Excel."),
      contacto_item("Provincias y desigualdad", "Mapa, ranking y evolución por jurisdicción; brecha entre provincias y cuartiles de NBI."),
      contacto_item("Análisis de tendencias", "Puntos de quiebre y variación anual porcentual con distintos métodos, comparación e informe descargable."),
      contacto_item("Código abierto", "Aplicación desarrollada en R Shiny. Código disponible en ",
                    tags$a(href = "https://github.com/sanchisivan/observatorio-mortalidad-infantil", target = "_blank", rel = "noopener", "GitHub"))))),
  h2(class = "seccion", "Instituciones participantes"),
  div(class = "contacto-grilla contacto-orgs",
    contacto_org("FBCB-UNL", "Cátedra de Epidemiología y Salud Pública, Facultad de Bioquímica y Ciencias Biológicas, Universidad Nacional del Litoral.",
                 c("Epidemiología y Salud Pública en la FBCB" = "https://www.fbcb.unl.edu.ar/investigacion/epidemiologia-y-salud-publica/")),
    contacto_org("INER «Dr. Emilio Coni» · ANLIS · Ministerio de Salud",
                 "Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni», con sede en Santa Fe, de la Administración Nacional de Laboratorios e Institutos de Salud «Dr. Carlos G. Malbrán» (ANLIS), Ministerio de Salud de la Nación.",
                 c("Sitio INER" = "https://www.anlis.gob.ar/iner/", "Sitio ANLIS" = "https://www.argentina.gob.ar/salud/anlis"))),
  p(class = "fuente", style = "margin-top:1.2rem", "Antecedente: Bossio JC, Sanchis I, Herrero MB, Armando GA, Arias SJ. Mortalidad infantil y desigualdades sociales en Argentina, 1980-2017. Rev Panam Salud Publica. 2020;44:e127. · Versión ", VERSION)
)

ui <- page_navbar(
  title = tagList(
    if (length(LOGO_ENCABEZADO)) tags$img(class = "marca-logo", src = file.path("logos", LOGO_ENCABEZADO[1]), alt = ""),
    span(class = "marca-texto", span("Observatorio de Mortalidad Infantil"),
         span("Cátedra de Epidemiología y Salud Pública, FBCB-UNL"))),
  window_title = "Observatorio de Mortalidad Infantil · Argentina",
  id = "nav", theme = tema, lang = "es", fillable = FALSE, bg = "#ffffff", inverse = FALSE,
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "estilos.css")),
    div(class = "aviso-proto", "Prototipo en desarrollo: contenidos y resultados sujetos a revisión.")),
  footer = div(class = "pie", div(class = "pie-interior",
    div(tags$b("Observatorio de Mortalidad Infantil"),
        "Cátedra de Epidemiología y Salud Pública, FBCB-UNL · INER «Dr. Emilio Coni» (ANLIS)", tags$br(),
        "Datos: DEIS, INDEC y UN IGME · Versión ", VERSION),
    if (length(LOGOS_PIE)) div(class = "pie-logos", lapply(LOGOS_PIE, function(f)
      tags$img(src = file.path("logos", f), alt = tools::file_path_sans_ext(f)))))),
  nav_panel("Inicio", value = "inicio", panel_inicio),
  nav_panel("Argentina", value = "argentina", panel_argentina),
  nav_panel("Provincias", value = "provincias", panel_provincias),
  nav_panel("Tendencias", value = "tendencias", panel_tendencias),
  nav_panel("Desigualdad", value = "desigualdad", panel_desigualdad),
  nav_panel("Países", value = "paises", panel_paises),
  nav_spacer(),
  nav_panel("Datos", value = "datos", panel_datos),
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
  for (k in c("TMI", "TMN", "TMPN"))
    p <- add_trace(p, y = d[[k]], type = "scatter", mode = "lines", name = NOMBRE_INDICADOR[[k]],
                   line = linea(COL_INDICADOR[[k]], 2.5), hovertemplate = "%{y:.1f}")
  ult <- d[nrow(d), ]
  et <- lapply(c("TMI", "TMN", "TMPN"), function(k) list(
    x = ult$anio, y = ult[[k]], xanchor = "left", xshift = 8, showarrow = FALSE,
    text = sprintf("%s %s", c(TMI = "Infantil", TMN = "Neonatal", TMPN = "Posneonatal")[[k]], fnum(ult[[k]])),
    font = list(size = 12, color = COL$tinta2)))
  layout(estilo(p, margen = list(l = 40, r = 112, t = 8, b = 36)), annotations = et,
         xaxis = list(range = c(min(d$anio) - 0.5, max(d$anio) + 0.5)))
}

server <- function(input, output, session) {
  ir <- function(id, destino) observeEvent(input[[id]], nav_select("nav", destino))
  ir("ir_arg", "argentina"); ir("ir_prov", "provincias"); ir("ir_pais", "paises"); ir("ir_tend", "tendencias")
  descarga <- function(nombre, datos) downloadHandler(
    filename = function() paste0(nombre, ".csv"), content = function(f) escribir_csv(datos(), f))

  # ---- Inicio y Argentina -------------------------------------------------------
  output$ini_serie <- renderPlotly(graf_tres_tasas(nac))
  a_datos <- reactive(recortar(nac, input$a_per))
  output$a_serie <- renderPlotly({
    d <- a_datos()
    validate(need(nrow(d) >= 2, "Elegí un período de al menos dos años."))
    if (input$a_modo == "tasa") return(graf_tres_tasas(d))
    if (input$a_modo == "nv") {
      p <- add_trace(plot_ly(d, x = ~anio), y = ~nacidos_vivos, type = "scatter", mode = "lines", name = "Nacidos vivos",
                     line = linea(COL$azul, 2.5), fill = "tozeroy", fillcolor = rgba(COL$azul, 0.10),
                     hovertemplate = "%{y:,.0f} nacidos vivos<extra></extra>")
      return(estilo(p, ytitulo = "Nacidos vivos", leyenda = FALSE))
    }
    p <- plot_ly(d, x = ~anio)
    p <- add_trace(p, y = ~def_infantiles, type = "scatter", mode = "lines", name = "Total de menores de un año",
                   line = linea(COL_INDICADOR[["TMI"]], 2.5), hovertemplate = "%{y:,.0f}")
    p <- add_trace(p, y = ~def_neonatales, type = "scatter", mode = "lines", name = "Neonatales",
                   line = linea(COL_INDICADOR[["TMN"]], 2.5), hovertemplate = "%{y:,.0f}")
    p <- add_trace(p, y = ~def_posneonatales, type = "scatter", mode = "lines", name = "Posneonatales",
                   line = linea(COL_INDICADOR[["TMPN"]], 2.5), hovertemplate = "%{y:,.0f}")
    estilo(p, ytitulo = "Defunciones")
  })
  output$a_desc <- descarga("argentina_mortalidad_infantil", a_datos)

  # Causas: peso de cada grupo en el año elegido y evolución de su tasa
  c_datos <- reactive(causas[causas$cod == input$c_jur, ])
  c_del_anio <- reactive({
    d <- c_datos(); d <- d[d$anio == as.integer(input$c_anio), ]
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
  output$c_serie <- renderPlotly({
    d <- recortar(c_datos(), input$c_per); v <- if (input$c_modo == "tasa") "tasa" else "defunciones"
    validate(need(length(unique(d$anio)) >= 2, "Elegí un período de al menos dos años."))
    p <- plot_ly()
    for (k in names(CAUSAS)) {
      s <- d[d$causa_cod == k, ]; s <- s[order(s$anio), ]
      p <- add_trace(p, x = s$anio, y = s[[v]], type = "scatter", mode = "lines", name = CAUSAS[[k]]$corto,
                     line = linea(COL_CAUSA[[k]], 2.2),
                     hovertemplate = if (v == "tasa") "%{y:.2f}" else "%{y:,.0f}")
    }
    layout(estilo(p, ytitulo = if (v == "tasa") "Defunciones por 1.000 nacidos vivos" else "Defunciones"),
           legend = list(orientation = "h", x = 0, y = -0.12))
  })
  output$c_desc <- descarga("causas_mortalidad_infantil", c_datos)

  o_datos <- reactive(oe[oe$grupo == "Argentina" & oe$serie == input$o_ind, ])
  output$o_graf <- renderPlotly({
    d <- o_datos()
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
    HTML(.tabla_html(data.frame(d$anio, fent(d$observadas), fent(d$esperadas),
                                sprintf("%s a %s", fent(d$PI_LI), fent(d$PI_LS)), fnum(d$razon_OE, 2)),
                     c("Año", "Observadas", "Esperadas", "IP 95 %", "Razón O/E")))
  })
  output$o_desc <- descarga("observadas_esperadas", o_datos)

  # ---- Provincias ---------------------------------------------------------------
  p_anio <- reactive(as.integer(input$p_anio))
  p_trienio <- reactive(isTRUE(input$p_tri) && p_anio() - 2 >= ANIO0)
  p_valores <- reactive({
    ind <- input$p_ind; a <- p_anio()
    if (p_trienio()) return(trienio(a, ind))
    s <- tmi[tmi$anio == a & tmi$cod != "00", ]
    data.frame(cod = s$cod, def = s[[COL_DEF[[ind]]]], nv = s$nacidos_vivos, valor = s[[ind]],
               jurisdiccion = s$jurisdiccion, iso = s$iso, region = s$region)
  })
  p_periodo <- reactive(if (p_trienio()) sprintf("%d–%d", p_anio() - 2, p_anio()) else as.character(p_anio()))
  p_pais <- reactive({
    s <- nac[nac$anio %in% (if (p_trienio()) (p_anio() - 2):p_anio() else p_anio()), ]
    sum(s[[COL_DEF[[input$p_ind]]]]) / sum(s$nacidos_vivos) * 1000
  })
  output$p_tit_mapa <- renderText(sprintf("%s, %s", NOMBRE_INDICADOR[[input$p_ind]], p_periodo()))
  output$p_mapa <- renderPlotly({
    d <- p_valores()
    rango <- if (isTRUE(input$p_fija)) c(0, unname(stats::quantile(tmi[[input$p_ind]][tmi$cod != "00"], 0.98, na.rm = TRUE))) else range(d$valor)
    d$txt <- sprintf("<b>%s</b><br>%s por 1.000 nacidos vivos<br>%s defunciones · %s nacidos vivos",
                     d$jurisdiccion, fnum(d$valor), fent(d$def), fent(d$nv))
    d <- d[match(names(MAPA), d$iso), ]
    d$col <- color_valor(d$valor, rango)
    p <- plot_ly(source = "mapa")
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
    event_register(config(p, displayModeBar = FALSE, locale = "es"), "plotly_click")
  })
  clic_mapa <- reactive({ req(input$nav == "provincias"); suppressWarnings(event_data("plotly_click", source = "mapa")) })
  observeEvent(clic_mapa(), {
    n <- clic_mapa()$curveNumber[1]
    if (is.null(n) || is.na(n) || n > length(MAPA)) return()
    iso <- if (n == length(MAPA)) "AR-C" else names(MAPA)[n + 1]
    sel <- unique(c(input$p_sel, prov$cod[prov$iso == iso]))
    updateSelectizeInput(session, "p_sel", selected = utils::tail(sel, 4))
  })
  output$p_rank <- renderPlotly({
    d <- p_valores(); d <- d[order(d$valor), ]
    pais <- p_pais()
    p <- plot_ly(d, x = ~valor, y = ~jurisdiccion, type = "bar", orientation = "h",
                 marker = list(color = COL$azul), text = fnum(d$valor), textposition = "outside",
                 textfont = list(color = COL$tinta2, size = 11), cliponaxis = FALSE,
                 hovertemplate = paste0("<b>%{y}</b><br>%{x:.1f} por 1.000 nacidos vivos<extra></extra>"))
    p <- estilo(p, leyenda = FALSE, hover = "closest", margen = list(l = 8, r = 40, t = 22, b = 30))
    layout(p, bargap = 0.3,
           yaxis = list(categoryorder = "array", categoryarray = d$jurisdiccion, showgrid = FALSE,
                        tickfont = list(color = COL$tinta2, size = 11.5)),
           xaxis = list(showgrid = TRUE, gridcolor = COL$grilla, showline = FALSE, ticks = ""),
           shapes = list(list(type = "line", x0 = pais, x1 = pais, yref = "paper", y0 = 0, y1 = 1,
                              line = list(color = COL$tinta, width = 1))),
           annotations = list(list(x = pais, y = 1, yref = "paper", yanchor = "bottom", showarrow = FALSE,
                                   text = sprintf("Argentina %s", fnum(pais)), font = list(size = 11.5, color = COL$tinta))))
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
    estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[ind]], "por 1.000 nacidos vivos"))
  })
  output$p_tabla <- DT::renderDT({
    d <- p_valores(); d <- d[order(-d$valor), ]
    DT::datatable(data.frame(Jurisdicción = d$jurisdiccion, Región = d$region, `Tasa por 1.000` = round(d$valor, 1),
                             Defunciones = d$def, `Nacidos vivos` = d$nv, check.names = FALSE),
                  rownames = FALSE, options = list(dom = "t", pageLength = 24, language = LENG_DT)) |>
      DT::formatRound(3, 1, dec.mark = ",", mark = ".") |> DT::formatRound(4:5, 0, mark = ".", dec.mark = ",")
  })
  output$p_desc <- descarga("provincias_mortalidad_infantil_1980_2024", reactive(tmi))

  # ---- Desigualdad ---------------------------------------------------------------
  output$d_brecha <- renderPlotly({
    per <- input$d_per
    validate(need(diff(per) >= 1, "Elegí un período de al menos dos años."))
    s <- recortar(tmi[tmi$cod != "00", ], per); n <- recortar(nac, per)
    ex <- do.call(rbind, lapply(split(s, s$anio), function(a) data.frame(
      anio = a$anio[1], maxi = max(a$TMI), pmax = a$jurisdiccion[which.max(a$TMI)],
      mini = min(a$TMI), pmin = a$jurisdiccion[which.min(a$TMI)])))
    p <- plot_ly(ex, x = ~anio)
    p <- add_trace(p, y = ~mini, type = "scatter", mode = "lines", name = "Provincia con la tasa más baja",
                   line = linea("#86b6ef", 1.5), text = ~pmin, hovertemplate = "%{y:.1f} (%{text})")
    p <- add_trace(p, y = ~maxi, type = "scatter", mode = "lines", name = "Provincia con la tasa más alta",
                   line = linea("#86b6ef", 1.5), fill = "tonexty", fillcolor = rgba(COL$azul, 0.12),
                   text = ~pmax, hovertemplate = "%{y:.1f} (%{text})")
    p <- add_trace(p, x = n$anio, y = n$TMI, type = "scatter", mode = "lines", name = "Argentina",
                   line = linea(COL$azul, 3), hovertemplate = "%{y:.1f}")
    estilo(p, ytitulo = "TMI por 1.000 nacidos vivos", margen = list(l = 48, r = 16, t = 30, b = 36))
  })
  mini_linea <- function(col, titulo, fmt) {
    d <- recortar(desig, input$d_per2)
    validate(need(nrow(d) >= 2, "Elegí un período de al menos dos años."))
    p <- add_trace(plot_ly(d, x = ~anio), y = d[[col]], type = "scatter", mode = "lines+markers",
                   line = linea(COL$azul, 2), marker = punto(COL$azul, 6), hovertemplate = paste0(fmt, "<extra></extra>"))
    estilo(p, ytitulo = titulo, leyenda = FALSE, margen = list(l = 48, r = 12, t = 6, b = 28))
  }
  output$d_razon <- renderPlotly(mini_linea("razon_max_min", "Razón más alta / más baja", "%{y:.2f}"))
  output$d_gini <- renderPlotly(mini_linea("Gini_TMI", "Índice de Gini", "%{y:.3f}"))
  output$q_graf <- renderPlotly({
    d <- recortar(cuart, input$q_per)
    validate(need(length(unique(d$anio)) >= 2, "Elegí un período de al menos dos años."))
    p <- plot_ly()
    et <- c(Q1 = "C1 · menor NBI", Q2 = "C2", Q3 = "C3", Q4 = "C4 · mayor NBI")
    for (k in names(et)) {
      s <- d[d$cuartil == k, ]
      p <- add_trace(p, x = s$anio, y = s[[input$q_ind]], type = "scatter", mode = "lines", name = et[[k]],
                     line = linea(RAMPA_ORDINAL[[k]], 2.5), hovertemplate = "%{y:.1f}")
    }
    estilo(p, ytitulo = paste(NOMBRE_INDICADOR[[input$q_ind]], "por 1.000 nacidos vivos"))
  })
  output$q_provs <- renderUI({
    a <- stats::aggregate(provincia ~ cuartil, data = cuart_prov, FUN = function(v) paste(sort(v), collapse = ", "))
    a$cuartil <- sub("Q", "C", a$cuartil)
    HTML(.tabla_html(a, c("Cuartil", "Provincias")))
  })
  output$q_desc <- descarga("cuartiles_nbi", reactive(cuart))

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
           yaxis = list(range = c(0, lim)))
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
      jp_bic = m_joinpoint(s$x, s$y, num(input$t_maxjp, 3), num(input$t_minseg, 4), input$t_bic, vap = input$t_vap),
      rachas = m_rachas(s$x, s$y, s$def, s$nv),
      its = { i <- s$x >= 2005; m_its(s$x[i], s$def[i], s$nv[i], corte = as.integer(input$t_corte)) },
      manual = m_manual(s$x, s$y, suppressWarnings(as.numeric(strsplit(input$t_cortes, "[,; ]+")[[1]]))),
      lineal = m_loglineal(s$x, s$y))
  })
  t_titulo <- reactive({
    s <- t_serie(); sprintf("%s · %s, %d–%d", NOMBRE_INDICADOR[[input$t_ind]], s$nombre, min(s$x), max(s$x))
  })
  output$t_resumen <- renderUI({
    r <- t_res(); s <- t_serie(); tr <- r$tramos
    validate(need(nrow(tr) > 0, paste(r$notas, collapse = " ")))
    ul <- tr[nrow(tr), ]
    ahora <- if (input$t_met != "rachas") {
      ua <- m_rachas(s$x, s$y, s$def, s$nv)$tramos; ua <- ua[nrow(ua), ]
      tagList(tags$br(), HTML(sprintf("<span style='color:#52514e;font-size:.86rem'>Qué está pasando ahora, según las rachas de signo: %s %d–%d.</span>",
                                      chip_tendencia(ua$etiqueta), ua$desde, ua$hasta)))
    }
    div(class = "resumen-actual",
        tags$b(t_titulo()), tags$br(),
        HTML(sprintf("Último tramo según este método: <b>%d–%d</b>, VAP %s %s", ul$desde, ul$hasta,
                     fvap(ul$VAP, ul$LI, ul$LS), chip_tendencia(ul$etiqueta))),
        ahora)
  })
  output$t_graf <- renderPlotly({
    r <- t_res(); s <- t_serie()
    validate(need(nrow(r$tramos) > 0, ""))
    i <- s$x >= min(r$tramos$desde)
    graf_tendencia(s$x[i], s$y[i], r)
  })
  output$t_tabla <- renderUI({ r <- t_res(); req(nrow(r$tramos) > 0); HTML(tabla_tramos_html(r$tramos)) })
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
    content = function(f) { r <- t_res(); escribir_csv(cbind(serie = t_titulo(), metodo = r$metodo, r$tramos), f) })

  t_comp <- reactive({
    s <- t_serie()
    withProgress(message = "Comparando métodos…", value = 0.5,
      comparar_metodos(s$x, s$y, s$def, s$nv, h = if (length(s$x) < 30) 4 else 5))
  })
  output$t_comp <- renderPlotly(graf_comparacion(t_comp()))

  # Situación actual: tramo más reciente de cada jurisdicción según las rachas de signo
  t_actual <- reactive({
    per <- input$t_per; ind <- input$t_ind
    validate(need(diff(per) + 1 >= 8, "Elegí un período de al menos 8 años."))
    do.call(rbind, lapply(c("00", prov$cod), function(cd) {
      s <- tmi[tmi$cod == cd & tmi$anio >= per[1] & tmi$anio <= per[2], ]
      s <- s[order(s$anio), ]
      tr <- m_rachas(s$anio, s[[ind]], s[[COL_DEF[[ind]]]], s$nacidos_vivos)$tramos
      cbind(cod = cd, jurisdiccion = s$jurisdiccion[1], iso = s$iso[1], tr[nrow(tr), ], stringsAsFactors = FALSE)
    }))
  })
  output$t_mapa <- renderPlotly({
    d <- t_actual()
    d$txt <- sprintf("<b>%s</b><br>%s, %d–%d<br>Variación anual: %s %% · p = %s", d$jurisdiccion,
                     .etq_tend[d$tendencia], d$desde, d$hasta, fsig(d$VAP), fp(d$p))
    d <- d[match(names(MAPA), d$iso), ]
    d$col <- unname(COL_SITUACION[d$tendencia])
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
    updateSelectInput(session, "t_met", selected = "rachas")
    nav_select("t_tab", "Resultado")
  })
  output$t_act_tabla <- renderUI({
    d <- t_actual()
    HTML(.tabla_html(data.frame(d$jurisdiccion, vapply(d$etiqueta, chip_tendencia, ""), sprintf("%d–%d", d$desde, d$hasta),
                                paste0(fsig(d$VAP), " %"), fp(d$p)),
                     c("Jurisdicción", "Tramo actual", "Período", "Variación anual", "p")))
  })
  output$t_act_desc <- downloadHandler(
    filename = function() "situacion_actual_rachas_de_signo.csv",
    content = function(f) {
      d <- t_actual()
      escribir_csv(cbind(indicador = NOMBRE_INDICADOR[[input$t_ind]],
                         d[, c("jurisdiccion", "desde", "hasta", "n", "VAP", "LI", "LS", "p", "etiqueta")]), f)
    })
  t_comp_df <- reactive(do.call(rbind, lapply(t_comp(), resumen_metodo)))
  output$t_comp_tabla <- renderUI({
    cd <- t_comp_df()
    HTML(.tabla_html(data.frame(cd$metodo, cd$quiebres, sprintf("%d–%d", cd$ultimo_desde, cd$ultimo_hasta),
                                fvap(cd$VAP, cd$LI, cd$LS), vapply(cd$tendencia, chip_tendencia, "")),
                     c("Método", "Años de quiebre", "Último tramo", "VAP anual (IC 95 %)", "Tendencia")))
  })
  output$t_comp_desc <- downloadHandler(
    filename = function() "tendencia_comparacion_metodos.csv",
    content = function(f) {
      d <- do.call(rbind, lapply(t_comp(), function(r) cbind(serie = t_titulo(), metodo = r$metodo, r$tramos)))
      escribir_csv(d, f)
    })
  output$t_informe <- downloadHandler(
    filename = function() "informe_tendencia.html",
    content = function(f) {
      r <- t_res(); s <- t_serie(); i <- s$x >= min(r$tramos$desde)
      informe_html(f, "Análisis de tendencia de la mortalidad infantil", t_titulo(), s$x[i], s$y[i], r, input$t_met, t_comp())
    })

  # ---- Datos ---------------------------------------------------------------------
  b_datos <- reactive(leer(BASES[[input$b_base]]$archivo))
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
  output$b_todo <- downloadHandler(
    filename = function() "observatorio_mortalidad_infantil_bases.xlsx",
    content = function(f) writexl::write_xlsx(lapply(BASES, function(b) leer(b$archivo)), f))
}

shinyApp(ui, server)
