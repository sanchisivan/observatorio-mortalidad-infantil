# Importación histórica para cotejar con el procedimiento original de Bossio.
# La app publica las referencias de data/, calculadas por preparar_datos.R.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop('Uso: Rscript importar_situacion_actual.R "<carpeta procedimiento_situacion_actual>"')
}

salidas <- file.path(args[1], "salidas")
anio <- 2024L
componentes <- c(TMI = "infantil", TMN = "neonatal", TMPN = "posneonatal")
defunciones <- c(TMI = "INFANTILES", TMN = "NEONATALES", TMPN = "POSNEONATALES")
cod_jur <- sprintf("%02d", seq(2L, 94L, by = 4L))

deis <- utils::read.csv(file.path("fuentes", "deis_tmi_componentes_jurisdiccion_1980_2024.csv"),
                        fileEncoding = "UTF-8", colClasses = c(COD = "character"))
deis <- deis[deis$COD %in% cod_jur & deis$ANO == anio, ]
stopifnot(!anyDuplicated(deis$COD), setequal(deis$COD, cod_jur), all(deis$NV > 0))

importar <- function(indicador) {
  comp <- componentes[[indicador]]
  d <- readRDS(file.path(salidas, sprintf("consolidado_situacion_%d_%s.RDS", anio, comp)))
  stopifnot(!anyDuplicated(d$ID_JURIS), setequal(d$ID_JURIS, cod_jur),
            all(d$categoria %in% 1:4))
  b <- deis[match(d$ID_JURIS, deis$COD), ]
  muertes <- b[[defunciones[[indicador]]]]
  observada <- round(muertes / b$NV * 1000, 2)
  stopifnot(all(d$NV_2024 == b$NV),
            all(is.na(d$muertes_2024) | d$muertes_2024 == muertes),
            all(is.na(d$tasa_2024) | d$tasa_2024 == observada))

  paso2 <- readRDS(file.path(salidas, paste0("paso2_tendencia_grupoA_", comp, ".RDS")))
  paso5 <- readRDS(file.path(salidas, paste0("paso5_grupo2_", comp, ".RDS")))
  paso2 <- paso2[, c("ID_JURIS", "periodo_tendencia", "metodo")]
  usa_conteos <- !is.na(paso5$lapso)
  paso5$periodo_tendencia[usa_conteos] <- paso5$lapso[usa_conteos]
  paso5$metodo[usa_conteos] <- "tasa_acumulada"
  ajustes <- rbind(paso2, paso5[, names(paso2)])
  stopifnot(!anyDuplicated(ajustes$ID_JURIS),
            setequal(ajustes$ID_JURIS, d$ID_JURIS[d$categoria %in% 1:2]))
  ajuste <- ajustes[match(d$ID_JURIS, ajustes$ID_JURIS), ]
  inicio <- as.integer(substr(ajuste$periodo_tendencia, 1, 4))
  fin <- as.integer(substr(ajuste$periodo_tendencia, 6, 9))
  stopifnot(all(fin[d$categoria %in% 1:2] == anio),
            all(inicio[d$categoria %in% 1:2] <= anio - 4L))

  data.frame(
    anio = anio, cod = d$ID_JURIS, jurisdiccion = b$JURISDICCION, indicador = indicador,
    nacidos_vivos = b$NV, defunciones_registradas = muertes, tasa_registrada = observada,
    tasa_referencia = d$tasa_referencia, referencia_ic95_li = d$tasa_referencia_ic_lo,
    referencia_ic95_ls = d$tasa_referencia_ic_hi, inicio_ajuste = inicio, fin_ajuste = fin,
    modelo = ajuste$metodo, direccion_ajuste = d$sub_situacion, categoria = d$categoria
  )
}

tabla <- do.call(rbind, lapply(names(componentes), importar))
tabla <- tabla[order(match(tabla$indicador, names(componentes)), tabla$cod), ]
utils::write.csv(tabla, file.path("fuentes", "situacion_actual_jurisdicciones.csv"),
                 row.names = FALSE, na = "", fileEncoding = "UTF-8")
