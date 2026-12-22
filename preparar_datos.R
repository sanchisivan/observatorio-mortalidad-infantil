# =============================================================================
#  Observatorio de Mortalidad Infantil — preparación de las bases de la app
#
#  Lee los archivos de `fuentes/` (todos derivados de fuentes públicas) y
#  escribe en `data/` las tablas que usa la aplicación. Ejecutar desde la
#  carpeta de la app:   Rscript preparar_datos.R
#
#  Fuentes
#   - deis_tmi_componentes_jurisdiccion_1980_2025.csv : DEIS (Ministerio de
#     Salud), nacidos vivos y defunciones infantiles, neonatales y
#     posneonatales por jurisdicción de residencia, total país 1980–2025
#     (1980–2024: base compilada por J. C. Bossio; 2025: anuario de
#     estadísticas vitales, cuadro 32).
#   - La tasa de referencia provincial se recalcula a partir de la serie DEIS.
#   - panel_provincial_2005_2025.csv : DEIS, datos abiertos y anuarios (causas
#     CIE-10, características del nacimiento) + INDEC (NBI). Las causas por
#     provincia cubren 2005–2024. Repositorio del artículo:
#     github.com/sanchisivan/infant-mortality-argentina-1980-2024
#   - causas_nacional_anuario.csv : defunciones por grupo de causas del total
#     del país, DEIS, anuario 2025, cuadro 35.
#   - T3_desigualdad_anual.csv, T5b_cuartiles_largo.csv,
#     T12_cuartiles_provincias.csv, RB_exceso.csv : resultados del artículo.
#   - RE_IGME_serie.csv : UN IGME (UNICEF), estimaciones 2000–2024.
# =============================================================================

leer <- function(f) {
  d <- utils::read.csv(file.path("fuentes", f), stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                       check.names = FALSE)
  for (k in intersect(c("COD", "prov"), names(d))) d[[k]] <- as.character(d[[k]])
  d
}
guardar <- function(d, f) utils::write.csv(d, file.path("data", f), row.names = FALSE, na = "", fileEncoding = "UTF-8")
dir.create("data", showWarnings = FALSE)

regiones <- c("02" = "Centro", "06" = "Centro", "14" = "Centro", "30" = "Centro", "82" = "Centro",
              "50" = "Cuyo", "70" = "Cuyo", "74" = "Cuyo",
              "10" = "NOA", "38" = "NOA", "46" = "NOA", "66" = "NOA", "86" = "NOA", "90" = "NOA",
              "18" = "NEA", "22" = "NEA", "34" = "NEA", "54" = "NEA",
              "26" = "Patagonia", "42" = "Patagonia", "58" = "Patagonia", "62" = "Patagonia",
              "78" = "Patagonia", "94" = "Patagonia")
iso <- c("02" = "AR-C", "06" = "AR-B", "10" = "AR-K", "14" = "AR-X", "18" = "AR-W", "22" = "AR-H",
         "26" = "AR-U", "30" = "AR-E", "34" = "AR-P", "38" = "AR-Y", "42" = "AR-L", "46" = "AR-F",
         "50" = "AR-M", "54" = "AR-N", "58" = "AR-Q", "62" = "AR-R", "66" = "AR-A", "70" = "AR-J",
         "74" = "AR-D", "78" = "AR-Z", "82" = "AR-S", "86" = "AR-G", "90" = "AR-T", "94" = "AR-V")

# 1. Serie por jurisdicción 1980–2025 -----------------------------------------
b <- leer("deis_tmi_componentes_jurisdiccion_1980_2025.csv")
b$COD <- sprintf("%02d", as.integer(b$COD))
b <- b[b$COD %in% c("00", names(iso)), ]
serie <- data.frame(
  anio = b$ANO, cod = b$COD,
  jurisdiccion = ifelse(b$COD == "00", "Argentina", b$JURISDICCION),
  region = ifelse(b$COD == "00", "País", regiones[b$COD]),
  iso = ifelse(b$COD == "00", NA, iso[b$COD]),
  nacidos_vivos = b$NV, def_infantiles = b$INFANTILES,
  def_neonatales = b$NEONATALES, def_posneonatales = b$POSNEONATALES,
  TMI = b$INFANTILES / b$NV * 1000,
  TMN = b$NEONATALES / b$NV * 1000,
  TMPN = b$POSNEONATALES / b$NV * 1000
)
serie <- serie[order(serie$cod, serie$anio), ]
guardar(serie, "tmi_jurisdicciones_1980_2025.csv")
source(file.path("R", "metodos_tendencia.R"), encoding = "UTF-8")
source(file.path("R", "situacion_actual.R"), encoding = "UTF-8")
# Usar exactamente las tasas que leerá Tendencias (misma precisión de serialización).
serie_publicada <- utils::read.csv(file.path("data", "tmi_jurisdicciones_1980_2025.csv"),
                                   fileEncoding = "UTF-8", colClasses = c(cod = "character"))
situacion <- referencias_provinciales(serie_publicada)
guardar(situacion, "situacion_actual_jurisdicciones.csv")

# 2. Causas y características del nacimiento 2005–2025 ------------------------
p <- leer("panel_provincial_2005_2025.csv")
p$prov <- sprintf("%02d", as.integer(p$prov))
causas <- c(P = "Afecciones perinatales", Q = "Malformaciones congénitas", J = "Respiratorias",
            AB = "Infecciosas y parasitarias", VY = "Causas externas", R = "Mal definidas", OT = "Otras causas")
largo <- do.call(rbind, lapply(names(causas), function(k)
  data.frame(anio = p$anio, cod = p$prov, jurisdiccion = p$provincia, causa_cod = k,
             causa = causas[[k]], defunciones = p[[k]], nacidos_vivos = p$nv)))
largo <- largo[!is.na(largo$defunciones), ]   # años sin causas por provincia
nac <- stats::aggregate(cbind(defunciones, nacidos_vivos) ~ anio + causa_cod + causa, data = largo, FUN = sum)
nac$cod <- "00"; nac$jurisdiccion <- "Argentina"
largo <- rbind(largo, nac[, names(largo)])
# Años en los que las causas solo están publicadas para el total del país
an <- leer("causas_nacional_anuario.csv")
an <- an[!an$anio %in% nac$anio, ]
largo <- rbind(largo, data.frame(anio = an$anio, cod = "00", jurisdiccion = "Argentina", causa_cod = an$causa_cod,
                                 causa = unname(causas[an$causa_cod]), defunciones = an$defunciones,
                                 nacidos_vivos = an$nacidos_vivos)[, names(largo)])
largo$tasa <- largo$defunciones / largo$nacidos_vivos * 1000
guardar(largo[order(largo$cod, largo$anio), ], "causas_2005_2025.csv")

det <- data.frame(anio = p$anio, cod = p$prov, jurisdiccion = p$provincia, nacidos_vivos = p$nv,
                  pct_madres_menores_20 = p$p_m20, pct_educacion_baja = p$p_edb,
                  pct_bajo_peso = p$p_bpn, pct_pretermino = p$p_pret,
                  pct_poblacion_nbi = p$nbi_pers_interp)
guardar(det, "determinantes_2005_2025.csv")

# 3. Desigualdad entre provincias ---------------------------------------------
guardar(leer("indices_desigualdad.csv"), "indices_desigualdad.csv")
t3 <- leer("T3_desigualdad_anual.csv")
guardar(t3[, c("anio", "TMI", "Gini_TMI", "Gini_TMI_LI", "Gini_TMI_LS", "Gini_TMN", "Gini_TMPN",
               "TMI_max", "prov_max", "TMI_min", "prov_min", "razon_max_min")],
        "desigualdad_2005_2025.csv")
q <- leer("T5b_cuartiles_largo.csv")
guardar(q, "cuartiles_nbi_2005_2025.csv")
qp <- leer("T12_cuartiles_provincias.csv"); qp$prov <- sprintf("%02d", as.integer(qp$prov))
guardar(qp, "cuartiles_nbi_provincias.csv")

# 4. Observadas vs. esperadas 2020–2024 ---------------------------------------
oe <- leer("RB_exceso.csv")
guardar(oe[oe$base == "2005-2019", c("grupo", "serie", "anio", "observadas", "esperadas", "PI_LI", "PI_LS",
                                     "tasa_obs", "tasa_esp", "razon_OE")], "observadas_esperadas_2020_2024.csv")

# 5. Comparación internacional (UN IGME) --------------------------------------
paises <- c(ARG = "Argentina", BHS = "Bahamas", BLZ = "Belice", BOL = "Bolivia", BRA = "Brasil",
            BRB = "Barbados", CAN = "Canadá", CHL = "Chile", COL = "Colombia", CRI = "Costa Rica",
            CUB = "Cuba", DOM = "República Dominicana", ECU = "Ecuador", GTM = "Guatemala",
            GUY = "Guyana", HND = "Honduras", HTI = "Haití", JAM = "Jamaica", MEX = "México",
            PAN = "Panamá", PER = "Perú", PRY = "Paraguay", SLV = "El Salvador", SUR = "Surinam",
            TTO = "Trinidad y Tobago", URY = "Uruguay", USA = "Estados Unidos")
ig <- leer("RE_IGME_serie.csv")
ig$pais <- paises[ig$iso3]
guardar(ig[, c("iso3", "pais", "indicador", "anio", "valor")], "igme_americas_2000_2024.csv")

cat("Bases escritas en data/:\n"); print(list.files("data"))
