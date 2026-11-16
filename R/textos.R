# =============================================================================
#  Textos: descripción de los métodos, fuentes y diccionario de datos
# =============================================================================

METODOS <- list(
  baiperron = list(
    nombre = "Bai–Perron + VAP por período", corto = "Bai–Perron (manuscrito)", estado = "Por defecto",
    que = "Busca los años en los que cambia la relación entre el logaritmo de la tasa y el tiempo, admitiendo que cambien a la vez el nivel y la pendiente (tramos separados, no necesariamente unidos). Después calcula la variación anual porcentual (VAP) de cada período con una regresión log-lineal; los períodos contiguos comparten el año de quiebre.",
    elige = "Partición óptima global (programación dinámica) y número de quiebres por BIC. Parámetro: mínimo de años por tramo (h = 5 para 1980–2024; h = 4 para 2005–2024).",
    fortalezas = "Encuentra la mejor partición posible para cada número de quiebres; admite saltos de nivel; es reproducible con software libre (paquete strucchange de R).",
    limites = "Sin ponderar por el número de defunciones. El BIC puede aceptar un quiebre apoyado en pocos años recientes. Los IC de cada período no incorporan la incertidumbre sobre la ubicación del quiebre.",
    ref = "Bai J, Perron P. J Appl Econom. 2003;18:1–22. Zeileis A, et al. J Stat Softw. 2002;7(2)."),
  rachas = list(
    nombre = "Segmentación por rachas de signo", corto = "Rachas de signo (Bossio, 2026)", estado = "Nuevo",
    que = "Repite una misma pregunta desde el último año hacia atrás: ¿qué está pasando ahora?, ¿es lo mismo que el año anterior?, ¿y que el anterior? Compara cada valor con el del año previo y agrupa los cambios consecutivos del mismo signo en rachas: dos o más bajas seguidas forman un período de descenso; dos o más subas, uno de aumento; un cambio aislado, un tramo breve de 2 años. Si los cambios más recientes alternan subas y bajas, el período actual es «estable». Cada serie se segmenta con sus propios cortes y los tramos no se fusionan: esa decisión queda para después, según la pregunta que se quiera responder.",
    elige = "No hay un modelo que fije cuántos tramos hay: los cortes surgen del signo de los cambios año a año. El ritmo de los tramos de 3 años o más es la VAP de una regresión log-lineal (prueba t); el de los tramos de 2 años, el cambio porcentual entre los dos años, con la prueba z de diferencia de proporciones calculada con las defunciones y los nacidos vivos. Siete categorías: descenso y aumento (p < 0,05), descenso n.s. y aumento n.s. (una misma dirección sostenida, sin significación estadística), descenso breve y aumento breve (2 años) y estable (la tasa alterna).",
    fortalezas = "Orientado al presente: fija primero el comportamiento actual, sin diluirlo en la tendencia histórica. Transparente y reproducible: no depende de parámetros ni de un criterio global como el BIC. Deja a la vista todas las reversiones, incluso las de un año, y distingue «estable» (la tasa sube y baja) de «sin significación» (se mueve en una dirección, sin evidencia suficiente).",
    limites = "La dirección de cada tramo depende del signo del cambio y no de su tamaño: en series con pocas defunciones (jurisdicciones chicas, componente posneonatal) el azar genera muchos tramos breves. Produce muchos tramos (19 en la TMI nacional 1980–2024). Los valores p acompañan la descripción: se calculan sobre tramos definidos con los mismos datos y sin corrección por comparaciones múltiples, por lo que son orientativos.",
    ref = "Bossio JC. Análisis de tendencia de series temporales: la pregunta recursiva y la segmentación por rachas de signo. Documento metodológico, noviembre de 2026."),
  jp_perm = list(
    nombre = "Joinpoint + test de permutaciones", corto = "Joinpoint + permutaciones (Bossio et al. 2020)", estado = "Antecedente",
    que = "Ajusta una línea quebrada continua al logaritmo de la tasa: los tramos están unidos en los puntos de quiebre. Es el procedimiento del artículo de 2020 (programa Joinpoint del NCI para ubicar los quiebres y, en un segundo paso, regresión log-lineal por período para la VAP).",
    elige = "Búsqueda en grilla de la ubicación y test de permutaciones secuencial (Monte Carlo) para el número de quiebres: empieza comparando 0 contra el máximo y avanza, con corrección de Bonferroni.",
    fortalezas = "Estándar en epidemiología; controla el error global de aceptar quiebres de más; permite comparar con la serie 1980–2017 ya publicada.",
    limites = "Conservador: exige más evidencia para aceptar un quiebre reciente. El resultado depende del máximo de quiebres permitido (por la corrección) y del mínimo de años por tramo. Esta versión es una implementación propia: para publicar, usar el programa del NCI.",
    ref = "Kim HJ, Fay MP, Feuer EJ, Midthune DN. Stat Med. 2000;19:335–51. Bossio JC, et al. Rev Panam Salud Publica. 2020;44:e127."),
  jp_bic = list(
    nombre = "Joinpoint + BIC", corto = "Joinpoint + BIC", estado = "Alternativa",
    que = "El mismo modelo continuo de Joinpoint, pero el número de quiebres se elige con el criterio de información bayesiano (BIC).",
    elige = "Se ajustan los modelos con 0, 1, 2… quiebres y se elige el de menor BIC. Dos variantes: la del programa Joinpoint (penaliza pendiente y ubicación de cada quiebre) y una más permisiva que no cuenta la ubicación.",
    fortalezas = "Rápido y sin simulación; más sensible a cambios recientes que el test de permutaciones.",
    limites = "Acepta quiebres con menos evidencia; no controla el error global. Con ponderación por defunciones el quiebre reciente puede desaparecer.",
    ref = "Kim HJ, Yu B, Feuer EJ. Stat Sin. 2009;19:597–609. Joinpoint Regression Program, NCI."),
  its = list(
    nombre = "Serie temporal interrumpida", corto = "Serie interrumpida (corte fijo)", estado = "Alternativa",
    que = "Evalúa si en un año fijado de antemano (por defecto 2020, inicio de la pandemia) cambió el nivel o la pendiente de la tasa respecto de la tendencia previa. Modela las defunciones con regresión cuasi-Poisson y los nacidos vivos como denominador.",
    elige = "No busca el quiebre: el año de corte lo define el analista a priori. Se informa el valor p del cambio de pendiente.",
    fortalezas = "Pondera por el número de eventos; responde una pregunta concreta y definida de antemano; evita buscar el quiebre en los mismos datos con que se lo prueba.",
    limites = "Solo sirve si hay una razón externa para elegir el año. Con pocos años posteriores al corte la pendiente es imprecisa. Se aplica desde 2005.",
    ref = "Bernal JL, Cummins S, Gasparrini A. Int J Epidemiol. 2017;46:348–55."),
  manual = list(
    nombre = "Períodos a elección", corto = "Períodos a elección", estado = "Herramienta",
    que = "Calcula la VAP por regresión log-lineal en los períodos que defina el usuario. Sirve, por ejemplo, para aplicar los períodos de un artículo anterior a datos nuevos.",
    elige = "Los cortes los indica el usuario.", fortalezas = "Simple y comparable entre series.",
    limites = "Elegir los cortes mirando los datos invalida los valores p.", ref = "OPS. Lineamientos básicos para el análisis de la mortalidad. 2017."),
  lineal = list(
    nombre = "Un solo período", corto = "Un solo período", estado = "Herramienta",
    que = "Una única regresión log-lineal para todo el período elegido: resume el ritmo promedio de cambio.",
    elige = "Sin quiebres.", fortalezas = "Resumen único y robusto.",
    limites = "Oculta los cambios de ritmo dentro del período.", ref = "OPS. Lineamientos básicos para el análisis de la mortalidad. 2017.")
)

OPCIONES_METODO <- stats::setNames(names(METODOS), vapply(METODOS, function(m) m$corto, ""))

BASES <- list(
  tmi = list(archivo = "tmi_jurisdicciones_1980_2024.csv", titulo = "Mortalidad infantil, neonatal y posneonatal por jurisdicción, 1980–2024",
             desc = "Nacidos vivos, defunciones y tasas por 1.000 nacidos vivos, según jurisdicción de residencia de la madre. Total país y 24 jurisdicciones.",
             fuente = "DEIS, Ministerio de Salud de la Nación. Estadísticas vitales."),
  causas = list(archivo = "causas_2005_2024.csv", titulo = "Defunciones infantiles por grupo de causas, 2005–2024",
                desc = "Defunciones de menores de un año por grupo de causas (CIE-10) y tasa específica por 1.000 nacidos vivos. Total país y jurisdicciones.",
                fuente = "DEIS. Datos abiertos de defunciones y nacidos vivos."),
  determinantes = list(archivo = "determinantes_2005_2024.csv", titulo = "Características de los nacimientos por jurisdicción, 2005–2024",
                       desc = "Porcentaje de nacidos vivos de madres menores de 20 años, con bajo nivel de instrucción, con bajo peso al nacer y pretérmino; porcentaje de población con NBI (interpolado entre censos).",
                       fuente = "DEIS (nacidos vivos) e INDEC (censos)."),
  desigualdad = list(archivo = "desigualdad_2005_2024.csv", titulo = "Indicadores de desigualdad entre provincias, 2005–2024",
                     desc = "Índice de Gini de la TMI y sus componentes, provincias con la tasa más alta y más baja, y razón entre ambas.",
                     fuente = "Elaboración propia a partir de DEIS."),
  cuartiles = list(archivo = "cuartiles_nbi_2005_2024.csv", titulo = "Mortalidad infantil por cuartil de NBI, 2005–2024",
                   desc = "Tasas de las provincias agrupadas en cuartiles según el porcentaje de población con necesidades básicas insatisfechas (censo 2010). C1 = menor NBI.",
                   fuente = "Elaboración propia a partir de DEIS e INDEC."),
  oe = list(archivo = "observadas_esperadas_2020_2024.csv", titulo = "Defunciones observadas y esperadas, 2020–2024",
            desc = "Defunciones esperadas si hubiera continuado la tendencia 2005–2019, con intervalo de predicción del 95 %.",
            fuente = "Elaboración propia a partir de DEIS."),
  igme = list(archivo = "igme_americas_2000_2024.csv", titulo = "Mortalidad infantil y neonatal en países de América, 2000–2024",
              desc = "Estimaciones comparables entre países del Grupo Interinstitucional de las Naciones Unidas (UN IGME). No coinciden exactamente con las cifras oficiales de cada país.",
              fuente = "UN IGME / UNICEF, consulta del 6 de octubre de 2026.")
)

REFERENCIAS <- c(
  "Bossio JC, Sanchis I, Herrero MB, Armando GA, Arias SJ. Mortalidad infantil y desigualdades sociales en Argentina, 1980-2017. Rev Panam Salud Publica. 2020;44:e127.",
  "Kim HJ, Fay MP, Feuer EJ, Midthune DN. Permutation tests for joinpoint regression with applications to cancer rates. Stat Med. 2000;19:335-51.",
  "Bai J, Perron P. Computation and analysis of multiple structural change models. J Appl Econom. 2003;18:1-22.",
  "Bernal JL, Cummins S, Gasparrini A. Interrupted time series regression for the evaluation of public health interventions: a tutorial. Int J Epidemiol. 2017;46:348-55.",
  "Organización Panamericana de la Salud. Lineamientos básicos para el análisis de la mortalidad. Washington, D.C.: OPS; 2017.",
  "Dirección de Estadísticas e Información de Salud. Estadísticas vitales. Información básica. Buenos Aires: Ministerio de Salud de la Nación.",
  "United Nations Inter-agency Group for Child Mortality Estimation (UN IGME). Levels and trends in child mortality."
)

# Grupos de causas de defunción, explicados en lenguaje llano
CAUSAS <- list(
  P = list(nombre = "Problemas del embarazo, el parto y los primeros días", corto = "Embarazo, parto y primeros días",
           frase = "problemas del embarazo, el parto y los primeros días de vida",
           texto = "Nacer antes de tiempo o con muy bajo peso, dificultades para respirar e infecciones del recién nacido, y complicaciones del embarazo o del parto.",
           cie = "CIE-10: afecciones originadas en el período perinatal (P00–P96)"),
  Q = list(nombre = "Malformaciones congénitas", corto = "Malformaciones congénitas",
           frase = "malformaciones congénitas",
           texto = "Problemas en la formación del corazón, del sistema nervioso o de otros órganos, presentes desde antes de nacer, y alteraciones de los cromosomas.",
           cie = "CIE-10: malformaciones congénitas y anomalías cromosómicas (Q00–Q99)"),
  J = list(nombre = "Enfermedades respiratorias", corto = "Enfermedades respiratorias",
           frase = "enfermedades respiratorias",
           texto = "Neumonía, bronquiolitis y otras infecciones respiratorias, más frecuentes en invierno y en gran parte evitables.",
           cie = "CIE-10: enfermedades del sistema respiratorio (J00–J99)"),
  AB = list(nombre = "Infecciones", corto = "Infecciones",
            frase = "infecciones",
            texto = "Diarreas, septicemia, tos convulsa y otras enfermedades infecciosas y parasitarias.",
            cie = "CIE-10: enfermedades infecciosas y parasitarias (A00–B99)"),
  VY = list(nombre = "Accidentes y otras causas externas", corto = "Accidentes y causas externas",
            frase = "accidentes y otras causas externas",
            texto = "Asfixia o sofocación accidental (muchas veces durante el sueño), atragantamiento, caídas, accidentes de tránsito y otras lesiones.",
            cie = "CIE-10: causas externas (V01–Y98)"),
  R = list(nombre = "Causa no determinada", corto = "Causa no determinada",
           frase = "causas que no pudieron determinarse",
           texto = "Muertes en las que no se pudo establecer una causa precisa. Incluye el síndrome de muerte súbita del lactante.",
           cie = "CIE-10: síntomas y causas mal definidas (R00–R99)"),
  OT = list(nombre = "Otras causas", corto = "Otras causas",
            frase = "otras causas",
            texto = "El resto de las causas: enfermedades del sistema nervioso, del corazón, de la sangre o de la nutrición y tumores, entre otras.",
            cie = "CIE-10: los demás capítulos")
)
