# =============================================================================
#  Textos: descripción de los métodos, fuentes y diccionario de datos
# =============================================================================

METODOS <- list(
  recientes = list(
    nombre = "Quiebres recientes ponderados", corto = "Quiebres recientes ponderados", estado = "Por defecto",
    que = "Busca cambios de ritmo desde el último año hacia atrás, en ventanas de 12 años. En cada ventana suaviza las tasas por regresión lineal local y da más peso a los años finales (el peso baja exponencialmente hacia el pasado, con un coeficiente de 0,40 por año) para proponer el año del corte. Además, cada año pesa según la precisión que dan sus defunciones: su varianza suma el azar de los recuentos y una variación común a todos los años, estimada con la serie.",
    elige = "La búsqueda ponderada propone un año entre 8 y 3 años antes del final de la ventana. El corte se confirma sobre las tasas observadas si el mayor cambio de pendiente entre esos años candidatos supera lo esperable por azar (p < 0,05). Ese valor p se obtiene por simulación y tiene en cuenta que el año se eligió mirando los datos; la tendencia previa se estima con hasta 18 años. Con un corte, la búsqueda se repite antes de él. Si no lo hay, compara dos bloques de seis años y pasa al BIC simple cuando ambos muestran la misma dirección significativa con intervalos superpuestos, cuando dos ventanas seguidas quedan sin corte o cuando se agotan los datos. Si no se fijó ningún corte reciente, un BIC sobre los últimos 18 años de tasas observadas puede agregar uno en los últimos 12 si separa una tendencia significativa de un tramo final con distinta clasificación. El BIC simple busca hasta dos cortes en el período anterior. Dentro de descensos o aumentos de al menos diez años busca pausas de cuatro a ocho años en que las tasas varían menos que la mitad del cambio esperado y no siguen la tendencia del tramo de forma significativa, y las incorpora si mejoran el BIC, empezando por la que más lo mejora. Un resto de menos de cinco años que una pausa deje junto a un corte se une al tramo vecino del otro lado si tiene la misma tendencia que el tramo de la pausa. Si el último tramo es un descenso o un aumento de al menos siete años, revisa si la tendencia se detuvo en sus últimos cuatro a ocho años: ese período no debe seguir la tendencia de forma significativa y el resto del tramo sí, su pendiente debe ser significativamente más plana que la del resto y el corte debe mejorar el BIC.",
    fortalezas = "Prioriza lo que pasó en los últimos años. Como tiene en cuenta cuántas defunciones hay detrás de cada tasa, no confunde las oscilaciones por azar de las jurisdicciones chicas con cambios de tendencia, y la variación común evita que en las series grandes cualquier diferencia mínima resulte significativa. También identifica períodos intermedios sin cambio dentro de descensos o aumentos, y estancamientos al final de una tendencia larga.",
    limites = "La detección es exploratoria: depende de la ventana, del suavizado que propone los cortes y de los umbrales elegidos. En jurisdicciones con pocas defunciones, un aplanamiento reciente puede no distinguirse del azar y quedar dentro de un tramo de descenso más largo. La línea y la VAP de cada tramo se estiman por separado con sus tasas observadas, ponderadas por la precisión de cada año. Los intervalos y valores p quedan condicionados a los cortes elegidos.",
    ref = "Adaptado de Proyección de Tuberculosis Notificada, appProyeccion_v3, modo TASA, secciones 4–6 del documento metodológico."),
  baiperron = list(
    nombre = "Bai–Perron + VAP por período", corto = "Bai–Perron", estado = "Alternativa",
    que = "Busca los años en los que cambia la relación entre el logaritmo de la tasa y el tiempo, admitiendo que cambien a la vez el nivel y la pendiente (tramos separados, no necesariamente unidos). Después calcula la variación anual porcentual (VAP) de cada período con una regresión log-lineal; los períodos contiguos comparten el año de quiebre.",
    elige = "Partición óptima global (programación dinámica) y número de quiebres por BIC. Parámetro: mínimo de años por tramo (h = 5 para 1980–2025; h = 4 para 2005–2025).",
    fortalezas = "Encuentra la mejor partición posible para cada número de quiebres; admite saltos de nivel; es reproducible con software libre (paquete strucchange de R).",
    limites = "Sin ponderar por el número de defunciones. El BIC puede aceptar un quiebre apoyado en pocos años recientes. Los IC de cada período no incorporan la incertidumbre sobre la ubicación del quiebre.",
    ref = "Bai J, Perron P. J Appl Econom. 2003;18:1–22. Zeileis A, et al. J Stat Softw. 2002;7(2)."),
  jp_perm = list(
    nombre = "Regresión segmentada continua con prueba de permutaciones", corto = "Segmentada por permutaciones", estado = "Antecedente",
    que = "Ajusta una regresión al logaritmo de la tasa con tramos unidos en los puntos de quiebre (joinpoint regression). El artículo de Bossio y colaboradores de 2020 utilizó el programa del NCI para localizar los quiebres y calculó la variación anual mediante una regresión para cada período.",
    elige = "Búsqueda en grilla de la ubicación y test de permutaciones secuencial (Monte Carlo) para el número de quiebres: empieza comparando 0 contra el máximo y avanza, con corrección de Bonferroni.",
    fortalezas = "Estándar en epidemiología; controla el error global de aceptar quiebres de más; permite comparar con la serie 1980–2017 ya publicada.",
    limites = "El resultado depende del máximo de quiebres y del mínimo de años por tramo. La implementación en R puede dar resultados distintos de los del software del NCI.",
    ref = "Kim HJ, Fay MP, Feuer EJ, Midthune DN. Stat Med. 2000;19:335–51. Bossio JC, et al. Rev Panam Salud Publica. 2020;44:e127."),
  jp_bic = list(
    nombre = "Regresión segmentada continua con selección por BIC", corto = "Segmentada por BIC", estado = "Alternativa",
    que = "Ajusta una regresión al logaritmo de la tasa con tramos unidos. Selecciona el número de quiebres con el criterio de información bayesiano (BIC).",
    elige = "Se elige el modelo de menor BIC. La penalización por quiebre puede incluir la pendiente y la ubicación, o solo la pendiente (BIC simple).",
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

GUIAS_TENDENCIA <- list(
  recientes = c("¿La mortalidad siguió bajando al mismo ritmo?",
    "Un punto de quiebre marca un cambio de ritmo. Por ejemplo, la tasa puede seguir bajando, pero más despacio. El método da más peso a los últimos años al buscar cambios recientes y tiene en cuenta cuántas defunciones hay detrás de cada tasa, para no confundir una oscilación por azar con un cambio. También señala períodos intermedios en que la tasa dejó de bajar. Eso ayuda a decidir desde cuándo conviene seguir más de cerca la evolución."),
  jp_bic = c("¿Cuántos cambios de ritmo ayudan a describir la serie?",
    "El método compara distintas formas de dividir la serie en tramos. El criterio BIC favorece una explicación sencilla y solo incorpora otro quiebre si mejora lo suficiente el ajuste. Así podés ver cuándo se aceleró o se frenó un descenso."),
  jp_perm = c("¿Hay evidencia para agregar otro cambio de ritmo?",
    "El método compara ajustes con distinto número de tramos. Para decidir si agrega un quiebre, usa simulaciones que muestran cuánta mejora podría aparecer por azar. La tabla resume cómo varió la tasa por año en cada tramo seleccionado."),
  baiperron = c("¿En qué años cambió el nivel o el ritmo de la mortalidad?",
    "Este método compara divisiones de la serie y permite tanto un salto en la tasa como un cambio en su ritmo de aumento o descenso. Esto ayuda a ubicar períodos que conviene examinar con más detalle. Para explicar las causas de un cambio hacen falta otros datos."),
  its = c("¿Qué cambió a partir de un año de interés?",
    "Elegí un año por un motivo concreto, por ejemplo el comienzo de la pandemia. El análisis compara el nivel y el ritmo de la tasa antes y después del corte. Atribuir el cambio a ese acontecimiento requiere evidencia adicional."),
  manual = c("¿Cómo evolucionó la tasa en los períodos que elegiste?",
    "Vos fijás los años de corte y el modelo estima cuánto subió o bajó la tasa por año en cada tramo. Esto permite, por ejemplo, comparar provincias usando los mismos períodos."),
  lineal = c("¿A qué ritmo cambió la mortalidad en todo el período?",
    "Una sola línea resume el cambio porcentual anual de la tasa entre los años elegidos. Es útil para una mirada de conjunto, aunque un descenso rápido al principio y otro más lento al final pueden quedar resumidos en una misma cifra.")
)

MEDIDAS_DESIGUALDAD <- c("Gini entre jurisdicciones" = "gini", "Concentración según NBI censal" = "nbi",
                          "Concentración según educación materna" = "educacion")

AYUDA_TASA_REFERENCIA <- c(
  "La tasa de referencia es un valor de la tasa que, según el análisis estadístico de la serie, representa bien la situación actual de cada jurisdicción. Puede coincidir con el último año registrado o resumir un período reciente, cuando la tasa no cambió de manera significativa.",
  "Para obtenerla, Provincias usa el último tramo que identifica el método «Quiebres recientes ponderados» de Tendencias para cada jurisdicción e indicador, con toda la serie disponible. Si el método no encuentra quiebres, el tramo abarca toda la serie.",
  "Si se detecta un aumento o un descenso, se conserva ese ritmo de cambio y se estima la tasa del último año con las defunciones y los nacimientos del tramo. Si el cambio no es significativo, se calcula una sola tasa para el tramo sumando todas sus defunciones y todos sus nacidos vivos. El resultado se expresa por 1.000 nacidos vivos.",
  "La tasa registrada usa solo los datos del último año. Para reproducir el período de referencia en Tendencias, elegí el método indicado y la serie completa."
)

AYUDA_GRAFICOS <- list(
  a_serie = c("Qué muestra la evolución nacional",
    "El selector permite ver las tasas de mortalidad, las defunciones registradas o los nacidos vivos. El período se puede acotar con el deslizador."),
  c_serie = c("Cómo comparar las causas",
    "Con «Apilado», la altura total es la tasa de mortalidad infantil (o el total de defunciones) y el grosor de cada franja es lo que aporta cada grupo de causas. Si una franja se angosta, esa causa contribuyó a la baja.",
    "Con «% de las defunciones» se ve cómo cambió el peso de cada grupo. Con «Líneas», cada grupo se dibuja por separado; la escala logarítmica ayuda a ver los grupos con tasas bajas.",
    "La tasa por 1.000 nacidos vivos facilita la comparación entre años con distinta cantidad de nacimientos."),
  o_graf = c("Qué son las defunciones esperadas",
    "Los puntos muestran las defunciones registradas. La línea estima cuántas se habrían registrado si desde 2020 hubiera continuado la tendencia de 2005–2019, con los nacimientos que hubo cada año.",
    "La franja muestra el intervalo de predicción del 95 %. La comparación describe cuánto se apartaron los registros de ese escenario."),
  p_ref = c("Qué es la tasa de referencia", AYUDA_TASA_REFERENCIA),
  ini_mapa = c("Cómo leer el mapa",
    "Un color más oscuro indica una tasa más alta. Es la tasa registrada en el último año con datos: defunciones de menores de un año por cada 1.000 nacidos vivos de ese año. Al pasar por el mapa podés ver las defunciones y los nacimientos de cada jurisdicción.",
    "En las provincias con pocos nacimientos, la tasa de un solo año puede variar mucho por azar. En Provincias podés ver también la tasa de referencia, que representa mejor la situación actual, y la evolución de cada jurisdicción."),
  p_mapa = c("Cómo leer el mapa de tasas",
    "Un color más oscuro indica una tasa más alta. La ficha del mapa muestra el período de ajuste de cada jurisdicción. La ayuda junto a «Usar tasa de referencia» explica cómo se elige ese período.",
    "Para comparar las tasas registradas, destildá la tasa de referencia y elegí un año. La opción de tres años suma las defunciones y los nacidos vivos del período antes de calcular la tasa. Seleccioná una jurisdicción en el mapa para agregarla al gráfico de evolución."),
  p_rank = c("Cómo leer el ranking provincial",
    "Las barras muestran las tasas por jurisdicción según la opción del mapa. La línea Argentina marca la tasa nacional registrada para el mismo indicador y período. Cuando las barras muestran tasas de referencia, la línea usa la tasa nacional registrada en el año de referencia."),
  p_serie = c("Cómo comparar la evolución provincial",
    "Cada línea muestra las tasas anuales de una jurisdicción o del país. En jurisdicciones con pocos nacimientos, unas pocas defunciones pueden cambiar mucho la tasa de un año a otro."),
  sa_graf = c("Qué es la tasa de referencia", AYUDA_TASA_REFERENCIA,
    "Las barras muestran la tasa de referencia y los rombos la registrada en el último año con datos. La línea vertical marca la tasa registrada del total del país en ese año. La tabla indica el período de ajuste y el intervalo de confianza del 95 % de la estimación."),
  t_graf = c("Cómo leer los tramos de tendencia",
    "Los puntos muestran las tasas registradas. La línea gris identifica los tramos sin cambio estadísticamente significativo. Si el más reciente viene después de un descenso se muestra en amarillo: la tasa dejó de bajar. Las marcas verticales señalan los quiebres y podés elegir cómo sombrear el fondo.",
    "El fondo y las líneas continuas corresponden a los tramos del método. En Quiebres recientes ponderados cada tasa positiva pertenece a un solo tramo, con ambos extremos incluidos. El año del quiebre es el primero del tramo nuevo y la marca vertical se dibuja entre ese año y el anterior. Pasá el cursor sobre un punto para ver su tramo."),
  t_comp = c("Qué se compara entre métodos",
    "Cada fila aplica un método a la misma serie. Las separaciones señalan los años de quiebre y los colores indican la dirección de la tendencia de cada tramo. El amarillo marca un tramo final en el que la tasa dejó de bajar."),
  t_mapa = c("Qué muestra el mapa de tendencias por provincia",
    "El color indica la tendencia del último tramo detectado por Quiebres recientes ponderados; amarillo quiere decir que la tasa venía bajando y dejó de hacerlo. El inicio puede variar entre jurisdicciones. La tabla y el cursor muestran el período, la variación anual y su intervalo de confianza."),
  pr_graf = c("Cómo leer la proyección",
    "La línea continua muestra los registros. La línea discontinua y los puntos azules muestran los valores proyectados con el modelo y el supuesto de nacimientos elegido.",
    "La franja, o la barra vertical si se proyecta un solo año, muestra el intervalo del 95 %. En el modelo de conteos el intervalo se refiere a la media estimada."),
  d_brecha = c("Qué muestra la brecha entre provincias",
    "La franja va de la tasa provincial más baja a la más alta de cada año y la línea muestra la tasa del total del país. Las jurisdicciones de los extremos pueden cambiar de un año a otro.",
    "Con tasas trienales, cada año se suman las defunciones y los nacidos vivos de ese año y de los dos anteriores. Así pesa menos el azar en las provincias con pocos nacimientos."),
  d_razon = c("Cómo se calcula la diferencia entre las tasas extremas",
    "Muestra cuánto más alta es la tasa provincial más alta que la más baja del mismo año, en porcentaje. Un 100 % indica que la mayor tasa duplica a la menor. Si el porcentaje baja, las provincias de los extremos se acercan."),
  d_nbi = c("Cómo leer la relación con la pobreza estructural",
    "Cada punto es una jurisdicción. El eje horizontal muestra el porcentaje de población con necesidades básicas insatisfechas (NBI) del censo elegido y el vertical, la tasa de referencia, que representa la situación actual. El tamaño del punto es proporcional a los nacidos vivos.",
    "El color indica el cuartil de NBI de cada provincia según el mismo censo, como en el gráfico de cuartiles y en la lista de provincias. Por defecto se usa el censo 2022, el más cercano a la situación actual; con el selector se puede ver el censo 2010.",
    "La recta resume la relación con una regresión ponderada por nacidos vivos. La correlación indica cuán alineados están los puntos: 0 es ninguna relación y 1, una relación lineal perfecta. Describe una asociación entre provincias, no un efecto causal."),
  d_indices = c("Cómo leer los indicadores de desigualdad",
    "Un Gini más alto indica mayor desigualdad de tasas entre jurisdicciones. Para NBI o educación materna, un índice de concentración positivo indica mayor mortalidad en jurisdicciones con más privaciones."),
  q_graf = c("Qué son los cuartiles de NBI",
    "Las jurisdicciones se agrupan por su porcentaje de población con necesidades básicas insatisfechas en el censo elegido (2022 por defecto, o 2010), seis en cada cuartil. La clasificación se mantiene fija para toda la serie 2005–2025. C1 reúne las de menor NBI y C4 las de mayor NBI."),
  i_serie = c("Cómo comparar los países",
    "Las líneas de color muestran los países seleccionados y las grises, el resto. El grupo interinstitucional de las Naciones Unidas (UN IGME) estima las tasas con una metodología común para facilitar las comparaciones."),
  i_rank = c("Qué muestra el ranking de países",
    "Las barras muestran las tasas estimadas por UN IGME para el año elegido. La Argentina está resaltada para facilitar su ubicación.")
)

AYUDA_ESCALA <- "Con la escala logarítmica, una misma variación porcentual ocupa la misma altura en cualquier parte del gráfico: bajar de 30 a 15 se ve igual que bajar de 10 a 5. Sirve para comparar ritmos de cambio entre series de distinto nivel. Los valores iguales a cero no se pueden mostrar en esta escala."
for (k in c("a_serie", "c_serie", "p_serie", "t_graf", "d_brecha", "q_graf", "i_serie")) {
  AYUDA_GRAFICOS[[k]] <- c(AYUDA_GRAFICOS[[k]], AYUDA_ESCALA)
}

BASES <- list(
  indices = list(archivo = "indices_desigualdad.csv", titulo = "Gini e índices de concentración de mortalidad infantil",
                 desc = "Gini anual (1980–2025) e índices de concentración por NBI censal y por educación materna (2001–2025), por componente de edad.",
                 fuente = "Elaboración propia con estadísticas vitales de DEIS y censos del INDEC."),
  tmi = list(archivo = "tmi_jurisdicciones_1980_2025.csv", titulo = "Mortalidad infantil, neonatal y posneonatal por jurisdicción, 1980–2025",
             desc = "Nacidos vivos, defunciones y tasas por 1.000 nacidos vivos, según jurisdicción de residencia de la madre. Total país y 24 jurisdicciones.",
             fuente = "DEIS, Ministerio de Salud de la Nación. Estadísticas vitales."),
  situacion_actual = list(archivo = "situacion_actual_jurisdicciones.csv", titulo = "Tasas de referencia y registradas por jurisdicción, 2025",
                         desc = "Tasas por 1.000 nacidos vivos, por componente de edad, para las 23 provincias y CABA. Incluye el intervalo de confianza de la tasa de referencia, el período y el tipo de ajuste.",
                         fuente = "Observatorio de Mortalidad Infantil. Estadísticas vitales de la DEIS y último tramo del método principal de Tendencias."),
  causas = list(archivo = "causas_2005_2025.csv", titulo = "Defunciones infantiles por grupo de causas, 2005–2025",
                desc = "Defunciones de menores de un año por grupo de causas (CIE-10) y tasa específica por 1.000 nacidos vivos. Total país (2005–2025) y jurisdicciones (2005–2024).",
                fuente = "DEIS. Datos abiertos de defunciones y nacidos vivos."),
  determinantes = list(archivo = "determinantes_2005_2025.csv", titulo = "Características de los nacimientos por jurisdicción, 2005–2025",
                       desc = "Porcentaje de nacidos vivos de madres menores de 20 años, con bajo nivel de instrucción, con bajo peso al nacer y pretérmino; porcentaje de población con NBI (interpolado entre censos). En la Ciudad de Buenos Aires no se informa el nivel de instrucción de 2025, sin especificar en la mayoría de los registros.",
                       fuente = "DEIS (nacidos vivos) e INDEC (censos)."),
  desigualdad = list(archivo = "desigualdad_2005_2025.csv", titulo = "Indicadores de desigualdad entre provincias, 2005–2025",
                     desc = "Indicadores históricos, incluidas las tasas extremas y su razón. El Gini de este archivo usa una curva de Lorenz suavizada.",
                     fuente = "Elaboración propia a partir de DEIS."),
  cuartiles = list(archivo = "cuartiles_nbi_2005_2025.csv", titulo = "Mortalidad infantil por cuartil de NBI, 2005–2025",
                   desc = "Tasas de las provincias agrupadas en cuartiles según el porcentaje de población con necesidades básicas insatisfechas. La columna censo indica con qué censo se armaron los cuartiles (2022 o 2010). C1 = menor NBI.",
                   fuente = "Elaboración propia a partir de DEIS e INDEC."),
  oe = list(archivo = "observadas_esperadas_2020_2024.csv", titulo = "Defunciones observadas y esperadas, 2020–2024",
            desc = "Comparación anual y acumulada desde el comienzo de la pandemia. Los valores esperados prolongan la tendencia 2005–2019 con los nacimientos registrados.",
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
