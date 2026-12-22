# Observatorio de Mortalidad Infantil en Argentina

Aplicación interactiva (R Shiny) con las estadísticas públicas de mortalidad infantil de
la Argentina, 1980–2025: evolución nacional, causas, provincias, desigualdad, comparación
con otros países de América y un módulo de análisis de tendencias con distintos métodos.
Todos los datos pueden descargarse.

Retoma el *Observatorio de mortalidad infantil en Argentina* de la Cátedra de Epidemiología y
Salud Pública de la Facultad de Bioquímica y Ciencias Biológicas (FBCB-UNL), en coordinación
con el Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni» (ANLIS).

Versión 0.9 (diciembre de 2026).

## Secciones

| Sección | Contenido |
|---|---|
| Inicio | Cifras clave y qué es la mortalidad infantil |
| Argentina | Evolución 1980–2025 y causas de defunción. La comparación de defunciones observadas y esperadas está en desarrollo. |
| Provincias | Mapa y ranking con tasas de referencia por defecto y tasas registradas por año o trienio, evolución y comparación de ambas tasas |
| Tendencias | Puntos de quiebre y variación anual porcentual con varios métodos, comparación, tendencias por provincia e informe descargable |
| Proyección | Escenarios de tasas y defunciones por jurisdicción, con un supuesto de nacimientos y descarga |
| Desigualdad | Brecha provincial, Gini anual, concentración por NBI censal y educación materna, y cuartiles de NBI |
| Países | Argentina y otros 26 países de América (UN IGME) |
| Datos | Descarga de todas las bases (CSV y Excel) |
| Metodología | Fuentes, definiciones, métodos y limitaciones |
| Contacto | Propósito, equipo responsable, consultas e instituciones |

## Cómo ejecutarlo

Requiere R ≥ 4.1 y los paquetes `shiny`, `bslib`, `plotly`, `DT`, `strucchange`,
`jsonlite`, `writexl`, `KernSmooth`, `forecast` y `MASS`.

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "strucchange", "jsonlite", "writexl", "KernSmooth", "forecast", "MASS"))
shiny::runApp(".")   # desde la carpeta del repositorio
```

En Windows también puede abrirse con doble clic en `ABRIR_OBSERVATORIO.bat` (la primera vez
actualiza los paquetes si hace falta). La aplicación no necesita conexión a internet para
funcionar: no usa mapas, tipografías ni bibliotecas externas.

Para publicarla en Shiny Server, copiar la carpeta completa a
`/srv/shiny-server/observatorio/` con los paquetes instalados en el servidor.

## Estructura

| Archivo | Contenido |
|---|---|
| `app.R` | Interfaz y servidor |
| `R/metodos_tendencia.R` | Métodos de tendencia (funciones puras, sin Shiny) |
| `R/graficos.R` | Gráficos del módulo de tendencias e informe descargable |
| `R/textos.R` | Descripción de los métodos y de las causas, catálogo de bases y referencias |
| `R/utilidades.R` | Paleta, formato de números, selectores y estilo de los gráficos |
| `www/` | Estilos y tipografía |
| `data/` | Bases que usa la aplicación (CSV) y polígonos de las provincias |
| `fuentes/` | Archivos de origen de cada base |
| `preparar_datos.R` | Construye `data/` a partir de `fuentes/` |
| `R/situacion_actual.R` | Calcula las referencias con el último tramo del método principal de Tendencias |
| `importar_situacion_actual.R` | Importa las salidas del procedimiento original de Bossio a `fuentes/` como antecedente para comparación |

## Datos y fuentes

Todos los datos son públicos, agregados y anónimos.

- **Nacidos vivos y defunciones:** Dirección de Estadísticas e Información de Salud (DEIS),
  Ministerio de Salud de la Nación. Estadísticas vitales, 1980–2025, por jurisdicción de
  residencia de la madre. Las causas de defunción por jurisdicción llegan a 2024; las de
  2025 corresponden al total del país, incluidas las defunciones de residentes en otros
  países y sin lugar especificado.
- **Necesidades básicas insatisfechas:** INDEC, censos nacionales.
- **Comparación entre países:** UN IGME (UNICEF, OMS, Banco Mundial, ONU).
- **Cartografía:** Natural Earth.

Para actualizar los datos, reemplazar los archivos de `fuentes/` y ejecutar
`Rscript preparar_datos.R`.

## Situación actual por jurisdicción

**Provincias → Mapa y evolución** abre con la tasa de referencia para cada jurisdicción
e indicador. El mapa y la tabla muestran el período que seleccionó el procedimiento.
Al destildar esa opción se pueden consultar las tasas registradas por año o agrupar
los tres años que terminan en el año elegido.

**Provincias → Situación actual** compara la tasa registrada con la tasa de referencia para
2025 en las 23 provincias y CABA, para los componentes infantil, neonatal y posneonatal.
La referencia usa la serie completa publicada y el último tramo de
`m_quiebres_recientes()`, el mismo ajuste que muestra Tendencias por defecto.
Para cada componente se usan exclusivamente los conteos y nacimientos del tramo.
Con aumento o descenso significativo se conserva la VAP del tramo. Para
`t = año − año_final`, la exposición efectiva es
`(nacidos_vivos / 1000) × (1 + VAP / 100)^t`. La suma de defunciones dividida
por la suma de exposiciones efectivas estima la tasa final. Con cambio no
significativo se aplica VAP cero y se obtiene la tasa conjunta del tramo.
La descarga incluye la clasificación del tramo, la VAP aplicada y la dispersión
de Pearson (un parámetro libre, el nivel). Con dispersión ≤1 se usa el IC exacto
de Poisson. Con sobredispersión se usa un IC cuasi-Poisson en escala logarítmica
con cuantil t y n−1 grados de libertad. Los intervalos son condicionales al
período y al ritmo elegidos y no incorporan la incertidumbre de esa selección.
La tasa registrada se calcula directamente con los conteos del año final.
Para regenerar la tabla publicada en `data/`, ejecutar desde la carpeta de la app:

```text
Rscript preparar_datos.R
```

El CSV homónimo en `fuentes/` conserva el resultado histórico del procedimiento de
Juan Carlos Bossio, cuya búsqueda partía de cinco años y ampliaba la ventana según
la significación de la pendiente. La preparación actual calcula las referencias
desde la serie DEIS, con independencia de ese archivo histórico.

## Métodos de tendencia

| Método | Estado | Función |
|---|---|---|
| Quiebres recientes ponderados | Por defecto | `m_quiebres_recientes()` |
| Bai–Perron + variación anual porcentual por período | Alternativa | `m_baiperron()` |
| Regresión segmentada con prueba de permutaciones | Antecedente (Bossio et al., 2020) | `m_joinpoint(seleccion = "permutaciones")` |
| Regresión segmentada con BIC en tasas observadas | Alternativa | `m_joinpoint(seleccion = "bic_nci" / "bic_simple")` |
| Serie temporal interrumpida | Alternativa | `m_its()` |
| Períodos a elección / un solo período | Herramientas | `m_manual()`, `m_loglineal()` |

El método principal adapta el modo de tasas de `appProyeccion_v3` (documento
*Proyección de Tuberculosis Notificada*, secciones 4–6) y usa las defunciones de
cada año para medir su precisión. Recorre la serie hacia atrás con ventanas de 12
años. En cada ventana suaviza las tasas por separado y, con pesos que decrecen
exponencialmente hacia el pasado (coeficiente 0,40 por año), propone el año de
corte que más reduce el error ponderado, con `p < 0,05` en la tasa suavizada y una
mejora superior al 2 %. Los cortes requieren al menos tres observaciones de cada lado.

El corte se confirma sobre el logaritmo de las tasas observadas con una regresión
ponderada por la precisión de cada año: su varianza suma `1/defunciones` y una
variación extra común, estimada de forma robusta con las segundas diferencias de
la serie. Los años candidatos van de 8 a 3 años antes del final de la ventana y la
tendencia previa se estima con hasta 18 años. El estadístico es el mayor F de
cambio de pendiente (bisagra continua) entre los candidatos. Su valor p se obtiene
por simulación con el diseño de la regresión (1.999 réplicas, semilla fija), de
modo que tiene en cuenta que el año se eligió mirando los datos. El corte se fija
si `p < 0,05`: en el año propuesto si su propio cambio es significativo o, si no,
en el de mayor F. Sin defunciones, la función confirma el corte como el modo de
tasas original: `p < 0,05` en la tasa suavizada y en la observada en ese mismo año.

Con un corte, la búsqueda se reinicia justo antes de él. Si no se acepta un corte,
se comparan las dos mitades disjuntas de la ventana, con la misma ponderación. Se pasa al BIC simple cuando
las dos muestran una misma dirección significativa y sus IC del 95 % se superponen.
El BIC examina el período hasta el último año de esa ventana. Sin esa coincidencia,
la ventana retrocede seis años. Si dos ventanas seguidas quedan sin corte o faltan
datos para seguir buscando, el BIC examina el período anterior al corte ponderado
más antiguo, o toda la serie si no hubo cortes ponderados. En el ajuste histórico
se consideran hasta dos quiebres y al menos tres observaciones por tramo.

Si la búsqueda ponderada no fija un corte, se evalúa el período cubierto por
las dos primeras ventanas (hasta 18 años) con BIC sobre el logaritmo de las tasas
observadas. Se comparan un modelo sin cortes y uno de un corte con al menos
cuatro observaciones por lado. El corte debe caer en la primera ventana y
separar una tendencia significativa previa de un tramo final con distinta
clasificación. Si se acepta, el BIC histórico se aplica hasta el año anterior a
ese corte.

Dentro de cada descenso o aumento significativo de al menos diez tasas se revisan
períodos de cuatro a ocho años consecutivos, dejando al menos tres observaciones a
cada lado y entre pausas seleccionadas. El recorrido entre la tasa mínima y la
máxima, como porcentaje de la máxima, debe ser como máximo la mitad del cambio
(caída o suba) que predice el tramo para ese período, y el período no debe mostrar
una tendencia significativa propia en la misma dirección que el tramo. Se
incorporan los dos cortes de una pausa solo si reducen el BIC de las regresiones
log-lineales separadas sobre las tasas observadas del tramo que se está revisando;
en cada vuelta se agrega la pausa que más lo reduce. El BIC cuenta dos coeficientes
de regresión y la ubicación por cada corte nuevo. Si una pausa deja entre ella y un
corte un resto de menos de cinco años, ese resto se une al tramo vecino del otro
lado cuando tiene la misma tendencia que el tramo de la pausa; nunca se quitan
cortes recientes.

Si el último tramo es un descenso o un aumento significativo de al menos siete
tasas, se revisan sus últimos cuatro a ocho años como posible meseta final. El
período no debe mostrar una tendencia significativa propia en la misma dirección
que el tramo, el resto del tramo sí debe mostrarla, la pendiente del período debe
ser significativamente más plana que la del resto (prueba t con la dispersión
común) y el corte debe reducir el BIC de las regresiones log-lineales separadas
sobre las tasas observadas del tramo. Entre los períodos que cumplen se elige el
de menor BIC. La búsqueda reciente puede no ver este cambio cuando antes hubo uno
mayor, y las pausas necesitan años a ambos lados.

El último quiebre marca el comienzo del tramo que se muestra en **Tendencia por
provincia**. La línea, la VAP y su intervalo se estiman por separado en cada
tramo mediante regresión log-lineal sobre las tasas observadas positivas,
ponderada por la precisión de cada año, con una dispersión común estimada con
todos los tramos. Cada año
se asigna a un solo tramo. El año de corte se incluye como primera observación del
tramo nuevo. En el gráfico, la marca del quiebre se dibuja entre el último año de
un tramo y el primero del siguiente. Al pasar el cursor sobre un dato se indica
el tramo que lo incluye. Los intervalos y valores p son exploratorios y dependen
de los cortes elegidos.

El mapa colorea cada jurisdicción según la tendencia de su último tramo
detectado para el indicador y rango seleccionados. El verde indica descenso; el amarillo
(«dejó de bajar»), un tramo sin cambio significativo que viene después de un descenso; el
gris, los otros casos sin cambio significativo. La tabla provincial, el
cursor del mapa y la descarga informan su período, VAP e intervalo. La duración
del último tramo surge de los quiebres de cada serie. La tasa de referencia y
la proyección también usan el último tramo detectado para su ajuste.

## Comparación histórica y proyección

La comparación se muestra como «En desarrollo». `PUBLICAR_OBSERVADAS_ESPERADAS` en
`app.R` habilita el gráfico, la tabla y la base descargable cuando se publique.

La comparación de defunciones se fijó desde 2020 por el inicio de la pandemia en
Argentina. Las esperadas se obtienen al prolongar la referencia 2005–2019 con
los nacidos vivos registrados. La fila final es el total acumulado del período.

**Proyección** usa el último tramo del período de ajuste y el algoritmo de
`appProyeccion_v3`. Con 20 defunciones o más en todos los años, usa suavizado
exponencial simple u Holt, con amortiguación cuando hay datos suficientes. Si algún año tiene menos de 20, ajusta
binomial negativa o Poisson con nacimientos como exposición. Por defecto los
nacidos vivos se mantienen constantes a partir del último dato seleccionado.
Los intervalos del modo de tasas proceden del modelo sobre la tasa suavizada.
En el modo de conteos son intervalos orientativos de la media. La descarga
incluye el modelo, el tramo de ajuste y el supuesto de nacimientos.

## Desigualdad

La pestaña permite elegir el componente infantil, neonatal o posneonatal.
El Gini ponderado por nacidos vivos cubre 1980–2025. El índice de concentración
por NBI usa los cinco censos de 1980 a 2022. El de educación materna usa
secundaria incompleta en 2001–2025 e incluye primaria incompleta como sensibilidad.
En 2025 la Ciudad de Buenos Aires tiene la instrucción materna sin especificar en el 92 %
de los nacimientos; se la ubica según los casos conocidos.
Un valor positivo indica mayor mortalidad en las jurisdicciones más desfavorecidas.
Los datos se pueden descargar para el indicador y la medida seleccionados.

## Trabajos relacionados

- Bossio JC, Sanchis I, Herrero MB, Armando GA, Arias SJ. Mortalidad infantil y
  desigualdades sociales en Argentina, 1980-2017. Rev Panam Salud Publica. 2020;44:e127.
  https://doi.org/10.26633/RPSP.2020.127
- Datos y código del análisis 1980–2024:
  https://github.com/sanchisivan/infant-mortality-argentina-1980-2024

## Licencias

La tipografía Lato se distribuye con licencia SIL Open Font License 1.1
(`www/fuentes/LICENCIA_Lato_OFL.txt`). Los datos provienen de fuentes públicas: al
reutilizarlos, citar la fuente original.

## Contacto

Conceptualización y desarrollo del sistema:

- **Dr. Juan Carlos Bossio** — Instituto Nacional de Enfermedades Respiratorias «Dr. Emilio Coni»
  (ANLIS) y Cátedra de Epidemiología y Salud Pública, FBCB-UNL.
- **Dr. Iván Sanchis** — Facultad de Bioquímica y Ciencias Biológicas, FBCB-UNL.

Consultas y sugerencias: sanchisivan@fbcb.unl.edu.ar o jcbossio29@gmail.com
