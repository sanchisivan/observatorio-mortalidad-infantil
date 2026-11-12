# Observatorio de Mortalidad Infantil en Argentina

Aplicación interactiva (R Shiny) con las estadísticas públicas de mortalidad infantil de
la Argentina, 1980–2024: evolución nacional, causas, provincias, desigualdad, comparación
con otros países de América y un módulo de análisis de tendencias con distintos métodos.
Todos los datos pueden descargarse.

Retoma el *Observatorio de mortalidad infantil en Argentina* del Área de Epidemiología y
Salud Pública de la Facultad de Bioquímica y Ciencias Biológicas (Universidad Nacional del
Litoral), en coordinación con el Instituto Nacional de Enfermedades Respiratorias
«Emilio Coni» (ANLIS).

> **Prototipo en desarrollo (versión 0.4, noviembre de 2026).** Los contenidos y los
> resultados están sujetos a revisión.

## Secciones

| Sección | Contenido |
|---|---|
| Inicio | Cifras clave y qué es la mortalidad infantil |
| Argentina | Evolución 1980–2024, causas de defunción, defunciones observadas y esperadas desde 2020 |
| Provincias | Mapa, ranking, evolución por jurisdicción y tabla |
| Desigualdad | Brecha entre provincias, índice de Gini y cuartiles de NBI |
| Países | Argentina y otros 26 países de América (UN IGME) |
| Tendencias | Puntos de quiebre y variación anual porcentual con varios métodos, comparación e informe descargable |
| Datos | Descarga de todas las bases (CSV y Excel) |
| Metodología | Fuentes, definiciones, métodos y limitaciones |

## Cómo ejecutarlo

Requiere R ≥ 4.1 y los paquetes `shiny`, `bslib`, `plotly`, `DT`, `strucchange`,
`jsonlite` y `writexl`.

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "strucchange", "jsonlite", "writexl"))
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
| `www/` | Estilos, tipografía y carpeta para logos institucionales |
| `data/` | Bases que usa la aplicación (CSV) y polígonos de las provincias |
| `fuentes/` | Archivos de origen de cada base |
| `preparar_datos.R` | Construye `data/` a partir de `fuentes/` |

## Datos y fuentes

Todos los datos son públicos, agregados y anónimos.

- **Nacidos vivos y defunciones:** Dirección de Estadísticas e Información de Salud (DEIS),
  Ministerio de Salud de la Nación. Estadísticas vitales, 1980–2024, por jurisdicción de
  residencia de la madre.
- **Necesidades básicas insatisfechas:** INDEC, censos nacionales.
- **Comparación entre países:** UN IGME (UNICEF, OMS, Banco Mundial, ONU).
- **Cartografía:** Natural Earth (provisoria).

Para actualizar los datos, reemplazar los archivos de `fuentes/` y ejecutar
`Rscript preparar_datos.R`.

## Métodos de tendencia

| Método | Estado | Función |
|---|---|---|
| Bai–Perron + variación anual porcentual por período | Por defecto | `m_baiperron()` |
| Joinpoint + test de permutaciones | Antecedente (Bossio et al., 2020) | `m_joinpoint(seleccion = "permutaciones")` |
| Joinpoint + BIC | Alternativa | `m_joinpoint(seleccion = "bic_nci" / "bic_simple")` |
| Segmentación retrospectiva | En desarrollo | `m_retrospectiva()` |
| Segmentación descriptiva por signos | En desarrollo | `m_signos()` |
| Serie temporal interrumpida | Alternativa | `m_its()` |
| Períodos a elección / un solo período | Herramientas | `m_manual()`, `m_loglineal()` |

Los métodos «en desarrollo» son propuestas del equipo todavía no validadas: se incluyen
para explorarlos y compararlos. El test de permutaciones de Joinpoint es una implementación
propia; para publicaciones se recomienda verificar con el programa del National Cancer
Institute.

## Estética

Toma la paleta de la FBCB-UNL (verde `#009F2F`, gris pizarra `#333C4E`, azul petróleo
`#0E4D64`, lima `#B5C800`) y la tipografía Lato, con identidad propia. Los colores de los
gráficos están verificados para daltonismo y se definen en `R/utilidades.R`. Los logos
institucionales se agregan copiándolos en `www/logos/` (ver `LEEME.txt` de esa carpeta).

## Pendientes

- Cartografía oficial del Instituto Geográfico Nacional.
- Comparación internacional con todos los países de UN IGME.
- Validación del test de permutaciones contra el programa Joinpoint.
- Revisión de textos y logos institucionales.

## Trabajos relacionados

- Bossio JC, Sanchis I, Herrero MB, Armando GA, Arias SJ. Mortalidad infantil y
  desigualdades sociales en Argentina, 1980-2017. Rev Panam Salud Publica. 2020;44:e127.
  https://doi.org/10.26633/RPSP.2020.127
- Datos y código del análisis 1980–2024:
  https://github.com/sanchisivan/infant-mortality-argentina-1980-2024

## Licencias

La tipografía Lato se distribuye con licencia SIL Open Font License 1.1
(`www/fuentes/LICENCIA_Lato_OFL.txt`). Los datos provienen de fuentes públicas: al
reutilizarlos, citar la fuente original. La licencia del código está por definirse.
