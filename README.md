# Comercio de tecnologías sanitarias en América Latina y el Caribe

La descarga usa [comtradr](https://docs.ropensci.org/comtradr/reference/ct_get_data.html) y la suscripción gratuita. Trabaja con la revisión HS declarada por cada reportante y aplica la conversión local a HS 2007. La conexión y el procesamiento quedan pendientes de una prueba con datos reales.

El dashboard OPS/CEPAL usa estadísticas anuales de [UN Comtrade](https://comtradeplus.un.org/) y la clasificación sanitaria de OPS en HS 2007. R prepara los datos y Quarto genera un sitio estático en `docs/`. El navegador no necesita una clave.

La serie comienza en 2007. Al ejecutar `descargar_comtrade()`, el cliente consulta los años cerrados desde el más reciente hasta encontrar al menos una economía de ALC con exportaciones e importaciones anuales en TOTAL con una revisión cubierta. La cobertura puede ser parcial. Los errores de conexión o validación interrumpen el proceso. El sitio heredado de BACI seguirá mostrando los datos anteriores hasta que complete el procesamiento y el renderizado.

## 1. Preparar el proyecto

Abra el archivo Rproj y trabaje desde la raíz. Necesita R con el pipe nativo, Quarto y los paquetes siguientes. Si faltan, puede instalarlos desde R.

```r
install.packages(c(
  "comtradr", "pacman", "tidyverse", "dplyr", "readxl", "janitor", "httr2", "jsonlite",
  "digest", "countrycode", "glue", "fs", "plotly", "scales", "reactable",
  "htmltools", "rlang", "knitr", "rmarkdown", "testthat"
))
```

Use dplyr 1.1.1 o posterior para validar las relaciones entre tablas. Los scripts usan pacman, que puede instalar paquetes faltantes. Para trabajar sin conexión, instale las dependencias previamente.

Conserve los archivos locales siguientes.

- `data/rev_paho_2026.xlsx`, hoja `exportable`. Cada código sanitario debe aparecer una sola vez y pertenecer a una categoría de `r/00_config.R`.
- `data/conversion_HS_a_HS2007.xlsx`, hoja `conversion_hs07`. Cada combinación de `hs_version` y `code_original` debe tener un único destino en `code_hs07_mod`. Se respetan las correcciones manuales. H3 se conserva sin cambios. Si aparece una revisión anterior, agregue sus equivalencias a la misma hoja y repita la descarga y el procesamiento.
- `data/country-class.xlsx`, primera hoja. Contiene códigos ISO3 y regiones.
- `data/Data-PCI.csv` para el análisis opcional de complejidad de 2024.

Solicite una clave con acceso a [datos finales de UN Comtrade](https://uncomtrade.org/docs/un-comtrade-api/). Guárdela en el archivo local `.Renviron` de la raíz, excluido de Git. Sustituya el texto de ejemplo y reinicie R.

```text
COMTRADE_API_KEY=su_clave
```

## 2. Probar la conexión y descargar

Ejecute primero este bloque en R. Comprueba la presencia de la clave sin mostrarla.

```r
stopifnot(nzchar(Sys.getenv("COMTRADE_API_KEY")))
source("r/00_ingest_comtrade.R", encoding = "UTF-8")
plan <- plan_comtrade()     # Sólo lee los Excel locales
plan$cobertura
length(plan$lotes)
probar_comtrade()           # Una consulta de prueba
```

La prueba solicita México, producto 300490 y año 2024 en la revisión declarada. Muestra la revisión devuelta y el número de filas por flujo y tipo de socio. No guarda la respuesta ni reutiliza pruebas anteriores.

```r
descargar_comtrade()       # Detectar el corte y completar la serie
```

Se consulta la unión de los códigos de origen que llevan a productos con `hc == 1` y categoría informada. Con los Excel actuales son 192 códigos en 16 lotes de 12 por año para el socio Mundo, más una consulta TOTAL para los denominadores de Balassa. Se conservan las importaciones y exportaciones mundiales de salud. La descarga por socio se limita a reportantes de ALC en grupos de hasta cuatro para los años del Sankey (exportaciones) y el último año (ambas direcciones). No se descarga la matriz bilateral mundial completa.

La [cuota básica](https://uncomtrade.org/docs/subscriptions/) es de hasta 500 llamadas al día y 100.000 registros por llamada. El cliente reserva 450 intentos por ventana móvil de 24 horas y limita el ritmo a 10 por minuto. El contador local `consultas.txt` incluye el piloto y la detección del corte. No refleja reintentos internos de comtradr ni consumos externos. Use una sesión a la vez. Si ya usó parte de la cuota fuera del proyecto, reduzca `comtrade_daily_budget` en `r/00_config.R`. Al alcanzar el límite espere y repita `descargar_comtrade()` con la misma clave.

Cada consulta se guarda en `data/raw/comtrade/HS/<año>/` con sus parámetros, fecha y columnas seleccionadas. No mezcle archivos manuales con esta caché. Si la ejecución se interrumpe, repita el bloque de descarga. Se reutilizan las respuestas ya guardadas.

- Ante HTTP 401 o 403, revise la clave y los permisos de la suscripción.
- Ante HTTP 429, espere a que se restablezca la cuota. Consulte sus límites en el [portal de la API](https://comtradedeveloper.un.org/). Si una respuesta alcanza el límite de registros, reduzca `comtrade_batch_size` o `comtrade_reporter_batch` y vuelva a cargar el script.
- Si aparece un error de esquema, clasificación o cobertura, conserve el mensaje y los parámetros de la consulta. No comparta la clave. Una respuesta por debajo del límite configurado no garantiza por sí sola cobertura completa.

## 3. Procesar y controlar

Una vez completa la caché, el procesamiento no consulta Comtrade ni requiere la clave.

```r
source("r/01_clean_comtrade.R", encoding = "UTF-8")
source("r/04_complexity_indicators.R", encoding = "UTF-8")  # Opcional
source("tests/testthat.R", encoding = "UTF-8")
```

El primer script carga automáticamente la configuración y las funciones de Balassa. Genera las bases de presentación en `data/dashboard/comtrade/` y las de análisis en `data/internal/comtrade/`. Si se interrumpe, vuelva a ejecutarlo completo antes de renderizar.

1. Revise `data/internal/comtrade/cobertura.csv`. Compare países y flujos entre años. Controle `classificationCode`, `mapped`, `total_usd` y `n_health`. Una revisión sin mapa queda fuera del análisis.
2. Contraste una muestra con el portal usando la misma revisión, año, reportante, producto, flujo y socio. Compare `primaryValue` en dólares con los valores RDS en miles de dólares. Revise especialmente el año más reciente.
3. Compruebe que las pruebas de los RDS se hayan ejecutado. Las pruebas cubren claves, participación mundial, balance, orientación de los flujos, unidades y un ejemplo de Balassa. No publique si faltan bases o fallan controles.

## 4. Generar y revisar el sitio

Desde la terminal en la raíz, ejecute el proyecto completo.

```sh
quarto render
```

Revise `docs/index.html`, el panorama regional, una categoría y el agregado de dispositivos. Confirme la fuente, los años, los totales y los vínculos metodológicos antes de publicar en GitHub Pages. El proyecto desactiva `freeze` para que los cambios en los RDS se reflejen aunque no haya cambiado el texto de las páginas.

## 5. Incorporar un año o una revisión

- Para incorporar un año nuevo, vuelva a cargar la ingesta y ejecute `descargar_comtrade()` sin argumentos. Al finalizar se guarda el año en `data/raw/comtrade/HS/corte.rds` para procesar sin conexión. El último Sankey y la comparación de Balassa se ajustan automáticamente. Las descargas de años explícitos no modifican el corte. Repita los pasos 3 y 4.
- Para actualizar un año ya descargado, archive su carpeta fuera de `data/raw/comtrade/HS/` y ejecute, por ejemplo, `descargar_comtrade(2023L)`. Conserve la copia para poder reconstruir la versión anterior. Repita los pasos 3 y 4.
- Si cambia la clasificación sanitaria o regional, vuelva a ejecutar la descarga completa para resolver posibles consultas nuevas y reconstruya las bases. Mantenga el PCI en 2024 mientras no actualice su fuente, los campos y los rótulos de complejidad.
- Los scripts `00_ingest_baci.R` y `01_clean_baci.R` y los insumos previos se conservan para comparación. No forman parte de la actualización con Comtrade.

Consulte la [metodología del sitio](dashboard/metodologia.qmd) y las [notas técnicas de los indicadores](r/NOTAS_METODOLOGICAS.md).
