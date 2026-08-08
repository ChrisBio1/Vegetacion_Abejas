# Abejas y cambio de vegetación y uso de suelo

Tablero Shiny que representa la ocupación documentada de abejas en México sobre
una malla hexagonal de 10 km y la contrasta con el cambio de vegetación y uso
de suelo proyectado entre 2020 y 2050 bajo el escenario tendencial
HadGEM2-ES / RCP 8.5.

---

## Estructura

```
abejas_lulc/
├── 00_verificar.R           Comprobación previa de entorno e insumos
├── 01_preparar_datos.R      Une las fuentes y deriva los indicadores
├── app.R                    Aplicación Shiny
├── R/
│   └── paletas.R            Paletas accesibles y tema gráfico
├── www/
│   └── estilo.css           Hoja de estilo
├── datos_crudos/            Insumos originales
│   ├── malla_hex_10km.gpkg
│   ├── obs_sum.xlsx
│   ├── bau_2020_hadgem2_e5.xlsx
│   └── bau_2050_hadgem2_e5.xlsx
└── datos/
    └── app_data.rds         Generado por 01_preparar_datos.R
```

## Requisitos

R 4.1 o posterior, por el uso de la sintaxis abreviada de funciones anónimas.

```r
install.packages(c(
  "shiny", "bslib", "sf", "dplyr", "tidyr", "readxl", "tibble",
  "leaflet", "ggplot2", "plotly", "DT", "htmltools", "readr"
))
```

El proyecto funciona con ggplot2 3.x y 4.x: el argumento de transformación de
las escalas continuas cambió de nombre en la versión 3.5.0 y el envoltorio
`escala_relleno_log()` de `R/paletas.R` elige el correcto según la versión
instalada.

`sf` requiere GDAL, GEOS y PROJ en el sistema. En Ubuntu:

```bash
sudo apt install libgdal-dev libgeos-dev libproj-dev libudunits2-dev
```

## Ejecución

```r
setwd("abejas_lulc")
source("00_verificar.R")        # paquetes, insumos, esquemas y sintaxis
source("01_preparar_datos.R")   # una sola vez, tarda alrededor de un minuto
shiny::runApp()
```

`00_verificar.R` no modifica nada. Revisa la versión de R, los paquetes, la
sintaxis de los tres scripts, la presencia de los cuatro insumos, sus hojas y
columnas, y el tamaño del cruce entre fuentes. 

---

## Universo de análisis

| Conjunto | Hexágonos |
|---|---|
| Malla completa | 60 054 |
| Hexágonos continentales | 23 502 |
| Con clasificación de cobertura en 2020 y 2050 | 23 440 |
| **Universo del tablero** | **23 179** |

Las capas de cobertura incluyen 261 identificadores ausentes en la malla
continental, y la malla tiene 323 hexágonos sin clasificación. El análisis se
restringe a la intersección con información completa en las tres fuentes.

Los hexágonos sin observaciones de abejas llegan como valor faltante en
`obs_sum`. Se convierten a cero y se conserva un campo separado que distingue
la ausencia de registro del cero medido.

---

## Construcción del indicador

Para cada clase de cobertura se calcula en la línea base 2020:

- **Prevalencia de ocupación**: proporción de hexágonos de esa clase con al
  menos un registro de abejas.
- **Observaciones esperadas**: número medio de observaciones por hexágono.

Ese par de valores es el perfil de la clase. A cada hexágono se le asigna
después el perfil correspondiente a su clase en 2050 y la diferencia entre
ambos perfiles constituye el indicador de cambio, expresado en puntos
porcentuales para la prevalencia y en registros por hexágono para la
intensidad.

Es una **sustitución espacio-por-tiempo**. Supone que la asociación actual
entre cobertura y señal de abejas se mantiene en 2050, de modo que no
incorpora dinámica poblacional, dispersión, respuesta climática directa ni
efectos de configuración del paisaje.

### Advertencia sobre el sesgo

El perfil por clase está dominado por el esfuerzo de muestreo de la ciencia
ciudadana:

| Clase 2020 | Hexágonos | Prevalencia | Observaciones medias |
|---|---:|---:|---:|
| Zona urbana | 100 | 97.0 % | 323.8 |
| Agricultura de temporal | 2 658 | 50.2 % | 10.1 |
| Agricultura de riego | 1 146 | 48.5 % | 19.2 |
| Bosque templado | 4 097 | 22.5 % | 3.3 |
| Matorral | 7 111 | 14.3 % | 1.8 |
| Otro tipo de vegetación natural | 684 | 10.2 % | 0.6 |

La zona urbana concentra casi ciento ochenta veces más observaciones por
hexágono que el matorral. Esa diferencia refleja dónde hay observadores,
caminos y conectividad, no dónde hay más abejas.

Como el escenario tendencial expande agricultura, ganadería y suelo urbano
—que ganan en conjunto 1 835 hexágonos, unos 159 000 km², exactamente lo que
pierden selvas, bosques, matorrales y humedales—, el indicador agregado sube. **Ese signo positivo es un
artefacto del muestreo, no una mejora ecológica.** El tablero lo declara de
forma explícita en la pestaña de interpretación y dedica una figura completa a
hacerlo visible. Cualquier cita de estas cifras debe acompañarse de esa
salvedad.

Corregir el sesgo exigiría una covariable de esfuerzo de muestreo, por ejemplo
el total de registros de todos los taxones por hexágono, que permitiría
modelar la ocupación condicionada a la detección. Esa capa no forma parte de
los insumos disponibles.

---

## Accesibilidad cromática

Cada paleta se evaluó calculando la distancia CIEDE2000 entre todos los pares
de colores bajo visión normal y bajo simulación de protanopía, deuteranopía y
tritanopía (Viénot, Brettel y Mollon 1999). Por debajo de ΔE00 = 10 dos
categorías se vuelven difíciles de separar en un hexágono de la malla.

| Paleta | Peor ΔE00 | Pares por debajo de 10 |
|---|---:|---:|
| Accesible, 8 grupos funcionales | 12.8 | 0 de 28 |
| Accesible, 14 clases detalladas | 8.6 | 7 de 91 |
| Institucional, 14 clases detalladas | 2.5 | 12 de 91 |

La paleta accesible se obtuvo por búsqueda sobre familias de tono
semánticamente plausibles, maximizando la distancia mínima entre pares en los
cuatro modos y acotando saturación y luminosidad. La agrupación en ocho
categorías es la única configuración sin pares por debajo del umbral, y por eso
es la predeterminada.

La paleta institucional reproduce los colores del mapa base y está disponible
desde la barra lateral para mantener continuidad visual con otros productos del
proyecto. Su asignación original recorre una rampa continua siguiendo el orden
alfabético de las clases, de modo que categorías sin relación reciben tonos
contiguos: agricultura de riego, agricultura de temporal y bosque mesófilo
quedan con tres azules verdosos similares. 

Las escalas secuenciales usan cividis y las divergentes una rampa azul-naranja
que evita el contraste rojo-verde. En la matriz de transición las claves del
eje horizontal se colorean con la clase que representan y se oscurecen lo
necesario para alcanzar la razón de contraste 4.5:1 sobre blanco que pide la
norma WCAG 2.1 en nivel AA.

## Matriz de transición

Las clases se ordenan de cobertura natural a cobertura antrópica en lugar de
alfabéticamente. Ese orden convierte la matriz en una estructura de bloques: el
cuadrante inferior izquierdo, delimitado por la línea punteada, concentra las
conversiones de natural a antrópico, que son las relevantes para el argumento.
Las columnas usan claves de tres letras, que aparecen también junto al nombre
completo de cada fila, para evitar el recorte de los rótulos largos.

---

## Fuentes

**Observaciones de abejas.** iNaturalist, 2026. Extracción zonal con
`terra::extract` sobre la malla hexagonal.

**Vegetación y uso de suelo.** Mendoza-Ponce, A., Corona-Núñez, R.O., Galicia,
L. et al. Identifying hotspots of land use cover change under socioeconomic
and climate change scenarios in Mexico. *Ambio* 48, 336–349 (2019).
https://doi.org/10.1007/s13280-018-1085-0. Valor de la moda del ráster por
hexágono.

**Malla hexagonal.** Hexágonos regulares de 10 km entre lados opuestos,
aproximadamente 86.6 km² cada uno. EPSG:4326.
