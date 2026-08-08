# ==============================================================================
# Abejas y cambio de cobertura
# Tablero de ocupación de abejas frente al cambio de vegetación y uso de suelo
# en México, escenario tendencial 2020 -> 2050 (HadGEM2-ES, RCP 8.5)
#
# Requiere haber ejecutado antes: 01_preparar_datos.R
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(leaflet)
  library(ggplot2)
  library(DT)
  library(htmltools)
  library(plotly)
})

source("R/paletas.R", encoding = "UTF-8")

# ------------------------------------------------------------------------------
# Datos
# ------------------------------------------------------------------------------

if (!file.exists("datos/app_data.rds")) {
  stop("No se encontró datos/app_data.rds. Ejecuta primero 01_preparar_datos.R")
}

.dat    <- readRDS("datos/app_data.rds")
HEX     <- .dat$hex
PERFIL  <- .dat$perfil
META    <- .dat$meta
rm(.dat)

HEX_TAB <- st_drop_geometry(HEX)          # copia sin geometría para cálculos
ESTADOS <- sort(unique(HEX$estado))
CLASES  <- ORDEN_CLASES[ORDEN_CLASES %in% unique(c(HEX$lulc_2020, HEX$lulc_2050))]
AREA_HEX <- 86.6                           # km² por hexágono

# ------------------------------------------------------------------------------
# Catálogo de indicadores del mapa
# ------------------------------------------------------------------------------

INDICADORES <- list(
  "obs" = list(
    nombre = "Observaciones de abejas (2020)",
    unidad = "registros por hexágono",
    tipo   = "continuo",
    desc   = "Suma de observaciones de abejas registradas en iNaturalist dentro de cada hexágono."
  ),
  "registro" = list(
    nombre = "Presencia de registro de abejas",
    unidad = "sí / no",
    tipo   = "binario",
    desc   = "Indica si el hexágono acumula al menos una observación de abejas."
  ),
  "cobertura_2020" = list(
    nombre = "Vegetación y uso de suelo, 2020",
    unidad = "clase de cobertura",
    tipo   = "cobertura",
    desc   = "Clasificación de vegetación y uso de suelo en la línea base."
  ),
  "cobertura_2050" = list(
    nombre = "Vegetación y uso de suelo, 2050 tendencial",
    unidad = "clase de cobertura",
    tipo   = "cobertura",
    desc   = "Clasificación proyectada bajo el escenario tendencial de cambio de uso de suelo."
  ),
  "cambio" = list(
    nombre = "Cambio de clase de cobertura",
    unidad = "permanece / cambia",
    tipo   = "cambio",
    desc   = "Hexágonos cuya clase de cobertura difiere entre 2020 y 2050."
  ),
  "perdida_natural" = list(
    nombre = "Conversión de cobertura natural a antrópica",
    unidad = "sí / no",
    tipo   = "binario",
    desc   = "Hexágonos que pasan de un grupo natural a agricultura, ganadería o suelo urbano."
  ),
  "d_prev" = list(
    nombre = "Cambio en la prevalencia esperada de ocupación",
    unidad = "puntos porcentuales",
    tipo   = "divergente",
    desc   = "Diferencia entre la prevalencia de ocupación asociada a la clase de 2050 y la de 2020."
  ),
  "d_esp" = list(
    nombre = "Cambio en las observaciones esperadas",
    unidad = "registros por hexágono",
    tipo   = "divergente",
    desc   = "Diferencia entre las observaciones medias asociadas a la clase de 2050 y la de 2020."
  ),
  "afectacion" = list(
    nombre = "Nivel de afectación",
    unidad = "categoría ordinal",
    tipo   = "afectacion",
    desc   = "Síntesis del cambio en prevalencia esperada en cinco categorías."
  )
)

OPCIONES_IND <- setNames(names(INDICADORES), vapply(INDICADORES, \(x) x$nombre, character(1)))

# ------------------------------------------------------------------------------
# Construcción de la capa del mapa según el indicador elegido
# ------------------------------------------------------------------------------

capa_indicador <- function(id, detalle, estilo, d) {

  info <- INDICADORES[[id]]

  if (info$tipo == "continuo") {
    v <- d$obs
    cortes <- c(0, 1, 3, 10, 30, 100, 300, 1000, max(c(v, 1001)) + 1)
    pal <- colorBin(RAMPA_SECUENCIAL, domain = v, bins = cortes,
                    na.color = "#EFEFEF", right = FALSE)
    return(list(v = v, pal = pal, titulo = "Observaciones", unidad = info$unidad,
                txt = fmt_num(v), tipo = "num"))
  }

  if (info$tipo == "binario") {
    v <- factor(ifelse(d[[id]], "Sí", "No"), levels = c("No", "Sí"))
    pal <- colorFactor(PAL_BINARIA, levels = c("No", "Sí"), na.color = "#EFEFEF")
    return(list(v = v, pal = pal, titulo = info$nombre, unidad = info$unidad,
                txt = as.character(v), tipo = "cat"))
  }

  if (info$tipo == "cambio") {
    v <- factor(ifelse(d$cambio, "Cambia de clase", "Permanece"),
                levels = c("Permanece", "Cambia de clase"))
    pal <- colorFactor(PAL_CAMBIO, levels = levels(v), na.color = "#EFEFEF")
    return(list(v = v, pal = pal, titulo = "Cobertura 2020-2050", unidad = info$unidad,
                txt = as.character(v), tipo = "cat"))
  }

  if (info$tipo == "cobertura") {
    anio <- if (id == "cobertura_2020") "2020" else "2050"
    paleta <- if (detalle == "grupo") paleta_grupos(estilo) else paleta_clases(estilo)
    bruto  <- as.character(d[[paste0(if (detalle == "grupo") "grupo_" else "lulc_", anio)]])

    # La leyenda solo lista las categorías presentes, sin alterar la asignación
    # de color: cada clase conserva su tono en cualquier subconjunto.
    niveles <- names(paleta)[names(paleta) %in% unique(bruto)]
    v   <- factor(bruto, levels = niveles)
    pal <- colorFactor(unname(paleta[niveles]), levels = niveles, na.color = "#EFEFEF")
    tit <- paste(if (detalle == "grupo") "Grupo funcional" else "Clase de cobertura", anio)

    return(list(v = v, pal = pal, titulo = tit, unidad = info$unidad,
                txt = as.character(v), tipo = "cat"))
  }

  if (info$tipo == "divergente") {
    v <- d[[id]]
    lim <- max(abs(v), na.rm = TRUE)
    lim <- if (!is.finite(lim) || lim == 0) 1 else lim
    pal <- colorNumeric(RAMPA_DIVERGENTE, domain = c(-lim, lim), na.color = "#EFEFEF")
    dig <- if (id == "d_prev") 1 else 2
    return(list(v = v, pal = pal,
                titulo = if (id == "d_prev") "Δ prevalencia (pp)" else "Δ registros esperados",
                unidad = info$unidad,
                txt = paste0(ifelse(v > 0, "+", ""), formatC(v, format = "f", digits = dig)),
                tipo = "num"))
  }

  # afectación
  niveles <- names(PAL_AFECTACION)[names(PAL_AFECTACION) %in% unique(as.character(d$afectacion))]
  v   <- factor(as.character(d$afectacion), levels = niveles)
  pal <- colorFactor(unname(PAL_AFECTACION[niveles]), levels = niveles, na.color = "#EFEFEF")
  list(v = v, pal = pal, titulo = "Nivel de afectación", unidad = info$unidad,
       txt = as.character(v), tipo = "cat")
}

# ------------------------------------------------------------------------------
# Tema visual
# ------------------------------------------------------------------------------

tema_app <- bs_theme(
  version    = 5,
  bg         = "#FFFFFF",
  fg         = COLORES_UI$tinta,
  primary    = COLORES_UI$acento,
  secondary  = COLORES_UI$tinta_suave,
  base_font  = font_google("Inter", local = FALSE),
  heading_font = font_google("Inter Tight", local = FALSE),
  code_font  = font_google("IBM Plex Mono", local = FALSE),
  "border-color"  = COLORES_UI$linea,
  "body-bg"       = COLORES_UI$fondo,
  "card-cap-bg"   = "#FFFFFF",
  "card-border-color" = COLORES_UI$linea,
  "font-size-base" = "0.92rem"
)

# ==============================================================================
# INTERFAZ
# ==============================================================================

tarjeta_kpi <- function(id_valor, etiqueta, nota = NULL) {
  div(class = "kpi",
      div(class = "kpi-valor", textOutput(id_valor, inline = TRUE)),
      div(class = "kpi-etiqueta", etiqueta),
      if (!is.null(nota)) div(class = "kpi-nota", nota)
  )
}

ui <- page_sidebar(

  title = div(
    class = "titulo-app",
    span(class = "titulo-principal",
         "Ocupación de abejas y cambio de vegetación y uso de suelo"),
    span(class = "titulo-secundario",
         "México \u00b7 malla hexagonal de 10 km \u00b7 escenario tendencial 2020\u20132050")
  ),
  theme = tema_app,
  fillable = FALSE,   # el mapa tiene altura propia; las demás pestañas se desplazan
  window_title = "Abejas y cambio de cobertura",

  tags$head(
    tags$link(rel = "stylesheet", href = "estilo.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),

  # ---------------------------------------------------------------- barra lateral
  sidebar = sidebar(
    width = 330,
    class = "barra",

    div(class = "grupo-control",
        div(class = "control-rotulo", "Indicador"),
        selectInput("indicador", NULL, choices = OPCIONES_IND,
                    selected = "d_prev", width = "100%"),
        div(class = "control-ayuda", textOutput("ayuda_indicador"))
    ),

    div(class = "grupo-control",
        div(class = "control-rotulo", "Entidad federativa"),
        selectInput("estado", NULL,
                    choices = c("Nacional (32 entidades)" = "__todos__", ESTADOS),
                    selected = "__todos__", width = "100%")
    ),

    div(class = "grupo-control",
        div(class = "control-rotulo", "Cambio de vegetación y uso de suelo"),
        selectInput("clase_origen", "Clase en 2020",
                    choices = c("Todas" = "__todas__", CLASES),
                    selected = "__todas__", width = "100%"),
        selectInput("clase_destino", "Clase en 2050",
                    choices = c("Todas" = "__todas__", CLASES),
                    selected = "__todas__", width = "100%"),
        radioButtons("filtro_cambio", "Hexágonos a mostrar",
                     choices = c("Todos" = "todos",
                                 "Solo los que cambian de clase" = "cambian",
                                 "Solo conversión natural a antrópica" = "natural"),
                     selected = "todos")
    ),

    div(class = "grupo-control",
        div(class = "control-rotulo", "Presentación"),
        radioButtons("detalle", "Nivel de la leyenda de cobertura",
                     choices = c("Grupos funcionales (8)" = "grupo",
                                 "Clases detalladas (14)" = "clase"),
                     selected = "grupo"),
        radioButtons("paleta", "Paleta de coberturas",
                     choices = c("Accesible" = "accesible",
                                 "Institucional" = "institucional"),
                     selected = "accesible"),
        div(class = "control-ayuda", textOutput("ayuda_paleta")),
        checkboxInput("solo_registro", "Restringir a hexágonos con registro de abejas",
                      value = FALSE)
    ),

    div(class = "grupo-control",
        downloadButton("descargar", "Descargar tabla del mapa (CSV)",
                       class = "btn-descarga")
    ),

    div(class = "pie-barra",
        "Malla hexagonal de 10 km. Paletas verificadas para deficiencia de visión al color."
    )
  ),

  # -------------------------------------------------------------------- contenido
  navset_card_underline(
    id = "pestanas",

    nav_panel(
      "Mapa",
      div(class = "fila-kpi",
          tarjeta_kpi("kpi_hex",    "Hexágonos en el mapa", "unidades de 10 km"),
          tarjeta_kpi("kpi_cambio", "Cambian de clase", "porcentaje del subconjunto"),
          tarjeta_kpi("kpi_obs",    "Observaciones de abejas", "iNaturalist, 2020"),
          tarjeta_kpi("kpi_delta",  "Δ prevalencia media", "puntos porcentuales")
      ),
      div(class = "caja-mapa", leafletOutput("mapa", height = "100%")),
      div(class = "nota-mapa", textOutput("leyenda_pie"))
    ),

    nav_panel(
      "Interpretación",
      div(class = "lienzo",
          uiOutput("interpretacion")
      )
    ),

    nav_panel(
      "Estadísticas",
      div(class = "lienzo",
          div(class = "bloque",
              h3("Perfil de ocupación por clase de cobertura"),
              p(class = "bajada",
                "Prevalencia de hexágonos con registro y observaciones medias por hexágono en la línea base 2020. Este perfil es el que se transfiere a las clases proyectadas para 2050."),
              plotOutput("g_perfil", height = "420px")
          ),
          div(class = "bloque",
              h3("Superficie ganada y perdida por clase"),
              p(class = "bajada",
                "Saldo neto de hexágonos entre 2020 y 2050 dentro del subconjunto filtrado."),
              plotOutput("g_saldo", height = "360px")
          ),
          div(class = "bloque",
              h3("Relación entre presión de cambio y señal de abejas"),
              p(class = "bajada",
                "Cada punto es una clase de cobertura. El eje horizontal muestra el saldo de superficie y el vertical las observaciones esperadas por hexágono en escala logarítmica. El tamaño representa el total de observaciones acumuladas."),
              plotlyOutput("g_dispersion", height = "440px")
          ),
          div(class = "bloque",
              h3("Matriz de transición de coberturas"),
              p(class = "bajada",
                "Número de hexágonos que pasan de cada clase de 2020, en las filas, a cada clase de 2050, en las columnas. Las clases se ordenan de cobertura natural a cobertura antrópica, de modo que el cuadrante inferior izquierdo concentra las conversiones que interesan. Las columnas usan claves de tres letras que aparecen también junto al nombre completo de cada fila."),
              plotOutput("g_transicion", height = "520px")
          ),
          div(class = "bloque",
              h3("Distribución de observaciones por grupo funcional"),
              p(class = "bajada",
                "Escala logarítmica. Esta figura hace visible el sesgo de esfuerzo de muestreo que condiciona toda la interpretación."),
              plotOutput("g_sesgo", height = "360px")
          )
      )
    ),

    nav_panel(
      "Tabla",
      div(class = "lienzo",
          div(class = "bloque",
              h3("Datos utilizados en el mapa"),
              p(class = "bajada",
                "La tabla refleja exactamente el subconjunto representado. El botón de descarga de la barra lateral exporta este mismo contenido en formato CSV con codificación UTF-8."),
              DTOutput("tabla")
          )
      )
    ),

    nav_panel(
      "Metadatos",
      div(class = "lienzo", uiOutput("metadatos"))
    )
  )
)

# ==============================================================================
# SERVIDOR
# ==============================================================================

server <- function(input, output, session) {

  # -------------------------------------------------------------- subconjunto
  datos <- reactive({
    d <- HEX

    if (input$estado != "__todos__")        d <- d[d$estado == input$estado, ]
    if (input$clase_origen != "__todas__")  d <- d[d$lulc_2020 == input$clase_origen, ]
    if (input$clase_destino != "__todas__") d <- d[d$lulc_2050 == input$clase_destino, ]

    if (input$filtro_cambio == "cambian")  d <- d[d$cambio, ]
    if (input$filtro_cambio == "natural")  d <- d[d$perdida_natural, ]
    if (isTRUE(input$solo_registro))       d <- d[d$registro, ]

    d
  })

  datos_tab <- reactive(st_drop_geometry(datos()))

  output$ayuda_indicador <- renderText({
    INDICADORES[[input$indicador]]$desc
  })

  output$ayuda_paleta <- renderText({
    if (identical(input$paleta, "institucional"))
      "Colores del mapa base existente. No cumple el criterio de separabilidad: bajo protanopía, doce de los noventa y un pares de clases quedan por debajo del umbral."
    else
      "Optimizada para visión normal, protanopía, deuteranopía y tritanopía."
  })

  pal_clases_act <- reactive(paleta_clases(input$paleta))
  pal_grupos_act <- reactive(paleta_grupos(input$paleta))

  # ---------------------------------------------------------------------- KPI
  output$kpi_hex <- renderText({
    fmt_num(nrow(datos_tab()))
  })

  output$kpi_cambio <- renderText({
    d <- datos_tab()
    if (nrow(d) == 0) return("—")
    paste0(formatC(100 * mean(d$cambio), format = "f", digits = 1), " %")
  })

  output$kpi_obs <- renderText({
    d <- datos_tab()
    if (nrow(d) == 0) return("—")
    fmt_num(sum(d$obs))
  })

  output$kpi_delta <- renderText({
    d <- datos_tab()
    if (nrow(d) == 0) return("—")
    fmt_pp(mean(d$d_prev, na.rm = TRUE))
  })

  # ---------------------------------------------------------------------- mapa
  output$mapa <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 3)) |>
      addProviderTiles(providers$CartoDB.PositronNoLabels, group = "Base clara") |>
      addProviderTiles(providers$CartoDB.PositronOnlyLabels,
                       options = providerTileOptions(opacity = 0.85)) |>
      setView(lng = -102.5, lat = 23.6, zoom = 5) |>
      addScaleBar(position = "bottomleft",
                  options = scaleBarOptions(imperial = FALSE))
  })

  observe({
    d <- datos()
    prox <- leafletProxy("mapa") |>
      clearGroup("hex") |>
      removeControl("leyenda")

    if (nrow(d) == 0) {
      showNotification("Ningún hexágono cumple los criterios seleccionados.",
                       type = "warning", duration = 4)
      return(invisible(NULL))
    }

    capa <- capa_indicador(input$indicador, input$detalle, input$paleta, d)
    info <- INDICADORES[[input$indicador]]

    etiquetas <- sprintf(
      "<div class='tip'><span class='tip-id'>%s</span><span class='tip-val'>%s</span></div>",
      d$hex_id, capa$txt
    ) |> lapply(HTML)

    popups <- sprintf(
      "<div class='pop'>
         <div class='pop-id'>%s</div>
         <div class='pop-estado'>%s</div>
         <table class='pop-tabla'>
           <tr><td>%s</td><td class='pop-num'>%s</td></tr>
           <tr class='pop-sep'><td>Cobertura 2020</td><td class='pop-num'>%s</td></tr>
           <tr><td>Cobertura 2050</td><td class='pop-num'>%s</td></tr>
           <tr class='pop-sep'><td>Observaciones 2020</td><td class='pop-num'>%s</td></tr>
           <tr><td>Δ prevalencia esperada</td><td class='pop-num'>%s</td></tr>
           <tr><td>Nivel de afectación</td><td class='pop-num'>%s</td></tr>
         </table>
       </div>",
      d$hex_id, d$estado,
      htmlEscape(capa$titulo), htmlEscape(capa$txt),
      htmlEscape(d$lulc_2020), htmlEscape(d$lulc_2050),
      fmt_num(d$obs),
      fmt_pp(d$d_prev),
      as.character(d$afectacion)
    )

    contorno <- if (nrow(d) <= 4000) 0.25 else 0

    prox |>
      addPolygons(
        data = d,
        group = "hex",
        fillColor = capa$pal(capa$v),
        fillOpacity = 0.85,
        stroke = contorno > 0,
        color = "#FFFFFF",
        weight = contorno,
        smoothFactor = 0.5,
        label = etiquetas,
        labelOptions = labelOptions(
          textsize = "12px", direction = "auto", sticky = FALSE,
          style = list("font-family" = "Inter, sans-serif",
                       "border-color" = COLORES_UI$linea,
                       "box-shadow" = "0 2px 6px rgba(22,35,46,.12)")
        ),
        popup = popups,
        popupOptions = popupOptions(maxWidth = 320, closeButton = TRUE),
        highlightOptions = highlightOptions(weight = 1.6, color = COLORES_UI$tinta,
                                            fillOpacity = 0.95, bringToFront = TRUE)
      ) |>
      addLegend(
        position = "bottomright",
        pal = capa$pal,
        values = capa$v,
        title = HTML(sprintf("<span class='leyenda-tit'>%s</span><span class='leyenda-uni'>%s</span>",
                             htmlEscape(capa$titulo), htmlEscape(info$unidad))),
        opacity = 0.9,
        na.label = "Sin dato",
        layerId = "leyenda"
      )
  })

  output$leyenda_pie <- renderText({
    d <- datos_tab()
    paste0(
      "Se representan ", fmt_num(nrow(d)), " hexágonos de ", fmt_num(nrow(HEX_TAB)),
      " del universo nacional. Fuentes: iNaturalist (2026) y Mendoza-Ponce et al. (2019). ",
      "Proyección geográfica WGS 84."
    )
  })

  # ------------------------------------------------------------ interpretación
  output$interpretacion <- renderUI({
    d <- datos_tab()

    if (nrow(d) == 0) {
      return(div(class = "bloque",
                 h3("Sin datos"),
                 p(class = "bajada",
                   "La combinación de filtros no devuelve hexágonos. Amplía el criterio de clase de origen o destino.")))
    }

    n        <- nrow(d)
    n_cambio <- sum(d$cambio)
    p_cambio <- 100 * n_cambio / n
    n_nat    <- sum(d$perdida_natural)
    obs_tot  <- sum(d$obs)
    prev_obs <- 100 * mean(d$registro)
    d_media  <- mean(d$d_prev, na.rm = TRUE)

    perd <- sum(d$d_prev < -2, na.rm = TRUE)
    gana <- sum(d$d_prev >  2, na.rm = TRUE)
    obs_riesgo <- sum(d$obs[d$d_prev < -2], na.rm = TRUE)

    # transiciones dominantes
    top_trans <- d |>
      filter(cambio) |>
      count(transicion, sort = TRUE) |>
      head(5)

    # clases que pierden y ganan superficie
    saldo_loc <- full_join(
      count(d, clase = lulc_2020, name = "n20"),
      count(d, clase = lulc_2050, name = "n50"),
      by = "clase"
    ) |>
      mutate(across(c(n20, n50), \(x) coalesce(x, 0L)), saldo = n50 - n20) |>
      arrange(saldo)

    pierde <- saldo_loc |> filter(saldo < 0) |> head(3)
    gana_s <- saldo_loc |> filter(saldo > 0) |> arrange(desc(saldo)) |> head(3)

    ambito <- if (input$estado == "__todos__") "el territorio continental de México"
              else paste0("la entidad de ", input$estado)

    tagList(

      div(class = "bloque",
          h3("Lectura general"),
          p(class = "parrafo",
            "En ", strong(ambito), " el subconjunto seleccionado reúne ",
            strong(fmt_num(n)), " hexágonos, equivalentes a unos ",
            strong(paste0(fmt_num(n * AREA_HEX), " km²")), ". De ellos, ",
            strong(paste0(fmt_num(n_cambio), " (", formatC(p_cambio, format = "f", digits = 1), " %)")),
            " modifican su clase de vegetación y uso de suelo entre 2020 y 2050 bajo el escenario tendencial, y ",
            strong(fmt_num(n_nat)),
            " corresponden a conversiones de cobertura natural hacia usos agrícolas, ganaderos o urbanos."),
          p(class = "parrafo",
            "El acervo de abejas asociado a este subconjunto asciende a ",
            strong(fmt_num(obs_tot)), " observaciones, concentradas en el ",
            strong(paste0(formatC(prev_obs, format = "f", digits = 1), " %")),
            " de los hexágonos. La ocupación documentada es, por tanto, un fenómeno espacialmente agregado: la mayor parte de la malla no tiene ningún registro.")
      ),

      div(class = "bloque",
          h3("Dirección del cambio esperado"),
          p(class = "parrafo",
            "Al transferir a cada hexágono el perfil de ocupación de su clase proyectada, ",
            strong(fmt_num(perd)), " hexágonos muestran un descenso de más de dos puntos porcentuales en la prevalencia esperada de ocupación y ",
            strong(fmt_num(gana)), " un incremento equivalente. El cambio medio es de ",
            strong(fmt_pp(d_media)), "."),
          p(class = "parrafo",
            "Los hexágonos con descenso concentran hoy ",
            strong(fmt_num(obs_riesgo)), " observaciones, es decir el ",
            strong(paste0(formatC(100 * obs_riesgo / max(obs_tot, 1), format = "f", digits = 1), " %")),
            " del acervo del subconjunto. Ese porcentaje es la medida más directa del riesgo: indica qué proporción de la evidencia acumulada sobre abejas se ubica en territorios que perderán idoneidad aparente.")
      ),

      div(class = "bloque destacado",
          h3("Advertencia sobre el signo del indicador"),
          p(class = "parrafo",
            "El balance agregado tiende a ser positivo, y esto no debe leerse como una mejora de las condiciones para las abejas. Las clases antrópicas concentran densidades de registro muy superiores a las naturales: la zona urbana promedia ",
            strong(paste0(formatC(PERFIL$media_obs[PERFIL$clase == "Zona urbana"], format = "f", digits = 0), " observaciones")),
            " por hexágono frente a ",
            strong(paste0(formatC(PERFIL$media_obs[PERFIL$clase == "Matorral"], format = "f", digits = 1), " en matorral")),
            ". Esa diferencia refleja el esfuerzo de muestreo de la ciencia ciudadana, que se acumula donde hay personas, caminos y conectividad, no una mayor riqueza de polinizadores."),
          p(class = "parrafo",
            "En consecuencia, una expansión de la superficie agrícola y urbana eleva mecánicamente el indicador. La lectura defendible es la inversa: el escenario tendencial desplaza el territorio hacia coberturas donde la señal observada está inflada por el muestreo y donde la literatura documenta menor diversidad de abejas silvestres. Conviene apoyarse en la pestaña de estadísticas, en la figura de distribución por grupo funcional, para dimensionar el sesgo antes de citar cualquier cifra.")
      ),

      div(class = "bloque",
          h3("Transiciones dominantes"),
          if (nrow(top_trans) == 0)
            p(class = "parrafo", "Ningún hexágono del subconjunto cambia de clase.")
          else
            tagList(
              p(class = "parrafo", "Las cinco transiciones más frecuentes concentran el grueso de la dinámica:"),
              tags$ul(class = "lista",
                      lapply(seq_len(nrow(top_trans)), \(i)
                             tags$li(strong(top_trans$transicion[i]), ": ",
                                     fmt_num(top_trans$n[i]), " hexágonos"))
              )
            )
      ),

      div(class = "bloque",
          h3("Balance de superficie"),
          fluidRow(
            column(6,
                   h4("Clases que retroceden"),
                   if (nrow(pierde) == 0) p(class = "parrafo", "Ninguna clase pierde superficie.")
                   else tags$ul(class = "lista",
                                lapply(seq_len(nrow(pierde)), \(i)
                                       tags$li(strong(pierde$clase[i]), ": ",
                                               fmt_num(pierde$saldo[i]), " hexágonos (",
                                               fmt_num(abs(pierde$saldo[i]) * AREA_HEX), " km² menos)")))
            ),
            column(6,
                   h4("Clases que avanzan"),
                   if (nrow(gana_s) == 0) p(class = "parrafo", "Ninguna clase gana superficie.")
                   else tags$ul(class = "lista",
                                lapply(seq_len(nrow(gana_s)), \(i)
                                       tags$li(strong(gana_s$clase[i]), ": +",
                                               fmt_num(gana_s$saldo[i]), " hexágonos (",
                                               fmt_num(gana_s$saldo[i] * AREA_HEX), " km² más)")))
            )
          )
      ),

      div(class = "bloque",
          h3("Alcance del análisis"),
          p(class = "parrafo",
            "El indicador se construye por sustitución espacio-por-tiempo: se asume que la relación observada hoy entre cobertura y señal de abejas se mantiene en 2050. No incorpora dinámica poblacional, dispersión, respuesta al clima ni efectos de configuración del paisaje. Tampoco corrige el esfuerzo de muestreo, porque los datos disponibles no incluyen una covariable de esfuerzo."),
          p(class = "parrafo",
            "Los resultados son adecuados para identificar dónde se concentra la presión de cambio sobre territorios con evidencia de abejas. No lo son para estimar magnitudes de pérdida poblacional.")
      )
    )
  })

  # --------------------------------------------------------------- estadísticas
  perfil_local <- reactive({
    d <- datos_tab()
    if (nrow(d) == 0) return(NULL)
    d |>
      group_by(clase = lulc_2020) |>
      summarise(n_hex = n(), prevalencia = mean(registro),
                media_obs = mean(obs), total_obs = sum(obs), .groups = "drop") |>
      left_join(PERFIL |> select(clase, grupo), by = "clase")
  })

  output$g_perfil <- renderPlot({
    pf <- perfil_local()
    validate(need(!is.null(pf) && nrow(pf) > 0, "Sin datos para el subconjunto seleccionado."))

    largo <- pf |>
      transmute(clase, grupo,
                `Prevalencia de ocupación (%)` = 100 * prevalencia,
                `Observaciones medias por hexágono` = media_obs) |>
      pivot_longer(-c(clase, grupo), names_to = "metrica", values_to = "valor")

    orden <- pf |> arrange(media_obs) |> pull(clase)
    largo$clase <- factor(largo$clase, levels = orden)

    ggplot(largo, aes(x = valor, y = clase, fill = grupo)) +
      geom_col(width = 0.68) +
      facet_wrap(~metrica, scales = "free_x") +
      scale_fill_manual(values = pal_grupos_act(), name = "Grupo funcional", drop = FALSE) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
      labs(x = NULL, y = NULL,
           caption = "Línea base 2020. La escala de cada panel es independiente.") +
      tema_academico() +
      theme(panel.grid.major.y = element_blank(),
            legend.position = "bottom")
  }, res = 96)

  output$g_saldo <- renderPlot({
    d <- datos_tab()
    validate(need(nrow(d) > 0, "Sin datos para el subconjunto seleccionado."))

    s <- full_join(count(d, clase = lulc_2020, name = "n20"),
                   count(d, clase = lulc_2050, name = "n50"), by = "clase") |>
      mutate(across(c(n20, n50), \(x) coalesce(x, 0L)),
             saldo = n50 - n20,
             signo = ifelse(saldo >= 0, "Avanza", "Retrocede")) |>
      filter(saldo != 0) |>
      arrange(saldo)

    validate(need(nrow(s) > 0, "Ninguna clase cambia de superficie en este subconjunto."))
    s$clase <- factor(s$clase, levels = s$clase)

    ggplot(s, aes(x = saldo, y = clase, fill = signo)) +
      geom_col(width = 0.68) +
      geom_vline(xintercept = 0, colour = COLORES_UI$tinta, linewidth = 0.4) +
      scale_fill_manual(values = c("Retrocede" = "#004C6D", "Avanza" = "#A8410A"),
                        name = NULL) +
      scale_x_continuous(labels = \(x) fmt_num(x)) +
      labs(x = "Saldo neto de hexágonos, 2050 menos 2020", y = NULL,
           caption = paste0("Un hexágono equivale aproximadamente a ", AREA_HEX, " km².")) +
      tema_academico() +
      theme(panel.grid.major.y = element_blank(), legend.position = "bottom")
  }, res = 96)

  output$g_dispersion <- renderPlotly({
    d <- datos_tab()
    validate(need(nrow(d) > 0, "Sin datos para el subconjunto seleccionado."))

    s <- full_join(count(d, clase = lulc_2020, name = "n20"),
                   count(d, clase = lulc_2050, name = "n50"), by = "clase") |>
      mutate(across(c(n20, n50), \(x) coalesce(x, 0L))) |>
      filter(n20 > 0) |>
      mutate(saldo_pct = 100 * (n50 - n20) / n20) |>
      left_join(perfil_local() |> select(clase, media_obs, total_obs, prevalencia, grupo),
                by = "clase") |>
      filter(!is.na(media_obs), total_obs > 0)

    validate(need(nrow(s) > 0, "No hay clases con observaciones en este subconjunto."))

    s <- s |>
      mutate(tooltip = paste0(
        clase, "\n",
        "Saldo de superficie: ", ifelse(saldo_pct > 0, "+", ""),
        formatC(saldo_pct, format = "f", digits = 1), " %\n",
        "Observaciones medias por hexágono: ", formatC(media_obs, format = "f", digits = 2), "\n",
        "Prevalencia de ocupación: ", formatC(100 * prevalencia, format = "f", digits = 1), " %\n",
        "Observaciones acumuladas: ", fmt_num(total_obs)
      ))

    g <- ggplot(s, aes(x = saldo_pct, y = media_obs, size = total_obs,
                       colour = grupo, text = tooltip)) +
      geom_vline(xintercept = 0, colour = COLORES_UI$linea, linewidth = 0.6) +
      geom_point(alpha = 0.85) +
      scale_colour_manual(values = pal_grupos_act(), name = "Grupo funcional", drop = FALSE) +
      scale_size_area(max_size = 18, guide = "none") +
      scale_y_log10() +
      labs(x = "Saldo de superficie 2020 a 2050 (%)",
           y = "Observaciones medias por hexágono (escala log)") +
      tema_academico()

    ggplotly(g, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.22, x = 0,
                           font = list(family = "Inter, sans-serif", size = 11)),
             font = list(family = "Inter, sans-serif"),
             margin = list(t = 20)) |>
      config(displayModeBar = FALSE)
  })

  output$g_transicion <- renderPlot({
    d <- datos_tab()
    validate(need(nrow(d) > 0, "Sin datos para el subconjunto seleccionado."))

    presentes <- ORDEN_CLASES[ORDEN_CLASES %in% unique(c(d$lulc_2020, d$lulc_2050))]
    codigos   <- unname(COD_CLASE[presentes])
    filas     <- paste0(presentes, "  (", codigos, ")")

    m <- d |>
      count(lulc_2020, lulc_2050, name = "n") |>
      complete(lulc_2020 = presentes, lulc_2050 = presentes, fill = list(n = 0)) |>
      mutate(
        col = factor(unname(COD_CLASE[lulc_2050]), levels = codigos),
        fil = factor(paste0(lulc_2020, "  (", unname(COD_CLASE[lulc_2020]), ")"),
                     levels = rev(filas)),
        permanece = lulc_2020 == lulc_2050
      )

    # Frontera entre el bloque natural y el antrópico
    k <- sum(presentes %in% CLASES_NATURALES)
    corte_x <- if (k > 0 && k < length(presentes)) k + 0.5 else NA_real_
    corte_y <- if (!is.na(corte_x)) length(presentes) - k + 0.5 else NA_real_

    # Las claves del eje horizontal se colorean con la clase que representan,
    # oscurecidas lo necesario para alcanzar contraste 4.5:1 sobre blanco.
    col_texto <- texto_legible(unname(pal_clases_act()[presentes]))

    # El umbral se calcula fuera de aes(): dentro, ggplot desaconseja acceder
    # al data frame por nombre porque salta la máscara de datos.
    umbral_texto <- max(m$n) * 0.08

    g <- ggplot(m, aes(x = col, y = fil)) +
      geom_tile(aes(fill = ifelse(n == 0, NA, n)),
                colour = "#FFFFFF", linewidth = 0.6) +
      geom_tile(data = dplyr::filter(m, permanece),
                fill = NA, colour = COLORES_UI$tinta, linewidth = 0.7) +
      geom_text(aes(label = ifelse(n == 0, "", fmt_num(n)),
                    colour = ifelse(n > umbral_texto, "sobre_claro", "sobre_oscuro")),
                size = 3.1) +
      escala_relleno_log() +
      scale_colour_manual(values = c("sobre_claro"  = "#16232E",
                                     "sobre_oscuro" = "#E8EDF1"),
                          guide = "none") +
      scale_x_discrete(position = "top", expand = expansion(add = 0.5)) +
      scale_y_discrete(expand = expansion(add = 0.5))

    if (!is.na(corte_x)) {
      g <- g +
        geom_vline(xintercept = corte_x, colour = COLORES_UI$tinta_suave,
                   linewidth = 0.7, linetype = "22") +
        geom_hline(yintercept = corte_y, colour = COLORES_UI$tinta_suave,
                   linewidth = 0.7, linetype = "22")
    }

    g +
      labs(x = NULL, y = NULL,
           caption = paste0(
             "Las clases van de cobertura natural a cobertura antrópica; la línea punteada marca la frontera entre ambos bloques.\n",
             "El recuadro sobre la diagonal indica permanencia. El cuadrante inferior izquierdo reúne las conversiones de natural a antrópico.\n",
             "Escala de color logarítmica. Las celdas vacías indican transiciones no observadas.")) +
      tema_academico() +
      theme(
        panel.grid = element_blank(),
        axis.text.x = element_text(colour = col_texto, face = "plain",
                                   size = 9.5, margin = margin(b = 4)),
        axis.text.y = element_text(hjust = 1, size = 9.5),
        axis.ticks  = element_blank(),
        plot.margin = margin(6, 10, 6, 6)
      )
  }, res = 96)

  output$g_sesgo <- renderPlot({
    d <- datos_tab()
    validate(need(nrow(d) > 0, "Sin datos para el subconjunto seleccionado."))

    ggplot(d, aes(x = grupo_2020, y = obs + 1, fill = grupo_2020)) +
      geom_boxplot(outlier.size = 0.5, outlier.colour = COLORES_UI$tinta_suave,
                   outlier.alpha = 0.35, width = 0.6, linewidth = 0.35,
                   colour = COLORES_UI$tinta) +
      scale_fill_manual(values = pal_grupos_act(), guide = "none", drop = FALSE) +
      scale_y_log10(breaks = c(1, 2, 4, 11, 31, 101, 1001),
                    labels = c("0", "1", "3", "10", "30", "100", "1 000")) +
      scale_x_discrete(labels = \(x) gsub(" y ", "\ny ", x)) +
      labs(x = NULL, y = "Observaciones por hexágono (escala log, desplazada en 1)",
           caption = "Las coberturas antrópicas presentan densidades de registro superiores. El patrón responde al esfuerzo de muestreo de la ciencia ciudadana.") +
      tema_academico() +
      theme(panel.grid.major.x = element_blank())
  }, res = 96)

  # --------------------------------------------------------------------- tabla
  tabla_export <- reactive({
    d <- datos_tab()
    d |>
      transmute(
        hex_id,
        estado,
        cobertura_2020 = lulc_2020,
        cobertura_2050 = lulc_2050,
        grupo_2020     = as.character(grupo_2020),
        grupo_2050     = as.character(grupo_2050),
        cambia_clase   = ifelse(cambio, "Sí", "No"),
        conversion_natural_antropica = ifelse(perdida_natural, "Sí", "No"),
        observaciones_2020 = obs,
        con_registro   = ifelse(registro, "Sí", "No"),
        prevalencia_esperada_2020 = round(prev_2020, 4),
        prevalencia_esperada_2050 = round(prev_2050, 4),
        delta_prevalencia_pp      = round(d_prev, 2),
        registros_esperados_2020  = round(esp_2020, 3),
        registros_esperados_2050  = round(esp_2050, 3),
        delta_registros_esperados = round(d_esp, 3),
        nivel_afectacion = as.character(afectacion)
      )
  })

  output$tabla <- renderDT({
    datatable(
      tabla_export(),
      rownames = FALSE,
      class = "compact stripe hover",
      options = list(
        pageLength = 15,
        lengthMenu = c(10, 15, 25, 50, 100),
        scrollX = TRUE,
        dom = "lfrtip",
        language = list(
          search = "Buscar:", lengthMenu = "Mostrar _MENU_ registros",
          info = "Registros _START_ a _END_ de _TOTAL_",
          infoEmpty = "Sin registros", zeroRecords = "Sin coincidencias",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      ),
      colnames = c(
        "Hexágono", "Entidad", "Cobertura 2020", "Cobertura 2050",
        "Grupo 2020", "Grupo 2050", "Cambia", "Conversión natural a antrópica",
        "Observaciones 2020", "Con registro",
        "Prevalencia 2020", "Prevalencia 2050", "Δ prevalencia (pp)",
        "Registros esperados 2020", "Registros esperados 2050",
        "Δ registros esperados", "Nivel de afectación"
      )
    )
  })

  output$descargar <- downloadHandler(
    filename = function() {
      ambito <- if (input$estado == "__todos__") "nacional"
                else gsub("[^A-Za-z]", "", input$estado)
      paste0("abejas_cobertura_", ambito, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      if (requireNamespace("readr", quietly = TRUE)) {
        # write_excel_csv antepone la marca BOM, de modo que Excel abre bien los acentos
        readr::write_excel_csv(tabla_export(), file, na = "")
      } else {
        utils::write.csv(tabla_export(), file, row.names = FALSE,
                         fileEncoding = "UTF-8", na = "")
      }
    }
  )

  # ----------------------------------------------------------------- metadatos
  output$metadatos <- renderUI({

    v    <- META$variables
    proc <- META$proceso

    ficha <- function(x) {
      div(class = "ficha",
          div(class = "ficha-id", x$variable_id),
          div(class = "ficha-nombre", x$variable_nombre),
          tags$dl(class = "ficha-dl",
                  tags$dt("Tipo de dato"), tags$dd(x$tipo_dato),
                  tags$dt("Unidades"), tags$dd(ifelse(is.na(x$unidades), "Adimensional", x$unidades)),
                  tags$dt("Descripción"), tags$dd(x$descripcion),
                  tags$dt("Fuente"), tags$dd(x$fuente),
                  tags$dt("Referencia"), tags$dd(x$referencia)
          )
      )
    }

    tagList(
      div(class = "bloque",
          h3("Variables"),
          p(class = "bajada", "Ficha técnica de cada capa de origen, tal como viene declarada en sus catálogos."),
          div(class = "rejilla-fichas",
              lapply(seq_len(nrow(v)), \(i) ficha(as.list(v[i, ])))
          )
      ),

      div(class = "bloque",
          h3("Indicadores derivados"),
          p(class = "bajada", "Construidos en este tablero a partir de las capas anteriores."),
          tags$table(class = "tabla-meta",
                     tags$thead(tags$tr(tags$th("Indicador"), tags$th("Unidad"), tags$th("Definición"))),
                     tags$tbody(
                       lapply(names(INDICADORES), \(k) tags$tr(
                         tags$td(INDICADORES[[k]]$nombre),
                         tags$td(INDICADORES[[k]]$unidad),
                         tags$td(INDICADORES[[k]]$desc)
                       ))
                     )
          )
      ),

      div(class = "bloque",
          h3("Procesamiento"),
          tags$dl(class = "ficha-dl ancho",
                  tags$dt("Unidad de análisis"), tags$dd(proc$resolucion),
                  tags$dt("Sistema de referencia"), tags$dd(proc$crs),
                  tags$dt("Malla original"), tags$dd(paste0(fmt_num(proc$malla_original), " hexágonos, incluidos los marinos")),
                  tags$dt("Malla continental"), tags$dd(paste0(fmt_num(proc$malla_continental), " hexágonos")),
                  tags$dt("Universo de análisis"), tags$dd(paste0(fmt_num(proc$universo), " hexágonos con información completa en las tres capas")),
                  tags$dt("Extracción de abejas"), tags$dd(proc$extraccion_obs),
                  tags$dt("Extracción de cobertura"), tags$dd(proc$extraccion_lulc),
                  tags$dt("Tratamiento de vacíos"), tags$dd("Los hexágonos sin observaciones se registran como cero y se distingue explícitamente la ausencia de registro."),
                  tags$dt("Fecha de preparación"), tags$dd(proc$fecha_preparacion)
          )
      ),

      div(class = "bloque",
          h3("Método del indicador de cambio"),
          p(class = "parrafo",
            "Para cada clase de cobertura se estima en 2020 la proporción de hexágonos con al menos un registro de abejas y el número medio de observaciones por hexágono. Esos dos valores conforman el perfil de la clase. A cada hexágono se le asigna después el perfil de su clase de 2050, y la diferencia entre ambos perfiles constituye el indicador de cambio."),
          p(class = "parrafo",
            "El procedimiento es una sustitución espacio-por-tiempo. Supone que la asociación actual entre cobertura y señal de abejas se conserva, lo que descarta dinámica poblacional, dispersión y respuesta climática directa."),
          p(class = "parrafo",
            "La principal limitación es el esfuerzo de muestreo. Los registros de ciencia ciudadana se acumulan en zonas accesibles y pobladas, de manera que las clases antrópicas presentan densidades artificialmente altas. El indicador debe interpretarse como cambio en la señal observada, nunca como cambio en la abundancia de polinizadores.")
      ),

      div(class = "bloque",
          h3("Accesibilidad cromática"),
          p(class = "parrafo",
            "Cada paleta se evaluó calculando la distancia CIEDE2000 entre todos los pares de colores bajo visión normal y bajo simulación de protanopía, deuteranopía y tritanopía según el modelo de Viénot, Brettel y Mollon. La cifra relevante es la distancia mínima en el peor de los cuatro modos: por debajo de diez, dos categorías se vuelven difíciles de separar en superficies pequeñas como un hexágono de la malla."),
          tags$table(class = "tabla-meta",
                     tags$thead(tags$tr(tags$th("Paleta"), tags$th("Peor ΔE00"),
                                        tags$th("Pares por debajo de 10"))),
                     tags$tbody(
                       tags$tr(tags$td("Accesible, 8 grupos funcionales"),
                               tags$td("12.8"), tags$td("0 de 28")),
                       tags$tr(tags$td("Accesible, 14 clases detalladas"),
                               tags$td("8.6"), tags$td("7 de 91")),
                       tags$tr(tags$td("Institucional, 14 clases detalladas"),
                               tags$td("2.5"), tags$td("12 de 91"))
                     )),
          p(class = "parrafo",
            "La paleta accesible se obtuvo por búsqueda sobre familias de tono semánticamente plausibles, maximizando la distancia mínima entre pares en los cuatro modos y acotando saturación y luminosidad para conservar un registro visual sobrio. La agrupación en ocho categorías es la única configuración que no deja ningún par por debajo del umbral, y por eso es la predeterminada."),
          p(class = "parrafo",
            "La paleta institucional reproduce los colores del mapa base y se ofrece para mantener la continuidad visual con otros productos del proyecto. Su asignación original recorre una rampa continua siguiendo el orden alfabético de las clases, de manera que categorías sin relación entre sí reciben tonos contiguos: agricultura de riego, agricultura de temporal y bosque mesófilo quedan con tres azules verdosos casi idénticos. Conviene reservarla para figuras de acompañamiento y no para el mapa principal."),
          p(class = "parrafo",
            "Las escalas secuenciales usan cividis y las divergentes una rampa azul-naranja que evita el contraste rojo-verde. En la matriz de transición, las claves del eje horizontal se colorean con la clase que representan y se oscurecen lo necesario para alcanzar la razón de contraste 4.5:1 sobre blanco que pide la norma WCAG 2.1 en nivel AA.")
      )
    )
  })
}

shinyApp(ui, server)
