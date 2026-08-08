# ==============================================================================
# Paletas, orden de clases y tema gráfico
#
# Criterio de accesibilidad
# -------------------------
# Cada paleta se evaluó calculando la distancia CIEDE2000 entre todos los pares
# de colores bajo visión normal y bajo simulación de protanopía, deuteranopía y
# tritanopía (Viénot, Brettel y Mollon 1999). El valor reportado es la distancia
# mínima en el peor de los cuatro modos: por debajo de 10 dos categorías se
# vuelven difíciles de separar en superficies pequeñas.
#
#   Paleta                        peor ΔE00    pares por debajo de 10
#   Accesible, 8 grupos               12.8               0 de 28
#   Accesible, 14 clases               8.6               7 de 91
#   Institucional, 14 clases           2.5              12 de 91
#
# El mapa usa ocho grupos funcionales de forma predeterminada.
# ==============================================================================

# --- Orden de las clases ------------------------------------------------------
# De cobertura natural a cobertura antrópica. Este orden hace que la matriz de
# transición se lea por bloques y que las conversiones queden en un cuadrante
# identificable.

ORDEN_CLASES <- c(
  "Bosque templado", "Bosque mesófilo",
  "Selvas perennifolias", "Selvas caducifolias",
  "Matorral", "Otro tipo de vegetación natural",
  "Pastizales naturales",
  "Vegetación hidrófila", "Cuerpos de agua",
  "Agricultura de temporal", "Agricultura de riego",
  "Pastizales para ganadería",
  "Zona urbana", "Sin vegetación"
)

CLASES_NATURALES <- ORDEN_CLASES[1:9]

# Claves de tres letras para los ejes donde el nombre completo no cabe
COD_CLASE <- c(
  "Bosque templado"                 = "BTe",
  "Bosque mesófilo"                 = "BMe",
  "Selvas perennifolias"            = "SPe",
  "Selvas caducifolias"             = "SCa",
  "Matorral"                        = "Mat",
  "Otro tipo de vegetación natural" = "OVN",
  "Pastizales naturales"            = "PNa",
  "Vegetación hidrófila"            = "VHi",
  "Cuerpos de agua"                 = "CAg",
  "Agricultura de temporal"         = "ATe",
  "Agricultura de riego"            = "ARi",
  "Pastizales para ganadería"       = "PGa",
  "Zona urbana"                     = "ZUr",
  "Sin vegetación"                  = "SVe"
)

# Agrupación funcional
GRUPO_DE_CLASE <- c(
  "Bosque templado"                 = "Bosques templados",
  "Bosque mesófilo"                 = "Bosques templados",
  "Selvas perennifolias"            = "Selvas",
  "Selvas caducifolias"             = "Selvas",
  "Matorral"                        = "Matorrales y otra natural",
  "Otro tipo de vegetación natural" = "Matorrales y otra natural",
  "Pastizales naturales"            = "Pastizales naturales",
  "Vegetación hidrófila"            = "Agua y vegetación hidrófila",
  "Cuerpos de agua"                 = "Agua y vegetación hidrófila",
  "Agricultura de temporal"         = "Agricultura",
  "Agricultura de riego"            = "Agricultura",
  "Pastizales para ganadería"       = "Ganadería",
  "Zona urbana"                     = "Urbano y sin vegetación",
  "Sin vegetación"                  = "Urbano y sin vegetación"
)

ORDEN_GRUPOS <- unique(unname(GRUPO_DE_CLASE))

# ==============================================================================
# Paleta accesible
# Optimizada por búsqueda sobre familias de tono semánticamente plausibles,
# maximizando la distancia mínima entre pares en los cuatro modos de visión y
# acotando saturación y luminosidad para conservar el registro visual sobrio.
# ==============================================================================

PAL_GRUPOS_ACC <- c(
  "Bosques templados"           = "#549670",
  "Selvas"                      = "#3E6F64",
  "Matorrales y otra natural"   = "#C4BC45",
  "Pastizales naturales"        = "#E2DEA2",
  "Agua y vegetación hidrófila" = "#A9A7DD",
  "Agricultura"                 = "#5B4433",
  "Ganadería"                   = "#BC5B2F",
  "Urbano y sin vegetación"     = "#8B5496"
)

PAL_CLASES_ACC <- c(
  "Bosque templado"                 = "#3D6650",
  "Bosque mesófilo"                 = "#4D8061",
  "Selvas perennifolias"            = "#5C9991",
  "Selvas caducifolias"             = "#2E4A4C",
  "Matorral"                        = "#BEAC93",
  "Otro tipo de vegetación natural" = "#B6B568",
  "Pastizales naturales"            = "#998D5C",
  "Vegetación hidrófila"            = "#246AA8",
  "Cuerpos de agua"                 = "#93ADBE",
  "Agricultura de temporal"         = "#EACC9A",
  "Agricultura de riego"            = "#E0D8CC",
  "Pastizales para ganadería"       = "#532D28",
  "Zona urbana"                     = "#E4C8E2",
  "Sin vegetación"                  = "#943885"
)

# ==============================================================================
# Paleta institucional
# Tomada del mapa base de  Bastien-Olvera et al. (2026) para conservar la continuidad visual con otros
# productos del proyecto. Los colores se muestrearon de la leyenda original.
#
# ==============================================================================

PAL_CLASES_INST <- c(
  "Agricultura de riego"            = "#285068",
  "Agricultura de temporal"         = "#2D6677",
  "Bosque mesófilo"                 = "#357D84",
  "Bosque templado"                 = "#4D958D",
  "Cuerpos de agua"                 = "#73AA8B",
  "Matorral"                        = "#B9BB74",
  "Otro tipo de vegetación natural" = "#E2B65D",
  "Pastizales naturales"            = "#DC9246",
  "Pastizales para ganadería"       = "#D27943",
  "Selvas caducifolias"             = "#C3624B",
  "Selvas perennifolias"            = "#AA5660",
  "Sin vegetación"                  = "#8D4E78",
  "Vegetación hidrófila"            = "#6F5D65",
  "Zona urbana"                     = "#526F4A"
)[ORDEN_CLASES]

PAL_GRUPOS_INST <- c(
  "Bosques templados"           = "#4D958D",
  "Selvas"                      = "#AA5660",
  "Matorrales y otra natural"   = "#B9BB74",
  "Pastizales naturales"        = "#DC9246",
  "Agua y vegetación hidrófila" = "#6F5D65",
  "Agricultura"                 = "#2D6677",
  "Ganadería"                   = "#D27943",
  "Urbano y sin vegetación"     = "#526F4A"
)

# --- Selectores ---------------------------------------------------------------

paleta_clases <- function(estilo = "accesible") {
  if (identical(estilo, "institucional")) PAL_CLASES_INST else PAL_CLASES_ACC
}

paleta_grupos <- function(estilo = "accesible") {
  if (identical(estilo, "institucional")) PAL_GRUPOS_INST else PAL_GRUPOS_ACC
}

# --- Ordinal de afectación ----------------------------------------------------
PAL_AFECTACION <- c(
  "Pérdida marcada"      = "#004C6D",
  "Pérdida moderada"     = "#7BA7BC",
  "Sin cambio relevante" = "#EDEDED",
  "Ganancia moderada"    = "#EFA96B",
  "Ganancia marcada"     = "#A8410A"
)

# --- Binarias -----------------------------------------------------------------
PAL_BINARIA <- c("No" = "#DCE3E8", "Sí" = "#0072B2")
PAL_CAMBIO  <- c("Permanece" = "#DCE3E8", "Cambia de clase" = "#D55E00")

# --- Divergente y secuencial continuas ----------------------------------------
RAMPA_DIVERGENTE <- c("#004C6D", "#5E8CA4", "#B9CBD6", "#F2F2F2",
                      "#F0C9A8", "#DC8B4E", "#A8410A")

RAMPA_SECUENCIAL <- c("#00224E", "#123570", "#3B496C", "#575D6D", "#707173",
                      "#8A8779", "#A69D75", "#C4B56C", "#E4CF5B", "#FFEA46")

# --- Identidad visual del tablero ---------------------------------------------
COLORES_UI <- list(
  tinta      = "#16232E",
  tinta_suave= "#5B6B7A",
  linea      = "#DFE5EB",
  papel      = "#FFFFFF",
  fondo      = "#F6F8FA",
  acento     = "#0F5E77",
  acento_2   = "#B5651D"
)

# --- Contraste ----------------------------------------------------------------
# Varias clases tienen colores claros que no se leen como texto sobre blanco.
# Esta función los oscurece hasta alcanzar la razón de contraste 4.5:1 que pide
# la norma WCAG 2.1 nivel AA, conservando el tono.

luminancia_relativa <- function(hex) {
  v <- grDevices::col2rgb(hex) / 255
  f <- function(c) ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)
  as.numeric(0.2126 * f(v[1, ]) + 0.7152 * f(v[2, ]) + 0.0722 * f(v[3, ]))
}

contraste_sobre_blanco <- function(hex) 1.05 / (luminancia_relativa(hex) + 0.05)

texto_legible <- function(hex, objetivo = 4.5) {
  vapply(hex, function(h) {
    k <- 1
    col <- h
    while (contraste_sobre_blanco(col) < objetivo && k > 0.05) {
      k <- k - 0.05
      v <- grDevices::col2rgb(h) * k
      col <- grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255)
    }
    col
  }, character(1), USE.NAMES = FALSE)
}

# --- Escala de relleno logarítmica --------------------------------------------
escala_relleno_log <- function(nombre = "Hexágonos", na_valor = "#F4F6F8") {
  args <- list(
    colours  = RAMPA_SECUENCIAL,
    na.value = na_valor,
    name     = nombre,
    labels   = function(x) fmt_num(x)
  )
  clave <- if (utils::packageVersion("ggplot2") >= "3.5.0") "transform" else "trans"
  args[[clave]] <- "log10"
  do.call(ggplot2::scale_fill_gradientn, args)
}

# --- Tema para ggplot2 --------------------------------------------------------
tema_academico <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text  = ggplot2::element_text(colour = COLORES_UI$tinta, face = "plain"),
      plot.title = ggplot2::element_text(size = base_size * 1.05, face = "plain",
                                         colour = COLORES_UI$tinta,
                                         margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(size = base_size * 0.85,
                                            colour = COLORES_UI$tinta_suave,
                                            margin = ggplot2::margin(b = 12)),
      plot.caption = ggplot2::element_text(size = base_size * 0.75,
                                           colour = COLORES_UI$tinta_suave,
                                           hjust = 0, face = "plain",
                                           margin = ggplot2::margin(t = 10)),
      axis.title = ggplot2::element_text(size = base_size * 0.85,
                                         colour = COLORES_UI$tinta_suave),
      axis.text  = ggplot2::element_text(size = base_size * 0.8,
                                         colour = COLORES_UI$tinta_suave),
      panel.grid.major = ggplot2::element_line(colour = COLORES_UI$linea,
                                               linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(size = base_size * 0.8,
                                           colour = COLORES_UI$tinta_suave),
      legend.text  = ggplot2::element_text(size = base_size * 0.78),
      legend.key.height = grid::unit(10, "pt"),
      legend.key.width  = grid::unit(16, "pt"),
      strip.text = ggplot2::element_text(size = base_size * 0.82,
                                         colour = COLORES_UI$tinta,
                                         face = "plain"),
      plot.margin = ggplot2::margin(6, 10, 6, 6)
    )
}

# --- Utilidades de formato ----------------------------------------------------
fmt_num <- function(x, dig = 0) {
  formatC(x, format = "f", digits = dig, big.mark = " ")
}

fmt_pp <- function(x, dig = 1) {
  paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = dig), " pp")
}

fmt_pct <- function(x, dig = 1) {
  paste0(formatC(100 * x, format = "f", digits = dig), " %")
}
