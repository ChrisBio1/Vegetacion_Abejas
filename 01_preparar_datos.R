# ==============================================================================
# 01_preparar_datos.R
# Preparación del insumo espacial para el tablero de ocupación de abejas
# frente al cambio de vegetación y uso de suelo (2020 -> 2050 tendencial)
#
# Ejecutar una sola vez. Genera datos/app_data.rds
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readxl)
  library(tibble)
})

RUTA_CRUDOS <- "datos_crudos"
RUTA_SALIDA <- "datos"
dir.create(RUTA_SALIDA, showWarnings = FALSE)

f_malla <- file.path(RUTA_CRUDOS, "malla_hex_10km.gpkg")
f_obs   <- file.path(RUTA_CRUDOS, "obs_sum.xlsx")
f_2020  <- file.path(RUTA_CRUDOS, "bau_2020_hadgem2_e5.xlsx")
f_2050  <- file.path(RUTA_CRUDOS, "bau_2050_hadgem2_e5.xlsx")

message("1/6  Leyendo la malla hexagonal ...")

malla <- st_read(f_malla, layer = "hex_10km", quiet = TRUE) |>
  filter(tipo == "Continental") |>
  select(hex_id, estado, zona) |>
  st_transform(4326)

message("     hexágonos continentales: ", nrow(malla))

message("2/6  Leyendo tablas de atributos ...")

obs <- read_excel(f_obs, sheet = "datos")
l20 <- read_excel(f_2020, sheet = "datos") |> rename(lulc_2020 = valor)
l50 <- read_excel(f_2050, sheet = "datos") |> rename(lulc_2050 = valor)

cat_obs <- read_excel(f_obs,  sheet = "catalogo_variable")
cat_20  <- read_excel(f_2020, sheet = "catalogo_variable")
cat_50  <- read_excel(f_2050, sheet = "catalogo_variable")
met_obs <- read_excel(f_obs,  sheet = "metadatos")
met_20  <- read_excel(f_2020, sheet = "metadatos")

# ------------------------------------------------------------------------------
# Universo de análisis: intersección de las tres fuentes.
# Las capas de vegetación traen 261 identificadores que no existen en la malla
# continental y la malla tiene 323 hexágonos sin clasificación de cobertura.
# El análisis se restringe a los hexágonos con información completa.
# ------------------------------------------------------------------------------

message("3/6  Uniendo fuentes ...")

hex <- malla |>
  inner_join(l20, by = c("hex_id" = "id_hex")) |>
  inner_join(l50, by = c("hex_id" = "id_hex")) |>
  left_join(obs,  by = c("hex_id" = "id_hex")) |>
  filter(!is.na(lulc_2020), !is.na(lulc_2050)) |>
  mutate(
    registro = !is.na(obs_sum),          # el hexágono tiene al menos un registro
    obs      = dplyr::coalesce(obs_sum, 0)
  )

message("     universo de análisis: ", nrow(hex), " hexágonos")

# ------------------------------------------------------------------------------
# Grupos funcionales de cobertura.
# Las 14 clases originales se agrupan en 8 categorías para poder usar una
# paleta cualitativa segura para daltonismo (Okabe-Ito). El detalle de 14
# clases se conserva íntegro en las tablas, los popups y las gráficas.
# ------------------------------------------------------------------------------

grupos <- tribble(
  ~clase,                            ~grupo,                        ~orden_grupo,
  "Bosque templado",                 "Bosques templados",           1,
  "Bosque mesófilo",                 "Bosques templados",           1,
  "Selvas caducifolias",             "Selvas",                      2,
  "Selvas perennifolias",            "Selvas",                      2,
  "Matorral",                        "Matorrales y otra natural",   3,
  "Otro tipo de vegetación natural", "Matorrales y otra natural",   3,
  "Pastizales naturales",            "Pastizales naturales",        4,
  "Vegetación hidrófila",            "Agua y vegetación hidrófila", 5,
  "Cuerpos de agua",                 "Agua y vegetación hidrófila", 5,
  "Agricultura de temporal",         "Agricultura",                 6,
  "Agricultura de riego",            "Agricultura",                 6,
  "Pastizales para ganadería",       "Ganadería",                   7,
  "Zona urbana",                     "Urbano y sin vegetación",     8,
  "Sin vegetación",                  "Urbano y sin vegetación",     8
)

niveles_grupo <- grupos |>
  distinct(grupo, orden_grupo) |>
  arrange(orden_grupo) |>
  pull(grupo)

naturalidad <- tibble(
  grupo = niveles_grupo,
  natural = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
)

hex <- hex |>
  left_join(grupos |> select(clase, grupo_2020 = grupo), by = c("lulc_2020" = "clase")) |>
  left_join(grupos |> select(clase, grupo_2050 = grupo), by = c("lulc_2050" = "clase")) |>
  mutate(
    grupo_2020 = factor(grupo_2020, levels = niveles_grupo),
    grupo_2050 = factor(grupo_2050, levels = niveles_grupo)
  )

# ------------------------------------------------------------------------------
# Perfil de ocupación por clase de cobertura (línea base 2020)
#
# Supuesto de sustitución espacio-por-tiempo: la señal de abejas asociada hoy a
# una clase de cobertura se usa como valor esperado para los hexágonos que
# adquieran esa clase en 2050. No es una proyección poblacional.
# ------------------------------------------------------------------------------

message("4/6  Calculando el perfil de ocupación por clase ...")

perfil <- hex |>
  st_drop_geometry() |>
  group_by(clase = lulc_2020) |>
  summarise(
    n_hex      = dplyr::n(),
    n_registro = sum(registro),
    prevalencia = n_registro / n_hex,                 # proporción de hexágonos con registro
    media_obs   = mean(obs),                          # observaciones esperadas por hexágono
    mediana_ocupados = if (any(registro)) stats::median(obs[registro]) else NA_real_,
    intensidad_geom  = if (any(registro)) expm1(mean(log1p(obs[registro]))) else NA_real_,
    total_obs   = sum(obs),
    .groups = "drop"
  ) |>
  left_join(grupos |> select(clase, grupo, orden_grupo), by = "clase") |>
  arrange(desc(media_obs))

# Saldo de superficie por clase
saldo <- full_join(
  hex |> st_drop_geometry() |> count(clase = lulc_2020, name = "n_2020"),
  hex |> st_drop_geometry() |> count(clase = lulc_2050, name = "n_2050"),
  by = "clase"
) |>
  mutate(
    across(c(n_2020, n_2050), \(x) dplyr::coalesce(x, 0L)),
    saldo_hex = n_2050 - n_2020,
    saldo_pct = ifelse(n_2020 > 0, 100 * saldo_hex / n_2020, NA_real_),
    saldo_km2 = saldo_hex * 86.6   # área nominal de un hexágono de 10 km entre lados opuestos
  )

perfil <- perfil |> left_join(saldo, by = "clase")

# ------------------------------------------------------------------------------
# Indicadores por hexágono
# ------------------------------------------------------------------------------

message("5/6  Derivando indicadores por hexágono ...")

p_min <- perfil |> select(clase, prevalencia, media_obs)

hex <- hex |>
  left_join(p_min |> rename(prev_2020 = prevalencia, esp_2020 = media_obs),
            by = c("lulc_2020" = "clase")) |>
  left_join(p_min |> rename(prev_2050 = prevalencia, esp_2050 = media_obs),
            by = c("lulc_2050" = "clase")) |>
  mutate(
    cambio     = lulc_2020 != lulc_2050,
    transicion = ifelse(cambio, paste(lulc_2020, "\u2192", lulc_2050), "Sin cambio"),

    # Delta de prevalencia esperada, en puntos porcentuales
    d_prev = (prev_2050 - prev_2020) * 100,

    # Delta de observaciones esperadas por hexágono
    d_esp  = esp_2050 - esp_2020,

    # Clasificación de afectación
    afectacion = cut(
      d_prev,
      breaks = c(-Inf, -10, -2, 2, 10, Inf),
      labels = c("Pérdida marcada", "Pérdida moderada", "Sin cambio relevante",
                 "Ganancia moderada", "Ganancia marcada"),
      right = FALSE
    ),

    # Pérdida de cobertura natural
    perdida_natural = grupo_2020 %in% niveles_grupo[1:5] &
                      grupo_2050 %in% niveles_grupo[6:8]
  ) |>
  mutate(
    afectacion = factor(afectacion, levels = c(
      "Pérdida marcada", "Pérdida moderada", "Sin cambio relevante",
      "Ganancia moderada", "Ganancia marcada"))
  )

# Orden de columnas (sf conserva la columna de geometría automáticamente)
hex <- hex |>
  select(hex_id, estado, lulc_2020, lulc_2050, grupo_2020, grupo_2050,
         cambio, transicion, perdida_natural,
         obs_sum, obs, registro,
         prev_2020, prev_2050, d_prev,
         esp_2020, esp_2050, d_esp,
         afectacion)

# ------------------------------------------------------------------------------
# Metadatos para el panel de la aplicación
# ------------------------------------------------------------------------------

meta <- list(
  variables = bind_rows(cat_obs, cat_20, cat_50),
  proceso   = list(
    malla_original   = 60054L,
    malla_continental = nrow(malla),
    universo         = nrow(hex),
    fecha_preparacion = as.character(Sys.time()),
    resolucion       = "Hexágonos regulares de 10 km entre lados opuestos (~86.6 km²)",
    crs              = "EPSG:4326 (WGS 84)",
    extraccion_obs   = met_obs$valor[met_obs$clave == "metodo_extraccion"],
    extraccion_lulc  = met_20$valor[met_20$clave == "metodo_extraccion"]
  ),
  niveles_grupo = niveles_grupo,
  naturalidad   = naturalidad
)

message("6/6  Guardando datos/app_data.rds ...")

saveRDS(
  list(hex = hex, perfil = perfil, meta = meta),
  file.path(RUTA_SALIDA, "app_data.rds"),
  compress = "xz"
)

message("Listo. Universo final: ", nrow(hex), " hexágonos, ",
        sum(hex$cambio), " con cambio de clase (",
        round(100 * mean(hex$cambio), 1), " %).")
