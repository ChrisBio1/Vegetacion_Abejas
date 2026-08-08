# ==============================================================================
# 00_verificar.R
# Comprobación previa a la ejecución.
#
# Revisa paquetes, presencia de insumos, esquema de las tablas y sintaxis de
# los scripts. Ejecutar antes que 01_preparar_datos.R para identificar 
# requerimientos de instalación.
#
#   source("00_verificar.R")
# ==============================================================================

fallos <- character(0)
avisos <- character(0)

ok   <- function(txt) cat("  \u2713 ", txt, "\n", sep = "")
mal  <- function(txt) { cat("  \u2717 ", txt, "\n", sep = ""); fallos <<- c(fallos, txt) }
adv  <- function(txt) { cat("  !  ", txt, "\n", sep = ""); avisos <<- c(avisos, txt) }
titulo <- function(txt) cat("\n", txt, "\n", strrep("\u2500", nchar(txt)), "\n", sep = "")

# ------------------------------------------------------------------ 1. Versión

titulo("1. Versión de R")

if (getRversion() >= "4.1.0") {
  ok(paste("R", getRversion(), "admite la sintaxis \\(x) usada en el proyecto"))
} else {
  mal(paste("R", getRversion(), "es anterior a 4.1; la sintaxis \\(x) fallará"))
}

# ----------------------------------------------------------------- 2. Paquetes

titulo("2. Paquetes")

requeridos <- c("shiny", "bslib", "sf", "dplyr", "tidyr", "readxl", "tibble",
                "leaflet", "ggplot2", "plotly", "DT", "htmltools")
opcionales <- c("readr")

for (p in requeridos) {
  if (requireNamespace(p, quietly = TRUE)) {
    ok(paste0(p, " ", utils::packageVersion(p)))
  } else {
    mal(paste0("falta el paquete ", p))
  }
}

for (p in opcionales) {
  if (requireNamespace(p, quietly = TRUE)) {
    ok(paste0(p, " ", utils::packageVersion(p), " (opcional)"))
  } else {
    adv(paste0(p, " no está instalado; la descarga usará utils::write.csv"))
  }
}

if (requireNamespace("bslib", quietly = TRUE) &&
    utils::packageVersion("bslib") < "0.5.0") {
  mal("bslib debe ser 0.5.0 o posterior por page_sidebar y navset_card_underline")
}

if (requireNamespace("leaflet", quietly = TRUE) &&
    utils::packageVersion("leaflet") < "2.1.0") {
  adv("leaflet anterior a 2.1 puede no admitir preferCanvas en leafletOptions")
}

if (requireNamespace("ggplot2", quietly = TRUE)) {
  gv <- utils::packageVersion("ggplot2")
  if (gv >= "3.5.0") ok("ggplot2 usa el argumento transform en las escalas continuas")
  else ok("ggplot2 usa el argumento trans en las escalas continuas")
}

# ------------------------------------------------------------------ 3. Sintaxis

titulo("3. Sintaxis de los scripts")

for (f in c("R/paletas.R", "01_preparar_datos.R", "app.R")) {
  if (!file.exists(f)) {
    mal(paste("no se encuentra", f))
    next
  }
  res <- tryCatch({ parse(f, encoding = "UTF-8"); TRUE },
                  error = function(e) conditionMessage(e))
  if (isTRUE(res)) ok(paste(f, "analiza sin errores"))
  else mal(paste0(f, ": ", res))
}

if (!file.exists("www/estilo.css")) {
  mal("no se encuentra www/estilo.css")
} else {
  ok("www/estilo.css presente")
}

# ------------------------------------------------------------------- 4. Insumos

titulo("4. Insumos en datos_crudos/")

esperados <- c("malla_hex_10km.gpkg", "obs_sum.xlsx",
               "bau_2020_hadgem2_e5.xlsx", "bau_2050_hadgem2_e5.xlsx")

presentes <- vapply(esperados,
                    \(f) file.exists(file.path("datos_crudos", f)),
                    logical(1))

for (i in seq_along(esperados)) {
  if (presentes[i]) {
    tam <- file.size(file.path("datos_crudos", esperados[i])) / 1024^2
    ok(sprintf("%s (%.1f MB)", esperados[i], tam))
  } else {
    mal(paste("falta", esperados[i], "en datos_crudos/"))
  }
}

# -------------------------------------------------------------- 5. Esquema

if (all(presentes) && requireNamespace("readxl", quietly = TRUE) &&
    requireNamespace("sf", quietly = TRUE)) {

  titulo("5. Esquema de las tablas")

  revisar_xlsx <- function(archivo, columnas) {
    ruta <- file.path("datos_crudos", archivo)
    hojas <- readxl::excel_sheets(ruta)
    faltan_hojas <- setdiff(c("datos", "catalogo_variable", "metadatos"), hojas)
    if (length(faltan_hojas))
      mal(paste0(archivo, ": faltan las hojas ", paste(faltan_hojas, collapse = ", ")))

    d <- readxl::read_excel(ruta, sheet = "datos", n_max = 5)
    faltan_col <- setdiff(columnas, names(d))
    if (length(faltan_col))
      mal(paste0(archivo, ": faltan las columnas ", paste(faltan_col, collapse = ", ")))
    else
      ok(paste0(archivo, ": hojas y columnas correctas"))
  }

  revisar_xlsx("obs_sum.xlsx", c("id_hex", "obs_sum"))
  revisar_xlsx("bau_2020_hadgem2_e5.xlsx", c("id_hex", "valor"))
  revisar_xlsx("bau_2050_hadgem2_e5.xlsx", c("id_hex", "valor"))

  capas <- sf::st_layers("datos_crudos/malla_hex_10km.gpkg")$name
  if (!"hex_10km" %in% capas)
    mal(paste0("el geopackage no contiene la capa hex_10km; capas: ",
               paste(capas, collapse = ", ")))
  else {
    m <- sf::st_read("datos_crudos/malla_hex_10km.gpkg", layer = "hex_10km",
                     query = "SELECT * FROM hex_10km LIMIT 5", quiet = TRUE)
    faltan_col <- setdiff(c("hex_id", "tipo", "zona", "estado"), names(m))
    if (length(faltan_col))
      mal(paste0("hex_10km: faltan las columnas ", paste(faltan_col, collapse = ", ")))
    else
      ok("hex_10km: columnas correctas")
  }

  # ------------------------------------------------------ 6. Cobertura del cruce

  titulo("6. Cobertura del cruce")

  ids_malla <- sf::st_read("datos_crudos/malla_hex_10km.gpkg", layer = "hex_10km",
                           query = "SELECT hex_id FROM hex_10km WHERE tipo = 'Continental'",
                           quiet = TRUE)$hex_id
  ids_20 <- readxl::read_excel("datos_crudos/bau_2020_hadgem2_e5.xlsx", sheet = "datos")$id_hex
  ids_50 <- readxl::read_excel("datos_crudos/bau_2050_hadgem2_e5.xlsx", sheet = "datos")$id_hex
  ids_ob <- readxl::read_excel("datos_crudos/obs_sum.xlsx", sheet = "datos")$id_hex

  universo <- Reduce(intersect, list(ids_malla, ids_20, ids_50, ids_ob))

  cat(sprintf("  malla continental : %s\n", format(length(ids_malla), big.mark = " ")))
  cat(sprintf("  cobertura 2020    : %s\n", format(length(ids_20), big.mark = " ")))
  cat(sprintf("  cobertura 2050    : %s\n", format(length(ids_50), big.mark = " ")))
  cat(sprintf("  observaciones     : %s\n", format(length(ids_ob), big.mark = " ")))
  cat(sprintf("  universo del cruce: %s\n", format(length(universo), big.mark = " ")))

  if (length(universo) < 20000)
    adv("el universo del cruce es menor de lo esperado; revisa que los archivos correspondan a la misma malla")
  else
    ok("el universo del cruce tiene el tamaño esperado")

  huerfanos <- length(setdiff(union(ids_20, ids_50), ids_malla))
  if (huerfanos > 0)
    adv(sprintf("%d identificadores de cobertura no existen en la malla continental y quedarán fuera",
                huerfanos))
}

# ---------------------------------------------------------------- 7. Resultado

titulo("Resultado")

if (length(fallos) == 0) {
  cat("  Sin fallos.",
      if (length(avisos)) sprintf(" %d aviso(s) sin consecuencias graves.", length(avisos)) else "",
      "\n  Puedes ejecutar 01_preparar_datos.R\n", sep = "")
} else {
  cat("  ", length(fallos), " fallo(s) que impiden continuar:\n", sep = "")
  for (f in fallos) cat("    - ", f, "\n", sep = "")
}

invisible(list(fallos = fallos, avisos = avisos))
