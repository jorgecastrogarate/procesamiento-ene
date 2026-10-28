# datos_a_json.R
# Exporta los datos de ocupaciones a JSON en data/json/:
#   1) cada hoja de data/CIUO08.xlsx -> un archivo por hoja
#      (primario.json, gran_grupo.json, ...).
#   2) CompetenciasLaborales20261021.xls -> chilevalora.json, un objeto por perfil.

library(readxl)
library(jsonlite)
library(data.table)
library(tidyr)
library(stringr)
library(janitor)

CARPETA_JSON <- "data/json"
dir.create(CARPETA_JSON, showWarnings = FALSE, recursive = TRUE)

# --- 1) CIUO08.xlsx: una hoja = un JSON -------------------------------------
RUTA_EXCEL <- "data/CIUO08.xlsx"

for (hoja in excel_sheets(RUTA_EXCEL)) {
  datos <- read_excel(RUTA_EXCEL, sheet = hoja)

  write_json(
    datos,
    path = file.path(CARPETA_JSON, paste0(hoja, ".json")),
    pretty = FALSE,
    auto_unbox = TRUE,
    na = "null",
    digits = NA
  )
}


# --- 2) Competencias laborales (xls): JSON anidado por perfil ---------------
# Busca el .xls en data/ (ignora .xlsx y archivos temporales ~$)
CARPETA_DATA <- "data"

archivos_xls <- list.files(
  path        = CARPETA_DATA,
  pattern     = "\\.xls$",
  ignore.case = TRUE,
  full.names  = TRUE
)
archivos_xls <- archivos_xls[!grepl("^~\\$", basename(archivos_xls))]

if (length(archivos_xls) == 0) {
  stop("No se encontró ningún archivo .xls en: ", normalizePath(CARPETA_DATA, mustWork = FALSE))
}

# Si hay más de uno, usa el modificado más recientemente
RUTA_XLS <- archivos_xls[which.max(file.mtime(archivos_xls))]
if (length(archivos_xls) > 1) {
  message("Se encontraron ", length(archivos_xls), " archivos .xls. Se usará: ", basename(RUTA_XLS))
}

# Lectura: todo como texto para no perder ceros
df <- read_excel(RUTA_XLS, sheet = 1, col_types = "text") |>
  # "Código Perfil" -> codigo_perfil, "Área productiva" -> area_productiva, etc.
  clean_names()

# Separar el código del perfil (sin as.integer)
df <- df |>
  separate_wider_delim(
    cols        = codigo_perfil,
    delim       = "-",
    names       = c(NA, "ciiu", "ciuo", "n_perfil", "version_perfil"),
    cols_remove = FALSE
  )

# Revisión rápida: largo de los códigos y valores faltantes
table(nchar(df$ciuo), useNA = "ifany")
table(nchar(df$ciiu), useNA = "ifany")

# Formato oración en columnas de texto (excluyendo códigos)
setDT(df)

excluir <- c("codigo_perfil", "codigo_ucl", "ciiu", "ciuo",
             "n_perfil", "version_perfil", "vigencia")
cols <- setdiff(names(df)[sapply(df, is.character)], excluir)

df[, (cols) := lapply(.SD, str_to_sentence), .SDcols = cols]

# Validar que los campos del perfil no varían dentro de un perfil
campos_perfil <- c("ciiu", "ciuo", "n_perfil", "version_perfil",
                   "nombre_perfil", "vigencia", "modalidad", "nivel_cualificacion")
stopifnot(all(campos_perfil %in% names(df)))

variacion <- df[, lapply(.SD, uniqueN), by = codigo_perfil, .SDcols = campos_perfil]
# Todo en 0 = campos constantes por perfil
print(colSums(variacion[, -1] > 1))

# JSON anidado por perfil
perfiles <- lapply(split(df, df[["codigo_perfil"]], drop = TRUE), function(p) {
  c(
    list(codigo_perfil = p[["codigo_perfil"]][1]),
    as.list(p[1, ..campos_perfil]),
    list(
      clasificaciones = unique(p[, .(sector, subsector, area_productiva)]),
      competencias    = unique(p[!is.na(codigo_ucl), .(codigo_ucl, nombre_ucl)])
    )
  )
})

write_json(
  unname(perfiles),
  path = file.path(CARPETA_JSON, "chilevalora.json"),
  pretty = FALSE,
  auto_unbox = TRUE,
  na = "null",
  digits = NA,
  dataframe = "rows"
)

# --- 3) datos_competencias: una hoja = un JSON -------------------------------------
RUTA_EXCEL <- "data/datos_competencias.xlsx"

for (hoja in excel_sheets(RUTA_EXCEL)) {
  datos <- read_excel(RUTA_EXCEL, sheet = hoja)

  write_json(
    datos,
    path = file.path(CARPETA_JSON, paste0(hoja, ".json")),
    pretty = FALSE,
    auto_unbox = TRUE,
    na = "null",
    digits = NA
  )
}
