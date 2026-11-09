# Carga y consolidación de bases anuales (csv_anuales/ano-AAAA.csv)
#
# Genera, por territorio, dos archivos (igual que consolidar_bbdd.R):
#   ene_anual_historico_<sufijo>.csv -> años hasta 2019 (id_directorio)
#   ene_anual_<sufijo>.csv           -> desde 2020 (conglomerado)
# Son la base de fiabilidad_anual.R

library(data.table)

CARPETA_ANUAL <- "csv_anuales"
ANO_CORTE <- 2020L

listado_anual <- list.files(
  path = CARPETA_ANUAL,
  pattern = "^ano-\\d{4}\\.csv$",
  full.names = TRUE
)

# --- Variables iniciales para análisis 

var_iniciales_anual <- c(
  "ano_trimestre", "fact_anual", "estrato", "id_directorio", "conglomerado",
  "region", "sexo", "edad", "ocup_form", "sector", "cae_especifico", "b1",
  "nacionalidad", "cine11_1d", "cine11_2d", "ciso2", "r_p_rev4cl_caenes", "b14_rev4cl_caenes", "plataformas_digitales"
)

# --- Función de lectura ----------------------------------------------------

leer_ene_anual <- function(ruta) {

  # Detectar qué columnas de interés existen en este archivo
  cols_header <- names(fread(ruta, sep = ";", nrows = 0L, encoding = "UTF-8",
                             showProgress = FALSE))
  cols_leer <- intersect(var_iniciales_anual, cols_header)
  cols_ausentes <- setdiff(var_iniciales_anual, cols_header)

  # Leer solo las columnas necesarias y rellenar las ausentes
  dt <- fread(ruta, sep = ";", encoding = "UTF-8",
              select = cols_leer, showProgress = FALSE)
  for (v in cols_ausentes) set(dt, j = v, value = NA_real_)

  setnames(dt, "ano_trimestre", "ano")
  dt
}

# --- Loop de lectura --------------------------------------------------------

lista_anual <- vector("list", length(listado_anual))

for (j in seq_along(listado_anual)) {
  lista_anual[[j]] <- leer_ene_anual(listado_anual[j])
  cat(sprintf("  [%d/%d] %s\n", j, length(listado_anual), basename(listado_anual[j])))
}

ene_anual <- rbindlist(lista_anual, fill = TRUE)
rm(lista_anual)

# Corregir tipo de valores
ene_anual[, `:=`(
  ocup_form = as.integer(ocup_form),
  sector    = as.integer(sector)
)]

# --- Exportar ---------------------------------------------------------------

# Divide la tabla en histórico (< corte) y actual (>= corte) y guarda ambos
# CSV en `carpeta`, con el territorio indicado en `sufijo`
exportar_ene_anual <- function(dt, sufijo, corte = ANO_CORTE, carpeta = "data") {
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

  es_hist <- as.integer(dt$ano) < corte

  hist   <- dt[es_hist]
  actual <- dt[!es_hist]

  # Chequeo: ninguna fila debe quedar fuera (p. ej. por ano con NA)
  stopifnot(nrow(hist) + nrow(actual) == nrow(dt))

  fwrite(hist,   file.path(carpeta, paste0("ene_anual_historico_", sufijo, ".csv")))
  fwrite(actual, file.path(carpeta, paste0("ene_anual_", sufijo, ".csv")))
}

# País
exportar_ene_anual(ene_anual, "nac")

# Región de Tarapacá
exportar_ene_anual(ene_anual[region == 1], "tarapaca")
