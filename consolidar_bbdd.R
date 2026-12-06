# Carga de base de datos y filtros principales
# Código basado en la consolidación de la base de datos a RDS de 
# https://github.com/felipeobregon26/ene-ine-chile

library(data.table)

# Lista completa de bbdd
listado_ene <- list.files(
  path = as.character(file.path("csv")), 
  pattern = "\\.csv$", 
  full.names = TRUE
)

# Variables iniciales para análisis (agregar variables según interés) ---

var_iniciales <-c("idrph","ano_trimestre","mes_central", "fact_cal", "estrato", "id_directorio", "conglomerado", 
                  "region", "sexo", "edad", "ocup_form", "sector", "cae_especifico", "plataformas_digitales",
                  "nacionalidad", "b1", "cine11_2d", "r_p_rev4cl_caenes")

# Funcion de lectura

leer_ene <- function(ruta) {

  #  Detecta qué columnas de interés existen en este archivo
  cols_header <- names(fread(ruta, sep = ";", nrows = 0L, encoding = "UTF-8",
                              showProgress = FALSE))
  cols_leer <- intersect(var_iniciales, cols_header)
  cols_ausentes <- setdiff(var_iniciales, cols_header)

  # Lee solo las columnas necesarias y rellenar las ausentes
  dt <- fread(ruta, sep = ";", encoding = "UTF-8", 
              select = cols_leer, showProgress = FALSE)
  for (v in cols_ausentes) set(dt, j = v, value = NA_real_)
  
  setnames(dt, c("ano_trimestre", "mes_central"), c("ano", "mes"))
  dt
}

# Bucle de lectura en listado_ene trimestral

lista <- vector("list", length(listado_ene))

for (i in seq_along(listado_ene)) {
  lista[[i]] <- leer_ene(listado_ene[i])
  if (i %% 25 == 0 || i == length(listado_ene)) {
    cat(sprintf("  [%d/%d] %s\n", i, length(listado_ene), basename(listado_ene[i])))
  }
}

ene <- rbindlist(lista, fill = TRUE)

# Corregir tipo de valores
ene[, `:=`(
  ocup_form     = as.integer(ocup_form),
  sector        = as.integer(sector))
]

# Guarda dos archivos por territorio, cortando en 12-2019:
#   ene_historico_<sufijo>.csv  -> hasta 11-2019 (id_directorio)
#   ene_<sufijo>.csv            -> desde 12-2019 (conglomerado)
exportar_ene <- function(dt, sufijo, corte = 201912L, carpeta = "data") {
  # Crea la carpeta dentro del directorio de trabajo si no existe
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

  es_hist <- as.integer(dt$ano) * 100L + as.integer(dt$mes) < corte

  hist   <- dt[es_hist]
  actual <- dt[!es_hist]

  # Chequeo: ninguna fila debe quedar fuera (p. ej. por año/mes con NA)
  stopifnot(nrow(hist) + nrow(actual) == nrow(dt))

  fwrite(hist,   file.path(carpeta, paste0("ene_historico_", sufijo, ".csv")))
  fwrite(actual, file.path(carpeta, paste0("ene_", sufijo, ".csv")))
}

# Ejemplos de uso (descomentar en caso de agregar variables nuevas para cálculo de indicadores 
# en 'var_iniciales' y ejecutar una vez)

# País
# exportar_ene(ene, "nac")

# Región de Tarapacá
# exportar_ene(ene[region == 1], "tarapaca")