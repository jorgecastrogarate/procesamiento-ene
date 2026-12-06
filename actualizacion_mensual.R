# Script de orquestación para actualización mensual de datos crudos a formato JSON para
# uso en página web

# Comprueba directorio de trabajo correcto antes de empezar
if (!file.exists("descarga_ene.R")) {
  stop("Directorio de trabajo incorrecto: no se encuentra descarga_ene.R en ", getwd())
}

# Descarga nuevo trimestre publicado por el INE
source("descarga_ene.R")

# Consolidación y exportación de csv's con el nuevo trimestre.
source("consolidar_bbdd.R")

# Actualiza csv's con nuevo trimestre descargado

exportar_ene(ene, "nac")
exportar_ene(ene[region == 1], "tarapaca")

# Funciones para cálculo de indicadores del nuevo trimestre
source("fiabilidad_normal.R")

# Genera indicadores nuevo trimestre
calcular_fiabilidad_normal(
  "ene_tarapaca.csv",
  territorio = "tarapaca",
  desde      = ultimo_mes, # objeto creado en "descarga_ene.R"
  actualizar = TRUE
)

calcular_fiabilidad_normal(
  "ene_nac.csv",
  territorio = "nacional",
  desde      = ultimo_mes,
  actualizar = TRUE
)

# 5. Exporta indicadores a JSON
source("ene_a_json.R")
