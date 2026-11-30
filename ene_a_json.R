library(readr)
library(dplyr)
library(stringr)
library(jsonlite)

dir.create("data/json", showWarnings = FALSE, recursive = TRUE)

# Diccionario de etiquetas
sexo_etq       <- c("1" = "Hombres", "2" = "Mujeres")       
territorio_etq <- c(tarapaca = "Tarapacá", nacional = "Nacional")
flag_etq       <- c(a = "Poco fiable", b = "No fiable")

# Etiqueta para trimestre móvil desde el mes central formato 'mm[1]-mm[3]-YYYY'
meses <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
etiqueta_trimestre <- function(f) {
  m <- as.integer(format(f, "%m"))
  y <- as.integer(format(f, "%Y")) + (m == 12)
  paste0(meses[(m - 2) %% 12 + 1], "-", meses[m %% 12 + 1], " ", y)
}

# Lectura de archivos nacional y regional
archivos <- c("data/ene_tarapaca_fiabilidad.csv", "data/ene_nac_fiabilidad.csv")

# Define tipos de variables para mejor transformación
d <- read_csv(
  archivos,
  col_types = cols(
    .default = col_guess(),
    fecha = col_date(), sexo = col_character(), flag = col_character(),
    indicador = col_character(), desagregacion = col_character(),
    territorio = col_character()
  )
)

# Control de flags
flags_raros <- setdiff(na.omit(unique(d$flag)), names(flag_etq))
if (length(flags_raros)) stop("Flags sin etiqueta: ", paste(flags_raros, collapse = ", "))

# Etiqueta de desagregaciones
d <- d |>
  mutate(
    categoria = case_when(
      desagregacion == "total" ~ "Total",
      desagregacion == "sexo"  ~ unname(sexo_etq[sexo]),
      TRUE                     ~ NA_character_            # agrega aquí otras desagregaciones
    ),
    territorio_nombre = coalesce(unname(territorio_etq[territorio]), str_to_title(territorio))
  )

# Controla que no existan otras desagregaciones no especificadas en mutate
if (anyNA(d$categoria)) {
  stop("Desagregaciones sin categoría: ",
       paste(unique(d$desagregacion[is.na(d$categoria)]), collapse = ", "))
}

# Controla valores únicos para cada estimación 
repetidos <- d |> count(indicador, territorio, desagregacion, categoria, fecha) |> filter(n > 1)
if (nrow(repetidos)) stop("Hay ", nrow(repetidos), " combinaciones repetidas; revisa los CSV.")

# Se omiten las series sin ninguna estimación
sin_dato <- d |>
  group_by(indicador, territorio) |>
  filter(all(is.na(estimacion))) |>
  distinct(indicador, territorio)
if (nrow(sin_dato)) {
  message("Series sin estimaciones, se omiten: ",
          paste(sin_dato$indicador, sin_dato$territorio, sep = "/", collapse = ", "))
}

# Salida a JSON, omite indicadores sin datos, crea etiquetas trimestrales, flags, 
# formatea fecha, decimales y totales. Crea archivo 'ene_indicadores.json'
salida <- d |>
  anti_join(sin_dato, by = c("indicador", "territorio")) |>
  transmute(
    indicador,
    periodo = etiqueta_trimestre(fecha),          # antes de redefinir fecha
    fecha   = format(fecha, "%Y-%m-%d"),
    desagregacion, categoria,
    territorio, territorio_nombre,
    estimacion = if_else(startsWith(indicador, "t_"),
                         round(estimacion, 4),    # tasas: proporción 0-1
                         round(estimacion, 0)),   # conteos: personas
    flag = unname(flag_etq[flag])                 # "Poco fiable", "No fiable" o null
  ) |>
  arrange(indicador, territorio, desagregacion, categoria, fecha)

write_json(salida, "data/json/ene_indicadores.json",
           dataframe = "rows", na = "null", auto_unbox = TRUE,
           digits = NA, pretty = FALSE)