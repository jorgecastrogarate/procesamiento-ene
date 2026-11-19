library(readr)
library(dplyr)
library(stringr)
library(jsonlite)

dir.create("data/json", showWarnings = FALSE, recursive = TRUE)

# --- Diccionarios fijos ---------------------------------------------------------
sexo_etq       <- c("1" = "Hombres", "2" = "Mujeres")
territorio_etq <- c(tarapaca = "Tarapacá", nacional = "Nacional")
flag_etq       <- c(a = "Poco fiable", b = "No fiable")

# --- Orden de presentación de las categorías -----------------------------------
# Las glosas ya vienen en el csv (columna `categoria`, generadas en
# fiabilidad_anual.R), por lo que no se necesita diccionario. Esta lista solo
# define el orden en que se muestran, por variable. Lo que no figure aquí
# (p. ej. una variable nueva) va al final, en orden alfabético; ciuo_1d no se
# lista porque sus glosas parten con el número del grupo.
orden_categorias <- list(
  cat_ocupacional = c("Empleador/a", "Trabajador/a por cuenta propia",
                      "Contratista dependiente", "Asalariado/a del sector privado",
                      "Asalariado/a del sector público", "Otras categorías"),
  act_economica   = c("Minería", "Industria manufacturera", "Construcción", "Comercio",
                      "Transporte y almacenamiento", "Hotelería y servicios de comida",
                      "Administración pública", "Enseñanza", "Salud y asistencia social",
                      "Otros sectores"),
  nivel_educativo = c("Educación básica o menos", "Educación media H-C",
                      "Educación media T-P", "Educación superior de ciclo corto (TNS)",
                      "Educación superior profesional y posgrado", "Sin clasificación")
)

# --- Lectura de ambos archivos ---------------------------------------------------
archivos <- c("data/ene_anual_tarapaca_fiabilidad.csv",   # ajustar nombres
              "data/ene_anual_nac_fiabilidad.csv")

d <- read_csv(
  archivos,
  col_types = cols(
    .default = col_guess(),
    ano = col_integer(), sexo = col_character(), flag = col_character(),
    indicador = col_character(), desagregacion = col_character(),
    territorio = col_character(), variable_categoria = col_character(),
    categoria = col_character()      # en el csv es la GLOSA de la categoría
  )
) |>
  rename(grupo_nombre = categoria, variable = variable_categoria) |>
  mutate(grupo_nombre = na_if(grupo_nombre, ""), variable = na_if(variable, ""))

# --- Controles previos ------------------------------------------------------------
flags_raros <- setdiff(na.omit(unique(d$flag)), names(flag_etq))
if (length(flags_raros)) stop("Flags sin etiqueta: ", paste(flags_raros, collapse = ", "))

# --- Transformación ----------------------------------------------------------------
d <- d |>
  mutate(
    flag = na_if(flag, ""),
    categoria = case_when(
      desagregacion == "total" ~ "Total",
      desagregacion == "sexo"  ~ unname(sexo_etq[sexo]),
      TRUE                     ~ NA_character_            # agrega aquí otras desagregaciones
    ),
    territorio_nombre = coalesce(unname(territorio_etq[territorio]), str_to_title(territorio)),
    # tipo de indicador: con categoría = distribución (proporciones que suman 1) o,
    # si el id termina en "_total", totales por categoría (personas)
    tipo = case_when(
      is.na(grupo_nombre)         ~ "serie",
      endsWith(indicador, "_total") ~ "total_cat",
      TRUE                        ~ "distribucion"
    )
  )

if (anyNA(d$categoria)) {
  stop("Desagregaciones sin categoría: ",
       paste(unique(d$desagregacion[is.na(d$categoria)]), collapse = ", "))
}

# Orden de las categorías dentro de cada variable (NA en indicadores tipo "serie")
d <- d |>
  group_by(variable) |>
  mutate(orden = if (is.na(first(variable))) {
    NA_integer_
  } else {
    previo  <- orden_categorias[[first(variable)]]
    niveles <- c(previo, sort(setdiff(unique(grupo_nombre), previo)))
    match(grupo_nombre, niveles)
  }) |>
  ungroup()

repetidos <- d |> count(indicador, territorio, desagregacion, categoria, grupo_nombre, ano) |> filter(n > 1)
if (nrow(repetidos)) stop("Hay ", nrow(repetidos), " combinaciones repetidas; revisa los CSV.")

# Las proporciones de una distribución deben sumar 1 por (indicador, territorio,
# desagregación, categoría, año); si no, el apilado al 100% sale distorsionado.
sumas <- d |>
  filter(tipo == "distribucion") |>
  group_by(indicador, territorio, desagregacion, categoria, ano) |>
  summarise(suma = sum(estimacion, na.rm = TRUE), .groups = "drop") |>
  filter(abs(suma - 1) > 0.001)
if (nrow(sumas)) {
  warning(nrow(sumas), " grupos no suman 1 (±0.001); primeros casos:\n",
          paste(capture.output(print(head(sumas, 10))), collapse = "\n"))
}

# Se omiten las series sin ninguna estimación
sin_dato <- d |>
  group_by(indicador, territorio) |>
  filter(all(is.na(estimacion))) |>
  distinct(indicador, territorio)
if (nrow(sin_dato)) {
  message("Series sin estimaciones, se omiten: ",
          paste(sin_dato$indicador, sin_dato$territorio, sep = "/", collapse = ", "))
}

d <- anti_join(d, sin_dato, by = c("indicador", "territorio"))

# --- JSON de datos (formato largo) --------------------------------------------------
salida <- d |>
  transmute(
    indicador, tipo, variable,
    ano,
    desagregacion, categoria,
    grupo = grupo_nombre, grupo_nombre, orden,    # null en indicadores tipo "serie"
    territorio, territorio_nombre,
    estimacion = if_else(tipo == "distribucion" | startsWith(indicador, "t_"),
                         round(estimacion, 4),    # proporciones y tasas: 0-1
                         round(estimacion, 0)),   # conteos y totales: personas
    flag = unname(flag_etq[flag])                 # "Poco fiable", "No fiable" o null
  ) |>
  arrange(indicador, territorio, desagregacion, categoria, ano, orden)

write_json(salida, "data/json/ene_indicadores_anuales.json",
           dataframe = "rows", na = "null", auto_unbox = TRUE,
           digits = NA, pretty = TRUE)

# --- JSON de catálogo (metadatos) ----------------------------------------------------
# Un registro por indicador: sirve para armar selectores y elegir el tipo de gráfico
# sin recorrer todas las filas.
cat_base <- d |>
  group_by(indicador, tipo) |>
  summarise(
    variable        = first(na.omit(variable)),
    anos            = list(sort(unique(ano))),
    territorios     = list(sort(unique(territorio))),
    desagregaciones = list(sort(unique(desagregacion))),
    .groups = "drop"
  )

cat_categorias <- d |>
  filter(tipo != "serie") |>
  distinct(indicador, grupo = grupo_nombre, grupo_nombre, orden) |>
  arrange(indicador, orden) |>
  group_by(indicador) |>
  summarise(categorias = list(tibble(grupo, grupo_nombre, orden)), .groups = "drop")

catalogo <- left_join(cat_base, cat_categorias, by = "indicador")

write_json(catalogo, "data/json/ene_indicadores_anuales_catalogo.json",
           dataframe = "rows", na = "null", auto_unbox = TRUE, pretty = TRUE)
