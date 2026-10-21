# Fiabilidad ENE — estimación por tipo de indicador
#
# Script INDEPENDIENTE: no depende de fiabilidad_historica.R ni de
# fiabilidad_normal.R. Se ejecuta una vez por tipo de indicador. Se elige:
#   - territorio : "tarapaca" o "nacional"; define el csv de lectura según la
#                  tabla CSV_TERRITORIOS (o se reemplaza con `ruta_csv`)
#   - tipo       : "total", "ratio" o "prop" (proporciones por categoría)
#   - id_var     : "id_directorio" o "conglomerado" (PSU del diseño muestral)
#   - desde / hasta : rango de fechas (opcional; incluye ambos extremos)
#   - indicadores / dummies : opcionales. Qué indicadores de INDICADORES
#                  estimar y qué dummies de DUMMIES generar. Por defecto: todos
#                  los indicadores del tipo y las dummies que ellos necesitan.
#
# Solo se leen del csv las columnas que se necesitan (ver columnas_requeridas()).

library(data.table)
library(dplyr)
library(srvyr)
library(survey)

# csv de lectura según el territorio. Edita las rutas si tus archivos se
# llaman distinto.
CSV_TERRITORIOS <- c(
  tarapaca = "ene_tarapaca.csv",
  nacional = "ene_nac.csv"
)

# ---------------------------------------------------------------------------
# Flags de fiabilidad (libro de códigos)
# ---------------------------------------------------------------------------

flag_total <- function(cv, n, gl) {
  dplyr::case_when(
    n < 60 | gl < 9 | cv > 30 ~ "b",
    n >= 60 & gl >= 9 & cv > 15 & cv <= 30 ~ "a",
    TRUE ~ ""
  )
}

flag_ratio <- function(estimacion, se, n, gl) {
  limite <- ifelse(
    estimacion < 0.5,
    estimacion^(2 / 3) / 9,
    (1 - estimacion)^(2 / 3) / 9
  )
  dplyr::case_when(
    n < 60 | gl < 9 ~ "b",
    n >= 60 & gl >= 9 & limite < se ~ "a",
    TRUE ~ ""
  )
}

# ---------------------------------------------------------------------------
# Catálogo de dummies: cada una declara qué columnas del csv necesita
# ---------------------------------------------------------------------------

DUMMIES <- list(
  pet = list(cols = "edad",           expr = quote(as.integer(edad >= 15))),
  fdt = list(cols = "cae_especifico", expr = quote(as.integer(cae_especifico %in% 1:9))),
  oc  = list(cols = "cae_especifico", expr = quote(as.integer(cae_especifico %in% 1:7))),
  des = list(cols = "cae_especifico", expr = quote(as.integer(cae_especifico %in% 8:9))),
  fft = list(cols = "cae_especifico", expr = quote(as.integer(cae_especifico %in% 10:28))),
  oi  = list(cols = "ocup_form",      expr = quote(as.integer(ocup_form == 2))),
  osi = list(cols = "sector",         expr = quote(as.integer(sector == 2))),
  dig = list(cols = "plataformas_digitales", expr = quote(as.integer(plataformas_digitales == 1))),
  extr= list(cols = "nacionalidad",   expr = quote(as.integer(nacionalidad != 152)))
)

# ---------------------------------------------------------------------------
# Especificación de indicadores
# ---------------------------------------------------------------------------
# Tipos (campo `tipo`):
#   "total": var, filtro                 -> total ponderado de `var` en el universo `filtro`
#   "ratio": num, den, filtro            -> razón num/den en el universo `filtro`
#   "prop" : var_categoria, filtro       -> distribución porcentual de la variable
#                                           categórica `var_categoria` en el universo `filtro`
#
# Para agregar una variable categórica nueva: añadir una línea de tipo "prop"
# (la columna `var_categoria` debe existir en el csv de ese tipo).

INDICADORES <- list(
  list(id = "ft",    tipo = "total", var = "fdt",              filtro = "fdt", etiqueta = "Fuerza de trabajo"),
  list(id = "oc",    tipo = "total", var = "oc",               filtro = "oc",  etiqueta = "Ocupados"),
  list(id = "des",   tipo = "total", var = "des",              filtro = "des",  etiqueta = "Desocupados"),
  list(id = "t_par", tipo = "ratio", num = "fdt", den = "pet", filtro = "pet", etiqueta = "Tasa de participación"),
  list(id = "t_oc",  tipo = "ratio", num = "oc",  den = "pet", filtro = "pet", etiqueta = "Tasa de ocupación"),
  list(id = "t_des", tipo = "ratio", num = "des", den = "fdt", filtro = "fdt", etiqueta = "Tasa de desocupación"),
  list(id = "t_oi",  tipo = "ratio", num = "oi",  den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación informal"),
  list(id = "t_osi", tipo = "ratio", num = "osi", den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación sector informal"),
  list(id = "t_dig", tipo = "ratio", num = "dig", den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación en plataformas digitales"),
  list(id = "t_extr",tipo = "ratio", num = "extr",den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación extranjera"),
  list(id = "prop_categoria_ocupacion", tipo = "prop", var_categoria = "categoria_ocupacion", filtro = "oc",
       etiqueta = "Distribución por categoría ocupacional")
)

# Dummies que necesitan los indicadores elegidos. Se usa `[[` (coincidencia
# exacta) porque `$` en listas acepta nombres parciales: `s$var` devolvería
# `var_categoria` en los indicadores tipo "prop".
dummies_requeridas <- function(specs) {
  d <- unique(unlist(lapply(specs, function(s) c(s[["filtro"]], s[["var"]], s[["num"]], s[["den"]]))))
  desconocidas <- setdiff(d, names(DUMMIES))
  if (length(desconocidas) > 0) {
    stop("Dummies sin definir en DUMMIES: ", paste(desconocidas, collapse = ", "))
  }
  d
}

# Indicadores a estimar: todos los de `tipo`, o solo los `ids` pedidos
# (que deben existir en INDICADORES y ser de ese tipo).
seleccionar_indicadores <- function(tipo, ids = NULL) {
  specs <- Filter(function(s) s[["tipo"]] == tipo, INDICADORES)
  if (length(specs) == 0) stop("No hay indicadores de tipo '", tipo, "' en INDICADORES.")
  if (is.null(ids)) return(specs)

  disponibles <- vapply(specs, function(s) s[["id"]], character(1))
  invalidos <- setdiff(ids, disponibles)
  if (length(invalidos) > 0) {
    stop("Indicadores no disponibles para el tipo '", tipo, "': ",
         paste(invalidos, collapse = ", "),
         ". Disponibles: ", paste(disponibles, collapse = ", "))
  }
  specs[disponibles %in% ids]
}

# Dummies a generar: por defecto las que necesitan los indicadores elegidos.
# Si se piden explícitamente, deben existir en DUMMIES y cubrir todo lo que
# los indicadores necesitan (pueden incluir dummies adicionales).
seleccionar_dummies <- function(specs, dummies = NULL) {
  requeridas <- dummies_requeridas(specs)
  if (is.null(dummies)) return(requeridas)

  desconocidas <- setdiff(dummies, names(DUMMIES))
  if (length(desconocidas) > 0) {
    stop("Dummies sin definir en DUMMIES: ", paste(desconocidas, collapse = ", "),
         ". Disponibles: ", paste(names(DUMMIES), collapse = ", "))
  }
  faltan <- setdiff(requeridas, dummies)
  if (length(faltan) > 0) {
    stop("Los indicadores elegidos también necesitan las dummies: ",
         paste(faltan, collapse = ", "))
  }
  dummies
}

# Columnas del csv que hay que leer para los indicadores y dummies elegidos.
columnas_requeridas <- function(specs, dummies, id_var, por_sexo) {
  unique(c(
    "ano", "mes", "estrato", "fact_cal", id_var,
    if (por_sexo) "sexo",
    unlist(lapply(DUMMIES[dummies], `[[`, "cols")),
    unlist(lapply(specs, `[[`, "var_categoria"))
  ))
}

# ---------------------------------------------------------------------------
# Preparación de datos y diseño muestral
# ---------------------------------------------------------------------------

# Crea `fecha`, recorta al rango pedido y construye solo las dummies necesarias.
# `desde` y `hasta` se comparan con el primer día de cada mes (ej. "2019-11-01"
# incluye noviembre de 2019).
preparar_datos <- function(dt, dummies, desde = NULL, hasta = NULL) {
  dt[, fecha := as.IDate(paste(ano, mes, "01", sep = "-"))]
  if (!is.null(desde)) dt <- dt[fecha >= as.IDate(desde)]
  if (!is.null(hasta)) dt <- dt[fecha <= as.IDate(hasta)]
  if (nrow(dt) == 0) stop("No hay datos en el rango de fechas indicado.")

  for (nm in dummies) {
    set(dt, j = nm, value = eval(DUMMIES[[nm]]$expr, envir = dt, enclos = baseenv()))
  }
  dt
}

# Descarta filas sin `id_var` y la renombra a `psu_id`. Devuelve NULL si no
# queda ninguna fila (p. ej. meses sin ese identificador).
crear_diseno <- function(dt, id_var) {
  dt <- dt[!is.na(get(id_var))]
  if (nrow(dt) == 0) return(NULL)
  dt[, psu_id := get(id_var)]
  dt |>
    as.data.frame() |>
    as_survey_design(ids = psu_id, strata = estrato, weights = fact_cal)
}

# ---------------------------------------------------------------------------
# Estimadores
# ---------------------------------------------------------------------------

estimar_total <- function(diseno, var, filtro, group_vars) {
  var_sym <- rlang::sym(var)
  filtro_sym <- rlang::sym(filtro)

  diseno |>
    filter(!!filtro_sym == 1) |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      estimacion = survey_total(!!var_sym, vartype = "cv"),
      n = unweighted(n()),
      gl = n_distinct(psu_id) - n_distinct(estrato),
      .groups = "drop"
    ) |>
    mutate(cv = estimacion_cv * 100, flag = flag_total(cv, n, gl)) |>
    arrange(across(all_of(group_vars)))
}

estimar_ratio <- function(diseno, num, den, filtro, group_vars) {
  num_sym <- rlang::sym(num)
  den_sym <- rlang::sym(den)
  filtro_sym <- rlang::sym(filtro)

  diseno |>
    filter(!!filtro_sym == 1) |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      estimacion = survey_ratio(!!num_sym, !!den_sym, vartype = c("se", "cv"), na.rm = TRUE),
      n = unweighted(n()),
      gl = n_distinct(psu_id) - n_distinct(estrato),
      .groups = "drop"
    ) |>
    mutate(se = estimacion_se, cv = estimacion_cv * 100, flag = flag_ratio(estimacion, se, n, gl)) |>
    arrange(across(all_of(group_vars)))
}

# La variable categórica va al final del group_by: survey_prop() calcula la
# proporción de cada categoría dentro de los grupos anteriores (fecha, sexo).
# Estandariza la salida a `variable_categoria` y `categoria`, de modo que
# cualquier variable nueva produce las mismas columnas.
estimar_prop <- function(diseno, var_categoria, filtro, group_vars) {
  filtro_sym <- rlang::sym(filtro)

  diseno |>
    filter(!!filtro_sym == 1) |>
    group_by(across(all_of(c(group_vars, var_categoria)))) |>
    summarise(
      estimacion = survey_prop(vartype = c("se", "cv"), na.rm = TRUE),
      n = unweighted(n()),
      gl = n_distinct(psu_id) - n_distinct(estrato),
      .groups = "drop"
    ) |>
    rename(categoria = all_of(var_categoria)) |>
    mutate(
      categoria = as.character(categoria),
      variable_categoria = var_categoria,
      se = estimacion_se,
      cv = estimacion_cv * 100,
      flag = flag_ratio(estimacion, se, n, gl)
    ) |>
    arrange(across(all_of(c(group_vars, "categoria"))))
}

# Dispatcher: elige el estimador según `spec$tipo`.
estimar_indicador <- function(diseno, spec, group_vars) {
  switch(
    spec[["tipo"]],
    total = estimar_total(diseno, spec[["var"]], spec[["filtro"]], group_vars),
    ratio = estimar_ratio(diseno, spec[["num"]], spec[["den"]], spec[["filtro"]], group_vars),
    prop  = estimar_prop(diseno, spec[["var_categoria"]], spec[["filtro"]], group_vars),
    stop("Tipo de indicador no reconocido: ", spec[["tipo"]])
  )
}

# ---------------------------------------------------------------------------
# Orquestación
# ---------------------------------------------------------------------------

# Estima los indicadores `specs` sobre un diseño (agregado y, si por_sexo, por sexo).
calcular_indicadores <- function(diseno, specs, territorio, por_sexo = TRUE) {
  resultados <- list()

  for (spec in specs) {
    resultados[[paste0(spec$id, "_reg")]] <- estimar_indicador(diseno, spec, group_vars = "fecha")
    if (por_sexo) {
      resultados[[paste0(spec$id, "_reg_sexo")]] <- estimar_indicador(diseno, spec, group_vars = c("fecha", "sexo"))
    }
  }

  bind_resultados(resultados, territorio)
}

bind_resultados <- function(resultados, territorio) {
  piezas <- lapply(names(resultados), function(nombre) {
    df <- as.data.table(resultados[[nombre]])
    df[, `:=`(
      indicador = sub("_reg(_sexo)?$", "", nombre),
      desagregacion = if (grepl("_sexo$", nombre)) "sexo" else "total",
      territorio = territorio
    )]
    df
  })
  rbindlist(piezas, fill = TRUE)
}

# ---------------------------------------------------------------------------
# Función principal
# ---------------------------------------------------------------------------

# Ejemplos:
#
# # Todos los totales de Tarapacá desde 12-2019 (csv según CSV_TERRITORIOS)
# estimar_fiabilidad("tarapaca", tipo = "total",
#                    id_var = "conglomerado", desde = "2019-12-01")
#
# # Solo la tasa de desocupación nacional hasta 11-2019, leyendo otro csv
# estimar_fiabilidad("nacional", tipo = "ratio",
#                    id_var = "id_directorio", hasta = "2019-11-01",
#                    indicadores = "t_des",
#                    ruta_csv = "ene_historico_nac.csv")
#
# # Distribución por categoría de 2024, indicando también las dummies a generar
# estimar_fiabilidad("tarapaca", tipo = "prop",
#                    id_var = "conglomerado",
#                    desde = "2024-01-01", hasta = "2024-12-01",
#                    dummies = "oc")

estimar_fiabilidad <- function(
  territorio,
  tipo,
  id_var,
  desde = NULL,
  hasta = NULL,
  indicadores = NULL,   # ids de INDICADORES a estimar (NULL = todos los del tipo)
  dummies = NULL,       # nombres de DUMMIES a generar (NULL = las que necesitan los indicadores)
  ruta_csv = NULL,      # reemplaza el csv de CSV_TERRITORIOS
  ruta_salida = NULL,
  por_sexo = TRUE
) {
  territorio <- match.arg(territorio, names(CSV_TERRITORIOS))
  tipo <- match.arg(tipo, c("total", "ratio", "prop"))
  id_var <- match.arg(id_var, c("id_directorio", "conglomerado"))
  options(survey.lonely.psu = "certainty")

  specs <- seleccionar_indicadores(tipo, indicadores)
  dummies <- seleccionar_dummies(specs, dummies)

  if (is.null(ruta_csv)) {
    ruta_csv <- CSV_TERRITORIOS[[territorio]]
  }
  if (is.null(ruta_salida)) {
    # Con una selección parcial de indicadores se agrega "_parcial" para no
    # pisar la salida completa del mismo tipo.
    sufijo <- paste0("_fiabilidad_", tipo, if (!is.null(indicadores)) "_parcial", ".csv")
    ruta_salida <- sub("\\.csv$", sufijo, ruta_csv)
  }

  dt <- fread(ruta_csv, select = columnas_requeridas(specs, dummies, id_var, por_sexo)) |>
    preparar_datos(dummies, desde = desde, hasta = hasta)

  # Un diseño por mes: srvyr resuelve group_by(fecha) subconjuntando el diseño
  # completo una vez por grupo, lo que es inviable con el consolidado nacional.
  meses <- split(dt, by = "fecha", sorted = TRUE)
  rm(dt)
  n_meses <- length(meses)

  resultados <- lapply(seq_along(meses), function(i) {
    etiqueta_mes <- names(meses)[i]
    message(sprintf("[%s | %s] mes %d de %d (%s)", territorio, tipo, i, n_meses, etiqueta_mes))

    diseno <- crear_diseno(meses[[i]], id_var = id_var)
    if (is.null(diseno)) {
      message("  sin datos de '", id_var, "' en ", etiqueta_mes, ": mes omitido")
      return(NULL)
    }
    calcular_indicadores(diseno, specs, territorio = territorio, por_sexo = por_sexo)
  })

  resumen <- rbindlist(resultados, fill = TRUE)
  if (nrow(resumen) == 0) {
    stop("Ningún mes del rango tiene datos de '", id_var, "'. ",
         "Revisa si el rango de fechas corresponde a ese identificador.")
  }

  fwrite(resumen, ruta_salida)
  message("Guardado en: ", ruta_salida)
  invisible(resumen)
}

estimar_fiabilidad("tarapaca", tipo = "ratio",
                    id_var = "conglomerado", desde = "2019-12-01",
                    indicadores = "t_extr",
                    ruta_csv = "ene_tarapaca.csv")