# Fiabilidad ENE — bases anuales (período histórico y normal en un solo archivo)
#
# Entrada: csv generados por consolidar_anual.R
#   - ene_anual_historico_<sufijo>.csv  (hasta 2019, id: `id_directorio`)
#   - ene_anual_<sufijo>.csv            (desde 2020, id: `conglomerado`)
# Una estimación por año, con el factor de expansión anual `fact_anual`.
#
# Uso:
#   calcular_fiabilidad_anual_historica(): ejecutar una sola vez.
#   calcular_fiabilidad_anual_normal():    ejecutar al incorporar un nuevo año;
#                                          puede pegar el resultado al histórico.

library(data.table)
library(dplyr)
library(srvyr)
library(survey)

# ---------------------------------------------------------------------------
# Flags de fiabilidad
# ---------------------------------------------------------------------------

# Totales: "b" no fiable (n < 60, gl < 9 o CV > 30); "a" poco fiable (CV 15-30); "" fiable
flag_total <- function(cv, n, gl) {
  dplyr::case_when(
    n < 60 | gl < 9 | cv > 30 ~ "b",
    n >= 60 & gl >= 9 & cv > 15 & cv <= 30 ~ "a",
    TRUE ~ ""
  )
}

# Tasas y proporciones: "b" si n < 60 o gl < 9; "a" si el error estándar supera
# el límite permitido para la magnitud de la estimación; "" fiable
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
# Preparación de datos y diseño muestral
# ---------------------------------------------------------------------------

COLUMNAS_BASE <- c(
  "ano", "edad", "cae_especifico", "ocup_form", "sector", "sexo", "estrato",
  "fact_anual", "cine11_1d", "cine11_2d", "ciso2", "b14_rev4cl_caenes", "b1"
)

# Variables que se construyen en crear_dummies() a partir de otras columnas del
# csv (no existen en el archivo, por lo que no se leen).
VARIABLES_DERIVADAS <- c("act_economica", "nivel_educativo", "cat_ocupacional", "ciuo_1d")

# Columnas a leer: las base, el identificador y las variables categóricas de
# los indicadores tipo "prop" (se agregan solas al añadir un indicador nuevo).
columnas_requeridas <- function(id_var) {
  categorias <- unlist(lapply(INDICADORES, function(s) s[["var_categoria"]]))
  categorias <- setdiff(categorias, VARIABLES_DERIVADAS)
  unique(c(COLUMNAS_BASE, id_var, categorias))
}

# Glosas de actividad económica a partir de b14_rev4cl_caenes; el resto de los
# valores se agrupa en "Otros sectores".
ACTIVIDAD_ECONOMICA <- c(
  "2"  = "Minería",
  "3"  = "Industria manufacturera",
  "6"  = "Construcción",
  "7"  = "Comercio",
  "8"  = "Transporte y almacenamiento",
  "9"  = "Hotelería y servicios de comida",
  "15" = "Administración pública",
  "16" = "Enseñanza",
  "17" = "Salud y asistencia social"
)

# Glosas de nivel educativo a partir de cine11_2d (un código por entrada; las
# claves se comparan como enteros, por lo que "01" y 1 son equivalentes); el
# resto de los valores se agrupa en "Sin clasificación".
NIVEL_EDUCATIVO <- c(
  "1"  = "Educación básica o menos",
  "2"  = "Educación básica o menos",
  "3"  = "Educación básica o menos",
  "10" = "Educación básica o menos",
  "14" = "Educación básica o menos",
  "24" = "Educación media H-C",
  "25" = "Educación media T-P",
  "34" = "Educación superior de ciclo corto (TNS)",
  "35" = "Educación superior de ciclo corto (TNS)",
  "46" = "Educación superior profesional y posgrado",
  "56" = "Educación superior profesional y posgrado",
  "64" = "Educación superior profesional y posgrado"
)

# Glosas de categoría ocupacional a partir de ciso2; el resto de los valores
# se agrupa en "Otras categorías".
CAT_OCUPACIONAL <- c(
  "1" = "Empleador/a",
  "2" = "Trabajador/a por cuenta propia",
  "3" = "Contratista dependiente",
  "4" = "Asalariado/a del sector privado",
  "5" = "Asalariado/a del sector público"
)

# Glosas de grupo ocupacional CIUO-08 a 1 dígito a partir de b1; el resto de
# los valores se agrupa en "Otras categorías".
CIUO08_1D <- c(
  "1"  = "1 - Directores y gerentes",
  "2"  = "2 - Profesionales científicos e intelectuales",
  "3"  = "3 - Técnicos y profesionales de nivel medio",
  "4"  = "4 - Personal de apoyo administrativo",
  "5"  = "5 - Trabajadores de los servicios y vendedores de comercios y mercados",
  "6"  = "6 - Agricultores y trabajadores calificados agropecuarios, forestales y pesqueros",
  "7"  = "7 - Oficiales, operarios y artesanos de artes mecánicas y de otros oficios",
  "8"  = "8 - Operadores de instalaciones y máquinas y ensambladores",
  "9"  = "9 - Ocupaciones elementales"
)

# Mantiene NA donde la variable de origen no existe (años sin dato), para que
# el indicador se omita en vez de quedar todo en "Otros sectores".
asignar_act_economica <- function(caenes) {
  glosa <- unname(ACTIVIDAD_ECONOMICA[as.character(caenes)])
  data.table::fifelse(is.na(caenes), NA_character_,
                      data.table::fifelse(is.na(glosa), "Otros sectores", glosa))
}

# Se normaliza a entero para que los códigos con cero a la izquierda ("01")
# o leídos como numéricos (1) calcen con las claves de NIVEL_EDUCATIVO.
asignar_nivel_educativo <- function(cine) {
  glosa <- unname(NIVEL_EDUCATIVO[as.character(suppressWarnings(as.integer(cine)))])
  data.table::fifelse(is.na(cine), NA_character_,
                      data.table::fifelse(is.na(glosa), "Sin clasificación", glosa))
}

asignar_cat_ocupacional <- function(ciso) {
  glosa <- unname(CAT_OCUPACIONAL[as.character(suppressWarnings(as.integer(ciso)))])
  data.table::fifelse(is.na(ciso), NA_character_,
                      data.table::fifelse(is.na(glosa), "Otras categorías", glosa))
}

asignar_ocupacion <- function(ciuo) {
  glosa <- unname(CIUO08_1D[as.character(suppressWarnings(as.integer(ciuo)))])
  data.table::fifelse(is.na(ciuo), NA_character_,
                      data.table::fifelse(is.na(glosa), "Otras categorías", glosa))
}

# Modifica `dt` por referencia
crear_dummies <- function(dt, desde = NULL) {
  dt[, `:=`(
    pet = as.integer(edad >= 15),
    fdt = as.integer(cae_especifico %in% 1:9),
    oc  = as.integer(cae_especifico %in% 1:7),
    des = as.integer(cae_especifico %in% 8:9),
    fft = as.integer(cae_especifico %in% 10:28),
    oi  = as.integer(ocup_form == 2),
    osi = as.integer(sector == 2),
    pj  = as.integer(edad %in% 15:29),
    pej = as.integer((sexo == 1 & edad >= 65) | (sexo == 2 & edad >= 60)),
    act_economica = asignar_act_economica(b14_rev4cl_caenes),
    nivel_educativo = asignar_nivel_educativo(cine11_2d),
    cat_ocupacional = asignar_cat_ocupacional(ciso2),
    ciuo_1d = asignar_ocupacion(b1)
  )]
  if (!is.null(desde)) dt <- dt[fecha >= as.IDate(desde)]
  dt
}
# Filtra filas sin `id_var` y la renombra a `psu_id`.
crear_diseno <- function(dt, id_var) {
  dt <- dt[!is.na(get(id_var))]
  dt[, psu_id := get(id_var)]
  dt |>
    as.data.frame() |>
    as_survey_design(ids = psu_id, strata = estrato, weights = fact_anual)
}

# ---------------------------------------------------------------------------
# Listado de indicadores
# ---------------------------------------------------------------------------
# Tipos (campo `tipo`):
#   "total": var, filtro            -> total ponderado de `var` en el universo `filtro`
#   "ratio": num, den, filtro       -> razón num/den en el universo `filtro`
#   "prop" : var_categoria, filtro  -> distribución porcentual de la variable
#                                      categórica `var_categoria` en el universo `filtro`
#   "total_cat": var_categoria, filtro -> total ponderado de cada categoría de
#                                      `var_categoria` en el universo `filtro`
#
# Para agregar una variable de distribución nueva: añadir una línea tipo "prop"
# aquí y asegurarse de que `var_categoria` esté en `var_iniciales_anual` de
# consolidar_anual.R (y reconsolidar). `filtro` debe ser una dummy creada en
# crear_dummies().

INDICADORES <- list(
  list(id = "fft",   tipo = "total", var = "fft",              filtro = "fft", etiqueta = "Fuera de la fuerza de trabajo"),
  list(id = "ft",    tipo = "total", var = "fdt",              filtro = "fdt", etiqueta = "Fuerza de trabajo"),
  list(id = "oc",    tipo = "total", var = "oc",               filtro = "oc",  etiqueta = "Ocupados"),
  list(id = "t_par", tipo = "ratio", num = "fdt", den = "pet", filtro = "pet", etiqueta = "Tasa de participación"),
  list(id = "t_oc",  tipo = "ratio", num = "oc",  den = "pet", filtro = "pet", etiqueta = "Tasa de ocupación"),
  list(id = "t_des", tipo = "ratio", num = "des", den = "fdt", filtro = "fdt", etiqueta = "Tasa de desocupación"),
  list(id = "t_oi",  tipo = "ratio", num = "oi",  den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación informal"),
  list(id = "t_osi", tipo = "ratio", num = "osi", den = "oc",  filtro = "oc",  etiqueta = "Tasa de ocupación sector informal"),
  list(id = "t_pj",  tipo = "ratio", num = "oc",  den = "pet",  filtro = "pj",  etiqueta = "Tasa de ocupación población joven"),
  list(id = "t_dpj",  tipo = "ratio", num = "des",  den = "fdt",  filtro = "pj",  etiqueta = "Tasa de desocupación población joven"),  
  list(id = "t_pej", tipo = "ratio", num = "oc", den = "pet",  filtro = "pej",  etiqueta = "Tasa de ocupación población en edad de jubilar"),
  list(id = "cat_ocup", tipo = "prop", var_categoria = "cat_ocupacional", filtro = "oc",
       etiqueta = "Distribución ocupados por categoría ocupacional (CISO-18)"),
  list(id = "act_econ", tipo = "prop", var_categoria = "act_economica", filtro = "oc",
       etiqueta = "Distribución ocupados por actividad económica"),
  list(id = "nivel_edu", tipo = "prop", var_categoria = "nivel_educativo", filtro = "oc",
       etiqueta = "Distribución ocupados por nivel educacional"), 
  list(id = "ciuo_1d", tipo = "prop", var_categoria = "ciuo_1d", filtro = "oc",
       etiqueta = "Distribución ocupados por grupo ocupacional CIUO08 a 1 dígito"),
  list(id = "cat_ocup_total", tipo = "total_cat", var_categoria = "cat_ocupacional", filtro = "oc",
       etiqueta = "Ocupados por categoría ocupacional (CISO-18)"),
  list(id = "act_econ_total", tipo = "total_cat", var_categoria = "act_economica", filtro = "oc",
       etiqueta = "Ocupados por actividad económica"),
  list(id = "nivel_edu_total", tipo = "total_cat", var_categoria = "nivel_educativo", filtro = "oc",
       etiqueta = "Ocupados por nivel educacional"),
  list(id = "ciuo_1d_total", tipo = "total_cat", var_categoria = "ciuo_1d", filtro = "oc",
       etiqueta = "Ocupados por grupo ocupacional CIUO08 a 1 dígito")
)

# ---------------------------------------------------------------------------
# Estimadores
# ---------------------------------------------------------------------------

# Total ponderado de `var` en el universo `filtro`, con CV, n, gl y flag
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

# Razón num/den ponderada en el universo `filtro`, con SE, CV, n, gl y flag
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
# proporción de cada categoría dentro de los grupos anteriores (ano, sexo).
# La salida se estandariza a `variable_categoria` y `categoria`.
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

# Total ponderado de cada categoría de `var_categoria` en el universo `filtro`.
# Misma salida estandarizada que estimar_prop() (`variable_categoria`,
# `categoria`), pero con el total y la fiabilidad de un total (CV, n, gl).
estimar_total_cat <- function(diseno, var_categoria, filtro, group_vars) {
  filtro_sym <- rlang::sym(filtro)

  diseno |>
    filter(!!filtro_sym == 1) |>
    group_by(across(all_of(c(group_vars, var_categoria)))) |>
    summarise(
      estimacion = survey_total(vartype = "cv", na.rm = TRUE),
      n = unweighted(n()),
      gl = n_distinct(psu_id) - n_distinct(estrato),
      .groups = "drop"
    ) |>
    rename(categoria = all_of(var_categoria)) |>
    mutate(
      categoria = as.character(categoria),
      variable_categoria = var_categoria,
      cv = estimacion_cv * 100,
      flag = flag_total(cv, n, gl)
    ) |>
    arrange(across(all_of(c(group_vars, "categoria"))))
}

# Se usa `[[` (coincidencia exacta): `$` aceptaría nombres parciales y
# `spec$var` devolvería `var_categoria` en los indicadores tipo "prop".
estimar_indicador <- function(diseno, spec, group_vars) {
  switch(
    spec[["tipo"]],
    total     = estimar_total(diseno, spec[["var"]], spec[["filtro"]], group_vars),
    ratio     = estimar_ratio(diseno, spec[["num"]], spec[["den"]], spec[["filtro"]], group_vars),
    prop      = estimar_prop(diseno, spec[["var_categoria"]], spec[["filtro"]], group_vars),
    total_cat = estimar_total_cat(diseno, spec[["var_categoria"]], spec[["filtro"]], group_vars),
    stop("Tipo de indicador no reconocido: ", spec[["tipo"]])
  )
}

# Un indicador no se calcula si alguna de sus variables es NA en todo el año
# (p. ej. ocup_form y sector no existen en los años más antiguos)
indicador_disponible <- function(spec, dt) {
  vars <- unlist(spec[c("var", "num", "den", "filtro", "var_categoria")])
  all(vapply(vars, function(v) any(!is.na(dt[[v]])), logical(1)))
}

# ---------------------------------------------------------------------------
# Orquestación
# ---------------------------------------------------------------------------

# Estima cada indicador disponible (total y por sexo) para un año y los une
calcular_indicadores <- function(diseno, dt, territorio, por_sexo = TRUE) {
  resultados <- list()

  for (spec in INDICADORES) {
    if (!indicador_disponible(spec, dt)) {
      message("  indicador '", spec$id, "' omitido: variable sin datos en este año")
      next
    }
    resultados[[paste0(spec$id, "_reg")]] <- estimar_indicador(diseno, spec, group_vars = "ano")
    if (por_sexo) {
      resultados[[paste0(spec$id, "_reg_sexo")]] <- estimar_indicador(diseno, spec, group_vars = c("ano", "sexo"))
    }
  }

  bind_resultados(resultados, territorio)
}

# Apila los resultados agregando columnas de indicador, desagregación y territorio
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

# Lee el csv (solo columnas necesarias) y calcula los indicadores año a año,
# cada año con su propio diseño muestral
calcular_desde_csv <- function(ruta_csv, id_var, territorio, desde = NULL, por_sexo = TRUE) {
  cols <- columnas_requeridas(id_var)
  ausentes <- setdiff(cols, names(fread(ruta_csv, nrows = 0L)))
  if (length(ausentes) > 0) {
    stop(basename(ruta_csv), ": faltan columnas (revisar consolidar_anual.R): ",
         paste(ausentes, collapse = ", "))
  }
  dt <- fread(ruta_csv, select = cols) |>
    crear_dummies(desde = desde)

  anos <- split(dt, by = "ano", sorted = TRUE)
  rm(dt)
  n_anos <- length(anos)

  resultados <- lapply(seq_along(anos), function(i) {
    message(sprintf("[%s] año %d de %d (%s)", territorio, i, n_anos, names(anos)[i]))
    dt_ano <- anos[[i]]
    dt_ano |>
      crear_diseno(id_var = id_var) |>
      calcular_indicadores(dt = dt_ano, territorio = territorio, por_sexo = por_sexo)
  })

  rbindlist(resultados, fill = TRUE)
}

# ---------------------------------------------------------------------------
# Funciones principales
# ---------------------------------------------------------------------------

# Período histórico (hasta 2019, id_directorio). Ejecutar una sola vez.
calcular_fiabilidad_anual_historica <- function(
  ruta_csv,
  territorio = NULL,
  ruta_salida = NULL,
  desde = NULL,   # opcional, p. ej. 2015
  carpeta = "data"
) {
  options(survey.lonely.psu = "certainty")

  # Entrada y salida quedan en `carpeta`
  ruta_csv <- file.path(carpeta, ruta_csv)

  if (is.null(territorio)) {
    territorio <- tools::file_path_sans_ext(basename(ruta_csv))
  }
  if (is.null(ruta_salida)) {
    ruta_salida <- sub("\\.csv$", "_fiabilidad.csv", ruta_csv)
  }

  resumen <- calcular_desde_csv(
    ruta_csv,
    id_var = "id_directorio",
    territorio = territorio,
    desde = desde
  )

  fwrite(resumen, ruta_salida)
  invisible(resumen)
}

# Pega el resumen normal al csv histórico, dejando una serie continua
unir_con_historico <- function(resumen, ruta_historico) {
  historico <- fread(ruta_historico)
  rbindlist(list(historico, resumen), fill = TRUE)
}

# Período normal (desde 2020, conglomerado). Ejecutar al agregar un nuevo año.
calcular_fiabilidad_anual_normal <- function(
  ruta_csv,
  territorio = NULL,
  ruta_salida = NULL,
  ruta_historico = NULL,   # si se entrega, pega el resultado al histórico
  desde = NULL,
  carpeta = "data"
) {
  options(survey.lonely.psu = "certainty")

  # Entrada, histórico y salida quedan en `carpeta`
  ruta_csv <- file.path(carpeta, ruta_csv)
  if (!is.null(ruta_historico)) ruta_historico <- file.path(carpeta, ruta_historico)

  if (is.null(territorio)) {
    territorio <- tools::file_path_sans_ext(basename(ruta_csv))
  }
  if (is.null(ruta_salida)) {
    ruta_salida <- sub("\\.csv$", "_fiabilidad.csv", ruta_csv)
  }

  resumen <- calcular_desde_csv(
    ruta_csv,
    id_var = "conglomerado",
    territorio = territorio,
    desde = desde
  )

  if (!is.null(ruta_historico)) {
    resumen <- unir_con_historico(resumen, ruta_historico)
  }

  fwrite(resumen, ruta_salida)
  invisible(resumen)
}

# Ejemplos de uso:

 calcular_fiabilidad_anual_historica("ene_anual_historico_tarapaca.csv", territorio = "tarapaca")
 calcular_fiabilidad_anual_normal(
   "ene_anual_tarapaca.csv",
   territorio = "tarapaca",
   ruta_historico = "ene_anual_historico_tarapaca_fiabilidad.csv"
 )

 calcular_fiabilidad_anual_historica("ene_anual_historico_nac.csv", territorio = "nacional")
 calcular_fiabilidad_anual_normal(
   "ene_anual_nac.csv",
   territorio = "nacional",
   ruta_historico = "ene_anual_historico_nac_fiabilidad.csv"
 )
