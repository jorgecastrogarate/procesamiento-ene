# Fiabilidad ENE — periodo normal (conglomerado)
#
# Cubre los meses en que el identificador de conglomerado es `conglomerado`
# (desde 12-2019). Se debe ejecutar cada mes, previa carga de nuevo trimestre.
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

# Tasas: "b" si n < 60 o gl < 9; "a" si el error estándar supera el límite
# permitido para la magnitud de la estimación; "" fiable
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

# Modifica `dt` por referencia
crear_dummies <- function(dt, desde = NULL) {
  dt[, fecha := as.IDate(paste(ano, mes, "01", sep = "-"))]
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
    tns = as.integer(cine11_2d %in% c(34, 35)),
    pro = as.integer(cine11_2d %in% c(46, 56, 64)),
    emtp = as.integer(cine11_2d == 25),
    ehc = as.integer(cine11_2d == 24)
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
    as_survey_design(ids = psu_id, strata = estrato, weights = fact_cal)
}

# ---------------------------------------------------------------------------
# Especificación de indicadores (solo totales y tasas)
# ---------------------------------------------------------------------------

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
  list(id = "t_pej", tipo = "ratio", num = "oc", den = "pet",  filtro = "pej",  etiqueta = "Tasa de ocupación población en edad de jubilar"),
  list(id = "t_ehc", tipo = "ratio", num = "oc", den = "pet",  filtro = "ehc",  etiqueta = "Tasa de ocupación población con enseñanza media (H-C)"),
  list(id = "t_emtp", tipo = "ratio", num = "oc", den = "pet",  filtro = "emtp",  etiqueta = "Tasa de ocupación población con enseñanza media (T-P)"), 
  list(id = "t_tns", tipo = "ratio", num = "oc", den = "pet",  filtro = "tns",  etiqueta = "Tasa de ocupación población con técnico de nivel superior"),
  list(id = "t_pro", tipo = "ratio", num = "oc", den = "pet",  filtro = "pro",  etiqueta = "Tasa de ocupación población con grado universitario")    
)


COLUMNAS_BASE <- c(
  "ano", "mes", "edad", "cae_especifico", "ocup_form", "sector",
  "sexo", "estrato", "fact_cal", "cine11_2d"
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

# Elige el estimador según el `tipo` de la especificación del indicador
estimar_indicador <- function(diseno, spec, group_vars) {
  switch(
    spec$tipo,
    total = estimar_total(diseno, spec$var, spec$filtro, group_vars),
    ratio = estimar_ratio(diseno, spec$num, spec$den, spec$filtro, group_vars),
    stop("Tipo de indicador no reconocido: ", spec$tipo)
  )
}

# ---------------------------------------------------------------------------
# Orquestación
# ---------------------------------------------------------------------------

# Estima cada indicador de INDICADORES (total y por sexo) para un mes y los une
calcular_indicadores <- function(diseno, territorio, por_sexo = TRUE) {
  resultados <- list()

  for (spec in INDICADORES) {
    resultados[[paste0(spec$id, "_reg")]] <- estimar_indicador(diseno, spec, group_vars = "fecha")
    if (por_sexo) {
      resultados[[paste0(spec$id, "_reg_sexo")]] <- estimar_indicador(diseno, spec, group_vars = c("fecha", "sexo"))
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

# Lee el csv (solo columnas necesarias) y calcula todos los indicadores
# mes a mes, cada mes con su propio diseño muestral
calcular_desde_csv <- function(ruta_csv, id_var, territorio, desde = NULL, por_sexo = TRUE) {
  dt <- fread(ruta_csv, select = unique(c(COLUMNAS_BASE, id_var))) |>
    crear_dummies(desde = desde)

  meses <- split(dt, by = "fecha", sorted = TRUE)
  rm(dt)
  n_meses <- length(meses)

  resultados <- lapply(seq_along(meses), function(i) {
    message(sprintf("[%s] mes %d de %d (%s)", territorio, i, n_meses, names(meses)[i]))
    meses[[i]] |>
      crear_diseno(id_var = id_var) |>
      calcular_indicadores(territorio = territorio, por_sexo = por_sexo)
  })

  rbindlist(resultados, fill = TRUE)
}

# Pega el resumen normal al csv histórico exportado por fiabilidad_historica.R,
# dejando una serie continua desde 2010 en una sola tabla.
unir_con_historico <- function(resumen, ruta_historico) {
  historico <- fread(ruta_historico)
  historico[, fecha := as.IDate(fecha)]
  rbindlist(list(historico, resumen), fill = TRUE)
}

# Combinaciones indicador-desagregación presentes en un resumen
combinaciones_indicadores <- function(x) {
  unique(paste(x$indicador, x$desagregacion, sep = "|"))
}

# Agrega los meses nuevos a la serie existente en `ruta_salida`. Reemplaza los
# meses >= `desde` si ya estaban, y advierte si el conjunto de indicadores
# nuevos difiere del de la fecha más reciente de la serie previa.
agregar_a_serie <- function(nuevo, ruta_salida, desde) {
  serie <- fread(ruta_salida)
  serie[, fecha := as.IDate(fecha)]

  ultima <- serie[fecha == max(fecha)]
  previos <- combinaciones_indicadores(ultima)
  nuevos <- combinaciones_indicadores(nuevo)

  agregados <- setdiff(nuevos, previos)
  quitados <- setdiff(previos, nuevos)

  if (length(agregados) > 0 || length(quitados) > 0) {
    warning(
      "Los indicadores de la actualización difieren de la serie existente (",
      format(max(serie$fecha)), ").",
      if (length(agregados) > 0) paste0("\n  Nuevos: ", paste(agregados, collapse = ", ")),
      if (length(quitados) > 0) paste0("\n  Ausentes: ", paste(quitados, collapse = ", ")),
      "\nSe recomienda actualizar la serie completa (actualizar = FALSE, sin `desde`).",
      call. = FALSE
    )
  }

  serie <- serie[fecha < as.IDate(desde)]
  rbindlist(list(serie, nuevo), fill = TRUE)
}

# ---------------------------------------------------------------------------
# Función principal
# ---------------------------------------------------------------------------

calcular_fiabilidad_normal <- function(
  ruta_csv,
  territorio = NULL,
  ruta_salida = NULL,
  ruta_historico = NULL,   # si se entrega, pega el resultado al histórico
  desde = NULL,            # opcional, p. ej. "2024-01-01"; útil para pruebas rápidas
  carpeta = "data",
  actualizar = FALSE       # TRUE: calcula solo desde `desde` y lo agrega a `ruta_salida`
) {
  options(survey.lonely.psu = "certainty")

    # Entrada
  ruta_csv <- file.path(carpeta, ruta_csv)

  if (is.null(territorio)) {
    territorio <- tools::file_path_sans_ext(basename(ruta_csv))
  }
  if (is.null(ruta_salida)) {
    ruta_salida <- sub("\\.csv$", "_fiabilidad.csv", ruta_csv)
  }

  if (actualizar) {
    if (is.null(desde)) stop("`actualizar = TRUE` requiere indicar `desde`.")
    if (!file.exists(ruta_salida)) {
      stop("No existe ", ruta_salida, "; ejecute primero la serie completa (actualizar = FALSE).")
    }
  }

  resumen <- calcular_desde_csv(
    ruta_csv,
    id_var = "conglomerado",
    territorio = territorio,
    desde = desde
  )

  if (actualizar) {
    resumen <- agregar_a_serie(resumen, ruta_salida, desde)
  } else if (!is.null(ruta_historico)) {
    ruta_historico <- file.path(carpeta, ruta_historico)
    resumen <- unir_con_historico(resumen, ruta_historico)
  }
  
  fwrite(resumen, ruta_salida)
  invisible(resumen)
}

# Ejemplo de uso:

# calcular_fiabilidad_normal(
#   "ene_tarapaca.csv",
#  territorio = "tarapaca",
#   ruta_historico = "ene_historico_tarapaca_fiabilidad.csv"
# )

# calcular_fiabilidad_normal(
#   "ene_nac.csv",
#  territorio = "nacional",
#   ruta_historico = "ene_historico_nac_fiabilidad.csv"
# )

# Actualización mensual (no rehace toda la base de datos)

 calcular_fiabilidad_normal(
   "ene_tarapaca.csv",
  territorio = "tarapaca",
  desde      = "2026-08-01", # mantener el último mes de actualización
  actualizar = TRUE
 )

 calcular_fiabilidad_normal(
   "ene_nac.csv",
  territorio = "nacional",
  desde      = "2026-08-01", # mantener el último mes de actualización
  actualizar = TRUE
 )