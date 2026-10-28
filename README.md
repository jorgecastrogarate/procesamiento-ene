# Fiabilidad ENE — Libro de códigos

Calcula totales y tasas del mercado laboral desde microdatos ENE (INE) con su diseño muestral complejo, y les asigna un flag de fiabilidad (`""`, `"a"` o `"b"`) según el libro de códigos.

## Estructura (3 archivos)

| Archivo | Cuándo se ejecuta | Identificador de conglomerado |
|---|---|---|
| `fiabilidad_historica.R` | **Una sola vez** (o si cambia el histórico) | `id_directorio` |
| `fiabilidad_normal.R` | **Cada vez que se actualizan los datos** | `conglomerado` |
| `fiabilidad_por_tipo.R` | **A demanda**, una vez por tipo de indicador | A elección: `id_directorio` o `conglomerado` |

Cada archivo es **autocontenido**: no hay un script común que se cargue con `source()`. Las funciones de flags, preparación de datos, estimadores y orquestación están duplicadas en ambos, con la única diferencia de qué `id_var` usan y, en el normal, la opción de unir con el histórico.

## Qué calcula cada uno

Solo **totales** y **tasas** (razones), con su flag de fiabilidad. Ya no se calcula la distribución por categoría ocupacional (`survey_prop()`) ni su fiabilidad — se quitó por completo.

### Flags
- `flag_total(cv, n, gl)`: `"b"` si `n < 60`, `gl < 9` o `cv > 30`; `"a"` si `cv` está entre 15 y 30 con los mínimos cumplidos; si no, `""`.
- `flag_ratio(estimacion, se, n, gl)`: igual idea, comparando `se` contra el límite `p^(2/3)/9` (con `1 - p` cuando `p >= 0.5`).

### Preparación de datos
- `crear_dummies(dt, desde)`: calcula `fecha` y las dummies (`pet`, `fdt`, `oc`, `des`, `fft`, `oi`, `osi`). Modifica la tabla por referencia (no copia).
- `crear_diseno(dt, id_var)`: descarta filas donde `id_var` es `NA`, la renombra a `psu_id` y construye el `survey_design` (`ids = psu_id`, `strata = estrato`, `weights = fact_cal`).

### `INDICADORES`
Lista con 7 indicadores, todos `tipo = "total"` o `tipo = "ratio"`:

| `tipo` | Campos | Qué calcula |
|---|---|---|
| `"total"` | `var`, `filtro` | Total ponderado de `var` dentro del universo `filtro` |
| `"ratio"` | `num`, `den`, `filtro` | Razón `num/den` dentro del universo `filtro` |

### Estimadores
- `estimar_total()`: `survey_total()` con CV, más `n`, `gl` y `flag_total()`.
- `estimar_ratio()`: `survey_ratio()` con `se` y `cv`, más `n`, `gl` y `flag_ratio()`.
- `estimar_indicador(diseno, spec, group_vars)`: dispatcher con `switch()` sobre `spec$tipo`.

### Orquestación
- `calcular_indicadores(diseno, territorio, por_sexo)`: recorre `INDICADORES`, estima cada uno agregado y por sexo, y devuelve una tabla larga.
- `bind_resultados(resultados, territorio)`: agrega `indicador`, `desagregacion` y `territorio`.
- `calcular_desde_csv(ruta_csv, id_var, territorio, desde, por_sexo)`: lee el csv (solo las columnas en `COLUMNAS_BASE` + `id_var`), prepara las dummies, separa por `fecha` y calcula **mes a mes**, cada mes con su propio diseño muestral (ver *Rendimiento* más abajo).

## `fiabilidad_historica.R`

`calcular_fiabilidad_historica(ruta_csv, territorio, ruta_salida, desde)`: `calcular_desde_csv(id_var = "id_directorio")` → `fwrite()`. Por defecto guarda `<csv>_fiabilidad_historica.csv`.

## `fiabilidad_normal.R`

`calcular_fiabilidad_normal(ruta_csv, territorio, ruta_salida, ruta_historico, desde)`: igual flujo con `id_var = "conglomerado"`. Si se entrega `ruta_historico`, llama a `unir_con_historico()`, que lee el csv histórico, convierte `fecha` a `IDate` y lo une con `rbindlist(fill = TRUE)`. Por defecto guarda `<csv>_fiabilidad.csv`.

## `fiabilidad_por_tipo.R`

Script independiente que estima **un tipo de indicador por corrida**. El csv se elige por territorio (`tarapaca` o `nacional`) y puede reemplazarse con `ruta_csv`. Es el único de los tres que incluye proporciones por categoría (`survey_prop()`).

`estimar_fiabilidad(territorio, tipo, id_var, desde, hasta, indicadores, dummies, ruta_csv, ruta_salida, por_sexo)`:

| Parámetro | Qué elige |
|---|---|
| `territorio` | `"tarapaca"` o `"nacional"`. Define el csv de lectura según la tabla `CSV_TERRITORIOS` (al inicio del script; por defecto `ene_tarapaca.csv` y `ene_nac.csv`) y es también la etiqueta de la columna `territorio` |
| `tipo` | `"total"`, `"ratio"` o `"prop"`: se estiman solo los indicadores de `INDICADORES` con ese `tipo` |
| `id_var` | `"id_directorio"` o `"conglomerado"` (PSU del diseño muestral) |
| `desde`, `hasta` | rango de fechas, ambos opcionales e inclusivos; se comparan con el primer día de cada mes (`hasta = "2019-11-01"` incluye noviembre de 2019) |
| `indicadores` | opcional. Ids de `INDICADORES` a estimar (por ejemplo `"t_des"` o `c("ft", "oc")`). Por defecto, todos los del tipo. Falla si un id no existe o es de otro tipo, y muestra los disponibles |
| `dummies` | opcional. Nombres de `DUMMIES` a generar. Por defecto, las que necesitan los indicadores elegidos. Si se indican, deben existir en `DUMMIES` y cubrir lo que los indicadores necesitan (pueden incluir otras adicionales) |
| `ruta_csv` | opcional. Reemplaza el csv de `CSV_TERRITORIOS`, por ejemplo para leer el csv histórico o un csv específico de un tipo de indicador |

Detalles de funcionamiento:

- **Columnas mínimas por csv**: `DUMMIES` declara qué columnas necesita cada dummy, y `columnas_requeridas()` calcula las que exige el tipo elegido (más `ano`, `mes`, `estrato`, `fact_cal`, `id_var`, y `sexo` si `por_sexo = TRUE`). Cada csv puede traer solo esas columnas; solo se crean las dummies necesarias.
- **Proporciones**: `estimar_prop()` agrupa por fecha (y sexo) y luego por la variable categórica, de modo que `survey_prop()` calcula la proporción de cada categoría dentro de cada grupo. Devuelve `variable_categoria` y `categoria`, y aplica `flag_ratio()`. Para sumar otra variable categórica basta una línea `tipo = "prop"` en `INDICADORES`.
- **Meses sin el identificador**: si el rango incluye meses donde `id_var` es `NA` (por ejemplo `id_directorio` después de 11-2019), esos meses se omiten con un mensaje. Si ningún mes del rango tiene datos, se detiene con un error.
- **Un diseño por mes**, igual que en los otros scripts, por el rendimiento con el consolidado nacional.
- **Salida**: por defecto `<csv>_fiabilidad_<tipo>.csv`, en formato largo con las mismas columnas que los otros scripts. Si se usa `indicadores`, el archivo termina en `_parcial.csv` para no pisar la salida completa del mismo tipo.

```r
source("fiabilidad_por_tipo.R")

# Todos los totales de Tarapacá desde 12-2019 (csv según CSV_TERRITORIOS)
estimar_fiabilidad("tarapaca", tipo = "total",
                   id_var = "conglomerado", desde = "2019-12-01")

# Solo la tasa de desocupación nacional hasta 11-2019, leyendo otro csv
estimar_fiabilidad("nacional", tipo = "ratio",
                   id_var = "id_directorio", hasta = "2019-11-01",
                   indicadores = "t_des",
                   ruta_csv = "ene_historico_nac.csv")

# Distribución por categoría de 2024, indicando también las dummies a generar
estimar_fiabilidad("tarapaca", tipo = "prop",
                   id_var = "conglomerado",
                   desde = "2024-01-01", hasta = "2024-12-01",
                   dummies = "oc")
```

Como los demás, es una copia independiente de la lógica: un cambio en los estimadores o los flags hay que replicarlo a mano en cada script.

## Salida

Un único csv por territorio, formato largo:

| Columna | Contenido |
|---|---|
| `fecha` | Primer día del mes |
| `sexo` | Solo en `desagregacion == "sexo"` |
| `estimacion`, `se`, `cv` | Estimación y errores (`se` no existe para totales) |
| `n`, `gl`, `flag` | Casos, grados de libertad y flag de fiabilidad |
| `indicador`, `desagregacion`, `territorio` | Identificación del indicador |

## Flujo de uso

```r
# Una vez:
source("fiabilidad_historica.R")
calcular_fiabilidad_historica("ene_historico_tarapaca.csv", territorio = "tarapaca")

# Cada actualización:
source("fiabilidad_normal.R")
calcular_fiabilidad_normal(
  "ene_tarapaca.csv",
  territorio = "tarapaca",
  ruta_historico = "ene_historico_tarapaca_fiabilidad_historica.csv"
)
```

## Rendimiento con el consolidado nacional

Calcular todos los meses en un solo diseño es lento a esta escala: srvyr resuelve `group_by(fecha)` subconjuntando el diseño completo una vez por grupo, así que el costo crece como (nº de grupos) × (nº de filas). Con millones de filas y ~200 meses, una corrida nacional en un solo diseño no termina en un tiempo razonable. Por eso `calcular_desde_csv()`:

1. Arma **un diseño por mes** (cada cálculo trabaja solo con las filas de ese mes).
2. Lee **solo las columnas necesarias** con `fread(select = ...)`.
3. No copia la tabla completa en `crear_dummies()`.

Recomendación al probar: corre primero con `desde = "2024-01-01"` y revisa el tiempo por mes antes de correr el histórico completo.

## Cambios respecto a la versión anterior

- Se volvió a dos scripts en vez de tres: ya no hay un `fiabilidad_comun.R` cargado con `source()`; cada script tiene sus propias copias de las funciones.
- Se eliminó por completo el cálculo de la distribución por categoría (`estimar_prop()`, el tipo de indicador `"prop"` y su entrada en `INDICADORES`). Solo quedan totales y tasas.
- El script mensual se renombró a `fiabilidad_normal.R` (`calcular_fiabilidad_normal()`).

## Puntos a verificar

- Los nombres `estimacion_cv` y `estimacion_se` dependen de cómo la versión instalada de `srvyr` nombra las columnas al pedir `vartype`.
- Se asume que `estrato` y `fact_cal` significan lo mismo en ambos periodos.
- Como ambos scripts son independientes, si cambias algo en uno (por ejemplo, agregar un indicador) hay que replicarlo a mano en el otro.
