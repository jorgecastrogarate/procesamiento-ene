# Fiabilidad ENE — Libro de códigos

Calcula indicadores del mercado laboral desde microdatos ENE (INE) con su diseño muestral complejo, y les asigna un flag de fiabilidad (`""`, `"a"` o `"b"`) según el libro de códigos.

## Estructura (3 archivos)

| Archivo | Cuándo se ejecuta | Identificador de conglomerado |
|---|---|---|
| `fiabilidad_comun.R` | Nunca directamente: lo cargan los otros dos con `source()` | — |
| `fiabilidad_historica.R` | **Una sola vez** (o si cambia el histórico) | `id_directorio` |
| `fiabilidad_mensual.R` | **Cada mes**, con el csv actualizado | `conglomerado` |

## 1. `fiabilidad_comun.R`

### Flags
- `flag_total(cv, n, gl)`: `"b"` si `n < 60`, `gl < 9` o `cv > 30`; `"a"` si `cv` está entre 15 y 30 con los mínimos cumplidos; si no, `""`.
- `flag_ratio(estimacion, se, n, gl)`: igual idea, comparando `se` contra el límite `p^(2/3)/9` (con `1 - p` cuando `p >= 0.5`).

### Preparación de datos
- `crear_dummies(dt, desde)`: calcula `fecha` y las dummies (`pet`, `fdt`, `oc`, `des`, `fft`, `oi`, `osi`).
- `crear_diseno(dt, id_var)`: recibe `"id_directorio"` o `"conglomerado"`, descarta filas donde esa variable es `NA`, la renombra a `psu_id` y construye el `survey_design` (`ids = psu_id`, `strata = estrato`, `weights = fact_cal`). Como todo lo posterior usa `psu_id`, los estimadores sirven igual para ambos periodos.

### `INDICADORES`: lista de especificaciones
Cada elemento describe un indicador y su `tipo`:

| `tipo` | Campos | Qué calcula |
|---|---|---|
| `"total"` | `var`, `filtro` | Total ponderado de `var` dentro del universo `filtro` |
| `"ratio"` | `num`, `den`, `filtro` | Razón `num/den` dentro del universo `filtro` |
| `"prop"` | `var_categoria`, `filtro` | Distribución porcentual de una variable categórica dentro del universo `filtro` |

Todos llevan además `id` (nombre del indicador en la salida) y `etiqueta`.

**Agregar una nueva variable de categoría** es añadir una línea a `INDICADORES`, por ejemplo:

```r
list(id = "prop_nivel_educ", tipo = "prop", var_categoria = "nivel_educ", filtro = "pet",
     etiqueta = "Distribución por nivel educacional")
```

La columna `nivel_educ` debe existir en el csv de entrada. No hay que tocar ninguna función.

### Estimadores
- `estimar_total()`: `survey_total()` con CV, más `n`, `gl` (`n_distinct(psu_id) - n_distinct(estrato)`) y `flag_total()`.
- `estimar_ratio()`: `survey_ratio()` con `se` y `cv`, más `n`, `gl` y `flag_ratio()`.
- `estimar_prop_categoria(diseno, var_categoria, filtro, group_vars)`: agrupa por `group_vars` **y luego** `var_categoria` (queda al final para que `survey_prop()` calcule la proporción de cada categoría dentro de fecha, o fecha y sexo). Renombra la variable a `categoria` (texto) y agrega `variable_categoria` con el nombre original, de modo que cualquier variable nueva produce la misma estructura de columnas. Aplica `flag_ratio()`.
- `estimar_indicador(diseno, spec, group_vars)`: dispatcher con `switch()` sobre `spec$tipo` (`total`, `ratio`, `prop`); falla con un error claro si el tipo no existe.

### Orquestación
- `calcular_indicadores(diseno, territorio, por_sexo = TRUE)`: recorre `INDICADORES`, estima cada uno agregado (`group_vars = "fecha"`) y por sexo (`c("fecha", "sexo")`), y devuelve **una sola tabla larga**.
- `bind_resultados(resultados, territorio)`: une la lista de resultados y agrega `indicador` (nombre sin el sufijo `_reg`/`_reg_sexo`), `desagregacion` (`"total"`/`"sexo"`) y `territorio`.

### Lectura y cálculo mes a mes
- `COLUMNAS_BASE` y `columnas_necesarias(id_var)`: lista de columnas del csv que realmente se usan (las base, el identificador de conglomerado y las variables de los indicadores tipo `"prop"`, que se toman solas de `INDICADORES`). Se leen solo esas con `fread(select = ...)`. Si agregas un indicador que use otra columna cruda, inclúyela en `COLUMNAS_BASE`.
- `calcular_desde_csv(ruta_csv, id_var, territorio, desde, por_sexo)`: lee el csv, crea las dummies, separa la tabla por `fecha` y, **para cada mes**, arma su diseño muestral (`crear_diseno()`) y llama a `calcular_indicadores()`. Une los resultados de todos los meses y muestra en consola el avance (`mes i de N`).

## 2. `fiabilidad_historica.R`

`calcular_fiabilidad_historica(ruta_csv, territorio, ruta_salida, desde)`: `calcular_desde_csv(id_var = "id_directorio")` → `fwrite()`. Por defecto guarda `<csv>_fiabilidad_historica.csv`. `desde` (opcional, por ejemplo `"2015-01-01"`) recorta el periodo y sirve para pruebas rápidas.

## 3. `fiabilidad_mensual.R`

`calcular_fiabilidad_mensual(ruta_csv, territorio, ruta_salida, ruta_historico, desde)`: el mismo flujo con `id_var = "conglomerado"`. Si se entrega `ruta_historico`, llama a `unir_con_historico()`, que lee el csv histórico, convierte `fecha` a `IDate` y lo une con `rbindlist(fill = TRUE)` al resultado mensual. Por defecto guarda `<csv>_fiabilidad.csv`.

## Salida

Un único csv por territorio en formato largo. Columnas principales:

| Columna | Contenido |
|---|---|
| `fecha` | Primer día del mes |
| `sexo` | Solo en `desagregacion == "sexo"` |
| `variable_categoria`, `categoria` | Solo en indicadores tipo `"prop"` (`NA` en el resto) |
| `estimacion`, `se`, `cv` | Estimación y errores (`se` no existe para totales) |
| `n`, `gl`, `flag` | Casos, grados de libertad y flag de fiabilidad |
| `indicador`, `desagregacion`, `territorio` | Identificación del indicador |

No se hace ningún reshape: la preparación para visualización queda para un script posterior.

## Flujo de uso

```r
# Una vez:
source("fiabilidad_historica.R")
calcular_fiabilidad_historica("ene_historico_tarapaca.csv", territorio = "tarapaca")

# Cada mes:
source("fiabilidad_mensual.R")
calcular_fiabilidad_mensual(
  "ene_tarapaca.csv",
  territorio = "tarapaca",
  ruta_historico = "ene_historico_tarapaca_fiabilidad_historica.csv"
)
```

## Rendimiento con el consolidado nacional

Calcular todos los meses en un solo diseño es lento a esta escala: srvyr resuelve `group_by(fecha)` subconjuntando el diseño completo una vez por grupo, así que el costo crece como (nº de grupos) × (nº de filas). Con millones de filas y unos 200 meses, la corrida nacional no termina en un tiempo razonable. Se corrigió con tres cambios:

1. **Un diseño por mes**: `calcular_desde_csv()` separa la tabla por `fecha` y cada cálculo trabaja solo con las filas de ese mes.
2. **Lectura selectiva de columnas**: `fread(select = ...)` en vez de leer todo el consolidado.
3. **Sin copias completas**: `crear_dummies()` modifica la tabla por referencia.

Recomendación al probar: corre primero `desde = "2024-01-01"` y revisa el tiempo por mes; y compara el resultado de Tarapacá con el de la versión anterior para confirmar que las cifras coinciden.

## Cambios respecto a la versión anterior

- Las categorías pasaron a ser un tipo de indicador (`"prop"`) dentro de `INDICADORES`; se eliminó el cálculo aparte de `categoria_ocupacion`.
- Se eliminó `reshape_prop_categoria()`.
- Salida: de 3 csv a 1. Las proporciones por categoría van en la misma tabla, por lo que ahora también se unen al histórico (antes el csv de categorías no se unía).
- `calcular_indicadores()` ahora devuelve directamente la tabla final y los scripts se reducen a una llamada a `calcular_desde_csv()`.
- El cálculo se hace mes a mes (ver *Rendimiento*), y `crear_dummies()` ya no copia la tabla.

## Puntos a verificar

- Si la variable categórica tiene `NA`, `group_by()` los trata como una categoría más (`categoria = NA`), y entran en el denominador de la proporción.
- Los nombres `estimacion_cv` y `estimacion_se` dependen de cómo la versión instalada de `srvyr` nombra las columnas al pedir `vartype`.
- Se asume que `estrato` y `fact_cal` significan lo mismo en ambos periodos.
