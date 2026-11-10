# Visor Interactivo — ENE y Ocupaciones

Visor web (Shiny) con indicadores del mercado laboral de la Encuesta Nacional de Empleo (ENE) del Instituo Naciona de Estadísticas (INE) para Tarapacá y el total nacional, más un catálogo de ocupaciones CIUO-08.CL. Este repositorio incluye los scripts de R que procesan los microdatos, calculan la fiabilidad de las estimaciones y generan los JSON que consumen los módulos del visor.

## Flujo general

```mermaid
flowchart LR
  A[descarga_ene.R] --> B[consolidar_bbdd.R / consolidar_anual.R]
  B --> C[fiabilidad_historica.R / fiabilidad_normal.R / fiabilidad_anual.R]
  C --> D[ene_a_json.R / ene_anual_a_json.R]
  E[datos_a_json.R] --> F
  D --> F[modulo_*.qmd → www/*.html]
  F --> G[app.R]
```

## Scripts de R (carpeta principal)

| Script | Función |
|---|---|
| `descarga_ene.R` | Descarga desde el INE las bases trimestrales de la ENE (csv, desde 2010) a `csv/`, conservando solo los archivos ya publicados. |
| `consolidar_bbdd.R` | Lee todos los csv trimestrales, conserva las variables de interés y los une en una sola tabla. Exporta, por territorio (nacional y Tarapacá), un archivo histórico (hasta 11-2019, conglomerado `id_directorio`) y uno actual (desde 12-2019, `conglomerado`) en `data/`. |
| `consolidar_anual.R` | Igual que el anterior, pero para las bases anuales (`csv_anuales/ano-AAAA.csv`, factor `fact_anual`). Genera los archivos `ene_anual_historico_*` y `ene_anual_*` en `data/`. |
| `fiabilidad_historica.R` | Calcula mes a mes totales y tasas con su flag de fiabilidad (`""`, `"a"` poco fiable, `"b"` no fiable) para el periodo con `id_directorio` (hasta 11-2019), según el libro de códigos y el diseño muestral complejo (`srvyr`/`survey`). Se ejecuta una sola vez. |
| `fiabilidad_normal.R` | Lo mismo para el periodo con `conglomerado` (desde 12-2019). Se ejecuta cada vez que se incorporan nuevos trimestres, consolidando toda la serie (incluido el histórico). |
| `fiabilidad_anual.R` | Calcula la fiabilidad con las bases anuales: incluye totales, tasas y distribuciones por categoría (`survey_prop()`). Tiene funciones para el periodo histórico y el normal. |
| `ene_a_json.R` | Toma los csv de fiabilidad trimestral (`data/ene_tarapaca_fiabilidad.csv`, `data/ene_nac_fiabilidad.csv`), agrega etiquetas (sexo, territorio, flag, trimestre móvil), valida los datos y escribe `data/json/ene_indicadores.json`. |
| `ene_anual_a_json.R` | Hace lo mismo con los resultados anuales. Usa `data/diccionario_categorias.csv` para etiquetar categorías. Escribe `ene_indicadores_anuales.json` y un catálogo de indicadores (`ene_indicadores_anuales_catalogo.json`). |
| `datos_a_json.R` | Exporta a `data/json/` el catálogo CIUO-08.CL incluido en el excel `data/CIUO08.xlsx`, los perfiles de ChileValora (`chilevalora.json`) y datos de requisitos y competencias de SABE y ENADEL `data/datos_competencias.xlsx` para el módulo de ocupaciones. |
| `app.R` | Aplicación Shiny que presenta el visor (ver abajo). |

Los flags de fiabilidad siguen el libro de códigos:

- Totales: `"b"` si `n < 60`, `gl < 9` o `cv > 30`; `"a"` si `cv` está entre 15 y 30; si no, `""`.
- Tasas: `"b"` si `n < 60` o `gl < 9`; `"a"` si el error estándar supera el límite `p^(2/3)/9` (con `1 - p` cuando `p >= 0.5`); si no, `""`.

Para el procesamiento mensual se arma un diseño muestral por mes para mayor eficiencia, indicando el avance de cada periodo en la consola.

## Aplicación Shiny (`app.R`)

La app usa `bslib::page_navbar()` con tres pestañas. No tiene lógica de servidor: cada pestaña incrusta en un `iframe` responsivo (altura dinámica, menú colapsable en celular) un módulo HTML estático ubicado en `www/`.

| Pestaña | Módulo | Contenido |
|---|---|---|
| Inicio | `www/modulo_portada.html` | Presentación del visor y acceso a los módulos. |
| Indicadores ENE | `www/modulo_ene.html` | Series mensuales y anuales de indicadores laborales, por territorio y sexo, con indicación de fiabilidad. |
| Ocupaciones CIUO-08 | `www/modulo_ocupaciones.html` | Catálogo de ocupaciones CIUO-08.CL. |

Los botones de la portada piden el cambio de pestaña mediante `postMessage` (mensaje `visor-ir`); `app.R` lo recibe y activa la pestaña cuyo `value` coincide con `destino`. Para agregar un módulo basta añadir un `nav_panel()` con su `iframe_modulo()` y un bloque equivalente en la portada.

Los módulos HTML se generan con Quarto a partir de `modulo_portada.qmd`, `modulo_ene.qmd` y `modulo_ocupaciones.qmd`. Incluyen los JSON de `data/json/` dentro del HTML, por lo que **al actualizar los datos hay que volver a ejecutar los scripts `*_a_json.R` y renderizar de nuevo los `.qmd`**, dejando los HTML resultantes en `www/`.

```r
shiny::runApp()
```

## Actualización mensual (resumen)

1. `descarga_ene.R` → `consolidar_bbdd.R` (y `consolidar_anual.R` si hay nuevo año).
2. `fiabilidad_normal.R` (y `fiabilidad_anual.R` para datos anuales).
3. `ene_a_json.R` y `ene_anual_a_json.R`.
4. Renderizar los `.qmd` modificados a `www/` y reiniciar la app.

## Carpetas

`csv/`, `csv_anuales/`, `data/`, `excel/`, `extras/` y `test/` están en `.gitignore` (datos y material auxiliar); `www/` contiene los módulos HTML que sirve la app.

## Qué sigue

1. **Incorporar datos anuales en modulo_ene.qmd:** verificar la correcta generación de las estimaciones de proporciones y su consistencia.

2. **Desarrollar un módulo de educación técnico-profesional para la región de Tarapacá:** integrar y organizar información relevante sobre la oferta formativa regional.

3. **Optimizar la lógica del aplicativo Shiny y migrar su visualización:** revisar y ajustar el funcionamiento del aplicativo, para posteriormente renderizarlo y desplegarlo en una plataforma alternativa.