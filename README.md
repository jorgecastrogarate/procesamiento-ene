# Procesamiento de datos de la Encuesta Nacional de Empleo, INE

Repositorio de procesamiento de datos crudos en csv de la **Encuesta Nacional de Empleo (ENE)** del INE, cálculo indicadores del mercado laboral con su **fiabilidad** (nacional y Región de Tarapacá) y exportación a formato **JSON** para su visualización web.

Los resultados alimentan el [visor interactivo OLT](https://github.com/jorgecastrogarate/visor-interactivo-olt).

## Flujo general

```mermaid
flowchart LR
    A\[INE: bases trimestrales] --> B\[descarga\_ene.R]
    B --> C\[consolidar\_bbdd.R]
    C --> D\[fiabilidad\_historica.R<br/>una sola vez]
    C --> E\[fiabilidad\_normal.R]
    D --> F\[ene\_a\_json.R]
    E --> F
    G\[INE: bases anualizadas<br/>descarga manual] --> H\[consolidar\_anual.R]
    H --> I\[fiabilidad\_anual.R]
    I --> J\[ene\_anual\_a\_json.R]
    F --> K\[(JSON para el visor)]
    J --> K
```

La ENE usa `id\_directorio` como identificador del diseño muestral hasta 11-2019 y `conglomerado` desde 12-2019. Por eso el cálculo de fiabilidad se separa en un período **histórico** y uno **normal**. En las bases anuales la separación ocurre en 2020.

## 1\. Actualización mensual (trimestres móviles)

El script `actualizacion\_mensual.R` ejecuta todo el flujo en orden:

|Script|Función|
|-|-|
|`descarga\_ene.R`|Descarga desde el INE los trimestres móviles publicados que aún no están en local y detecta el último mes disponible.|
|`consolidar\_bbdd.R`|Lee los CSV trimestrales, conserva las variables de interés para cálculo de indicadores y los exporta consolidados para el país y para Tarapacá, separados en histórico (hasta 11-2019) y actual (desde 12-2019).|
|`fiabilidad\_normal.R`|Calcula los indicadores desde 12-2019 con diseño muestral complejo (`srvyr`/`survey`), junto con sus flags de fiabilidad. Puede calcular solo los meses nuevos y agregarlos a la serie existente.|
|`ene\_a\_json.R`|Convierte los resultados de estimación a un JSON listo para el visor.|

## 2\. Período histórico (ejecución única)

|Script|Función|
|-|-|
|`fiabilidad\_historica.R`|Calcula los mismos indicadores para los meses hasta 11-2019, usando `id\_directorio`. Se ejecuta una sola vez, salvo que cambie el histórico o se agreguen variables nuevas en `consolidar\_bbdd.R`. Su resultado se une a la serie del período normal.|

## 3\. Bases anuales

Las bases anualizadas **se descargan manualmente** desde la [página de Ocupación y Desocupación del INE](https://www.ine.gob.cl/estadisticas-por-tema/mercado-laboral/ocupacion-y-desocupacion).

|Script|Función|
|-|-|
|`consolidar\_anual.R`|Consolida las bases anuales para el país y para Tarapacá, separadas en histórico (hasta 2019) y actual (desde 2020).|
|`fiabilidad\_anual.R`|Calcula indicadores escogidos con sus flags de fiabilidad. Cubre el período histórico y el normal.|
|`ene\_anual\_a\_json.R`|Convierte los resultados estimación anuales a JSON.).|

## Fiabilidad

Los indicadores se marcan como **fiables**, **poco fiables** o **no fiables** según las reglas de fiabilidad del libro de códigos de la ENE (INE).

## Créditos

La consolidación de bases se en el repositorio [felipeobregon26/ene-ine-chile](https://github.com/felipeobregon26/ene-ine-chile).

## Créditos

La lectura y consolidación de la base de datos completa está basada en el repositorio [felipeobregon26/ene-ine-chile](https://github.com/felipeobregon26/ene-ine-chile).

## Origen del proyecto
 
Este repositorio se creó originalmente con el nombre `visor-interactivo-olt`, y reunía en un solo lugar el procesamiento de los microdatos de la ENE y el despliegue web en Shiny mediante archivos Quarto. Posteriormente, la página web se desarrolló por separado como HTML estático, sin Shiny, en el repositorio del mismo [nombre](https://github.com/jorgecastrogarate/visor-interactivo-olt). Este repositorio se renombró como `procesamiento-ENE`, rama `procesamiento-ENE`, porque ahora solo procesa las bases de datos y genera los JSON que consume el visor. No obstante, la rama principal (`main`) conserva el historial de despliegue en Shiny.

## Declaración de uso de inteligencia artificial generativa

Este proyecto se desarrolló con la asistencia de un modelo de lenguaje de IA generativa:

* **Herramienta:** Claude Sonnet 5.5 (Anthropic), usado mediante la interfaz de chat de Claude.
* **Período de uso:** 2026.
* **Alcance:** apoyo en la escritura y revisión del código R de los scripts. El diseño del flujo, las decisiones metodológicas y los criterios de fiabilidad (basados en el libro de códigos de la ENE) fueron definidos por el autor.
* **Supervisión humana:** el autor revisó, probó y adaptó el código generado, y es responsable de su contenido y de los resultados.

