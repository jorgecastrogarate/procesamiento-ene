# app.R
library(shiny)
library(bslib)

# Iframe responsivo: usa dvh (alto dinámico en móviles, evita que la
# barra del navegador tape contenido) con vh como respaldo.
iframe_modulo <- function(src, titulo) {
  tags$iframe(
    src = src,
    title = titulo,
    class = "modulo-iframe",
    loading = "eager"
  )
}

ui <- page_navbar(
  title = "Visor Interactivo (test)",
  theme = bs_theme(version = 5),
  fillable = FALSE,
  collapsible = TRUE,   # menú tipo hamburguesa en celular

  header = tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1"),
    tags$style(HTML("
      .modulo-iframe {
        display: block;
        width: 100%;
        border: 0;
        height: calc(100vh - 110px);    /* respaldo */
        height: calc(100dvh - 110px);   /* móviles modernos */
      }
      /* Quitar padding extra en pantallas chicas */
      @media (max-width: 576px) {
        .tab-content > .tab-pane { padding: 0 !important; }
        .modulo-iframe {
          height: calc(100vh - 70px);
          height: calc(100dvh - 70px);
        }
      }
    ")),
    # La portada pide cambiar de pestaña con postMessage (ver modulo_portada.qmd)
    tags$script(HTML("
      window.addEventListener('message', function(ev) {
        if (ev.origin !== window.location.origin) return;
        var d = ev.data;
        if (!d || d.tipo !== 'visor-ir') return;
        var tab = document.querySelector('.navbar .nav-link[data-value=\"' + d.destino + '\"]');
        if (tab) { tab.click(); window.scrollTo(0, 0); }
      });
    "))
  ),

  nav_panel(
    "Inicio",
    value = "inicio",
    iframe_modulo("modulo_portada.html", "Portada del visor interactivo")
  ),

  nav_panel(
    "Indicadores ENE",
    value = "indicadores",
    iframe_modulo("modulo_ene.html", "Indicadores del mercado laboral")
  ),

  nav_panel(
    "Ocupaciones CIUO-08",
    value = "ocupaciones",
    iframe_modulo("modulo_ocupaciones.html", "Catálogo CIUO-08.CL")
  )
)

# Sin lógica de servidor: los módulos son HTML estáticos incrustados en iframes
server <- function(input, output, session) {}

shinyApp(ui, server)