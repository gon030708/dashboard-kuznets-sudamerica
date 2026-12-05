# =============================================================================
#  Dashboard: Desigualdad, Crecimiento y Pobreza en Sudamérica (1980-2025)
#  Variables: Fecha, Pais, Gini, PBI per cápita (Gdp_per / PBI_per), Pobreza, Pop
#  Autor: Trabajo final - Maestría en Economía (Data Analytics)
# -----------------------------------------------------------------------------
#  Ejecución: coloca este archivo y "data_final.xlsx" en la misma carpeta,
#  abre app.R en RStudio y pulsa "Run App".
# =============================================================================

# ---- 0. Paquetes ------------------------------------------------------------
paquetes <- c("shiny", "bslib", "plotly", "readxl", "dplyr", "tidyr", "DT")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(shiny)
library(bslib)
library(plotly)
library(readxl)
library(dplyr)
library(tidyr)
library(DT)

# ---- 1. Datos ---------------------------------------------------------------
ruta <- "data_final.xlsx"
if (!file.exists(ruta)) {
  stop("No se encontró 'data_final.xlsx'. Colócalo en la misma carpeta que app.R.")
}

datos_raw <- read_excel(ruta)

# Estandarizar nombres (el Excel trae 'Gdp_per'; se acepta también 'PBI_per')
names(datos_raw)[names(datos_raw) %in% c("Gdp_per", "GDP_per", "PBI_per")] <- "PBI_per"

# Nombres en español + códigos ISO3 para el mapa
traduccion <- tibble::tribble(
  ~Pais,        ~Pais_es,     ~iso3,
  "Argentina",  "Argentina",  "ARG",
  "Bolivia",    "Bolivia",    "BOL",
  "Brazil",     "Brasil",     "BRA",
  "Chile",      "Chile",      "CHL",
  "Colombia",   "Colombia",   "COL",
  "Ecuador",    "Ecuador",    "ECU",
  "Guyana",     "Guyana",     "GUY",
  "Paraguay",   "Paraguay",   "PRY",
  "Peru",       "Perú",       "PER",
  "Suriname",   "Surinam",    "SUR",
  "Uruguay",    "Uruguay",    "URY",
  "Venezuela",  "Venezuela",  "VEN"
)

datos <- datos_raw %>%
  mutate(Fecha = as.integer(Fecha)) %>%
  left_join(traduccion, by = "Pais") %>%
  mutate(
    Pais_es    = coalesce(Pais_es, Pais),
    Tasa_pob   = 100 * Pobreza / Pop,          # % de la población en pobreza
    Pop_millon = Pop / 1e6
  ) %>%
  arrange(Pais_es, Fecha)

anios     <- range(datos$Fecha)
anio_max  <- max(datos$Fecha)
paises    <- sort(unique(datos$Pais_es))

# Clasificación por tamaño de población (según el último año disponible)
tamano <- datos %>%
  filter(Fecha == anio_max) %>%
  transmute(
    Pais_es,
    Tamano = cut(Pop / 1e6, breaks = c(-Inf, 10, 40, Inf),
                 labels = c("Pequeño", "Mediano", "Grande"))
  )
datos <- left_join(datos, tamano, by = "Pais_es")

# Paleta de colores por país (consistente en todo el dashboard)
pal_paises <- setNames(
  c("#38bdf8", "#f472b6", "#facc15", "#34d399", "#fb923c", "#a78bfa",
    "#f87171", "#2dd4bf", "#e879f9", "#a3e635", "#60a5fa", "#fbbf24"),
  paises
)

# Metadatos de indicadores
indicadores <- c(
  "Índice de Gini"            = "Gini",
  "PBI per cápita (US$ PPA)"  = "PBI_per",
  "Tasa de pobreza (%)"       = "Tasa_pob",
  "Número de pobres"          = "Pobreza",
  "Población (millones)"      = "Pop_millon"
)
etiqueta <- function(v) names(indicadores)[indicadores == v]
escala_color <- list(   # escalas propias: valores bajos claros, altos intensos
  Gini       = list(c(0, "#a5f3fc"), c(0.5, "#a78bfa"), c(1, "#db2777")),
  PBI_per    = list(c(0, "#1d4ed8"), c(0.5, "#22d3ee"), c(1, "#a3e635")),
  Tasa_pob   = list(c(0, "#fde68a"), c(0.5, "#fb923c"), c(1, "#dc2626")),
  Pobreza    = list(c(0, "#fde68a"), c(0.5, "#fb923c"), c(1, "#dc2626")),
  Pop_millon = list(c(0, "#bbf7d0"), c(0.5, "#34d399"), c(1, "#047857"))
)

# Fuente que se muestra al pie de cada panel (edítala aquí si quieres citar la fuente original)
texto_fuente <- "Fuente: elaboración propia con base en data_final.xlsx (1980–2025)."
fuente <- function(...) card_footer(class = "nota", ..., div(class = "fuente", texto_fuente))

fmt_num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
fmt_big <- function(x) {
  ifelse(x >= 1e6, paste0(fmt_num(x / 1e6, 1), " M"),
         ifelse(x >= 1e3, paste0(fmt_num(x / 1e3, 1), " mil"), fmt_num(x)))
}

# ---- 2. Tema visual ---------------------------------------------------------
tema <- bs_theme(
  version   = 5,
  bg        = "#0b1120",
  fg        = "#e2e8f0",
  primary   = "#38bdf8",
  secondary = "#a78bfa",
  success   = "#34d399",
  info      = "#22d3ee",
  warning   = "#facc15",
  danger    = "#f87171",
  base_font    = font_collection(font_google("Poppins", local = FALSE), "sans-serif"),
  heading_font = font_collection(font_google("Poppins", local = FALSE), "sans-serif"),
  "card-bg"           = "#111a2e",
  "card-border-color" = "#1e293b"
)
#1e1b4b
css <- "
  body { background: radial-gradient(circle at 15% 0%, #04697A 0%, #0b1120 45%) fixed; }
  .navbar { background: rgba(11,17,32,.85) !important; backdrop-filter: blur(8px);
            border-bottom: 1px solid #1e293b; }
  .navbar-brand { font-weight: 700; letter-spacing: .5px; }
  .card { border-radius: 16px; box-shadow: 0 8px 30px rgba(0,0,0,.35);
          transition: transform .2s ease, box-shadow .2s ease; }
  .card:hover { transform: translateY(-2px); box-shadow: 0 12px 40px rgba(56,189,248,.15); }
  .card-header { font-weight: 600; background: transparent; border-bottom: 1px solid #1e293b; }
  .bslib-value-box { border-radius: 16px; border: none; }
  .bslib-value-box .value-box-title { font-size: .90rem; text-transform: uppercase;
                                      letter-spacing: .8px; opacity: .9; }
  .bslib-value-box .value-box-value { font-weight: 700; }
  .vb-1 { background: linear-gradient(135deg,#7c3aed,#db2777) !important; color:#fff !important; }
  .vb-2 { background: linear-gradient(135deg,#0284c7,#22d3ee) !important; color:#fff !important; }
  .vb-3 { background: linear-gradient(135deg,#dc2626,#fb923c) !important; color:#fff !important; }
  .vb-4 { background: linear-gradient(135deg,#059669,#a3e635) !important; color:#fff !important; }
  /* Panel de filtros: degradado índigo-violeta para distinguirlo del resto */
  .bslib-sidebar-layout > .sidebar, .sidebar {
    background: linear-gradient(180deg, #120011 0%, #FC0ADE 55%, #080007 100%) !important;
    border-right: 2px solid #7c3aed !important; color: #ede9fe; }
  .sidebar .control-label, .sidebar label { color: #ede9fe; }
  .sidebar hr { border-color: rgba(196,181,253,.35); }
  .sidebar .nota { color: #c4b5fd; }
  .sidebar .form-select, .sidebar .selectize-input { background: #1e1b4b !important;
    border-color: #7c3aed !important; }
  .bslib-sidebar-layout > .collapse-toggle { color: #c4b5fd; }
  .sidebar-title { font-weight: 700; color: #fde68a; }
  .irs--shiny .irs-bar { background: #38bdf8; border-color: #38bdf8; }
  .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: #38bdf8; }
  .nota { font-size: .78rem; color: #94a3b8; }
  .fuente { font-size: .72rem; color: #94a3b8; font-style: italic; margin-top: 2px; }
  .selectize-input, .selectize-dropdown { background: #111a2e !important; color: #e2e8f0 !important;
                                          border-color: #334155 !important; }
  .selectize-input .item { background: #1e293b !important; color: #e2e8f0 !important;
                           border-radius: 6px; }
  table.dataTable tbody tr { background: transparent !important; }
  .ecuacion { text-align: center; font-size: 1.05rem; padding: 10px; margin-bottom: 10px;
              border-radius: 12px; background: rgba(124,58,237,.18); border: 1px solid #4c1d95; }
  .stat-grid { display: grid; grid-template-columns: repeat(4, 1fr); gap: 10px; margin-top: 14px; }
  .stat-tile { background: #0f172a; border: 1px solid #1e293b; border-radius: 12px;
               padding: 10px; text-align: center; }
  .stat-v { font-size: 1.25rem; font-weight: 700; color: #38bdf8; }
  .stat-t { font-size: .75rem; color: #94a3b8; text-transform: uppercase; letter-spacing: .5px; }
  .tabla-coef table.dataTable td, .tabla-coef table.dataTable th { font-size: .85rem; }
  .tabla-coef table.dataTable th { white-space: nowrap; }
  .interp h5 { color: #38bdf8; font-weight: 700; margin-top: 8px; }
  .interp li { margin-bottom: 8px; line-height: 1.5; }
  .def { height: 100%; padding: 20px 22px; border-radius: 16px; background: #0f172a;
         border-left: 5px solid; line-height: 1.6; }
  .def h4 { font-weight: 700; margin-bottom: 12px; }
  .def-1 { border-color: #db2777; } .def-1 h4 { color: #f472b6; }
  .def-2 { border-color: #22d3ee; } .def-2 h4 { color: #22d3ee; }
  .def-3 { border-color: #fb923c; } .def-3 h4 { color: #fb923c; }
  .def-4 { border-color: #a3e635; } .def-4 h4 { color: #a3e635; }
  @media (max-width: 900px) { .stat-grid { grid-template-columns: repeat(2, 1fr); } }
  table.dataTable td, table.dataTable th, .dataTables_info, .dataTables_filter label,
  .dataTables_paginate .paginate_button { color: #e2e8f0 !important; }
  table.dataTable tbody tr:hover td { background: rgba(56,189,248,.12) !important; }
  .dataTables_paginate .paginate_button.current { background: #38bdf8 !important;
                                                  color: #0b1120 !important; border: none !important; }
  .dataTables_filter input, table.dataTable thead input { background: #0f172a !important;
                                    color: #e2e8f0 !important; border: 1px solid #334155 !important; }
"

# Estilo común para gráficos plotly
estilo_plotly <- function(p, leyenda = TRUE) {
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font   = list(color = "#e2e8f0", family = "Poppins"),
      xaxis  = list(gridcolor = "#1e293b", zerolinecolor = "#334155"),
      yaxis  = list(gridcolor = "#1e293b", zerolinecolor = "#334155"),
      legend = list(orientation = "h", y = -0.18, bgcolor = "rgba(0,0,0,0)"),
      showlegend = leyenda,
      hoverlabel = list(bgcolor = "#0f172a", bordercolor = "#38bdf8",
                        font = list(color = "#e2e8f0"))
    ) %>%
    config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# Mini gráfico (sparkline) para las tarjetas KPI
sparkline <- function(df, y) {
  plot_ly(df, x = ~Fecha, y = y, type = "scatter", mode = "lines",
          fill = "tozeroy", line = list(color = "rgba(255,255,255,.9)", width = 2),
          fillcolor = "rgba(255,255,255,.18)", hoverinfo = "none") %>%
    layout(xaxis = list(visible = FALSE, fixedrange = TRUE),
           yaxis = list(visible = FALSE, fixedrange = TRUE),
           margin = list(t = 0, r = 0, l = 0, b = 0),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           showlegend = FALSE) %>%
    config(displayModeBar = FALSE)
}

# ---- 3. Interfaz (UI) -------------------------------------------------------
filtros <- sidebar(
  width = 400,
  title = span(class = "sidebar-title", "⚙ Filtros"),
  selectInput("pais", "🌎 País",
              choices = c("Todos los países" = "Todos", paises),
              selected = "Todos"),
  sliderInput("anios", "📅 Rango de años", min = anios[1], max = anios[2],
              value = anios, step = 1, sep = ""),
  selectInput("indicador", "📊 Indicador principal", choices = indicadores,
              selected = "Gini"),
  hr(),
  p(class = "nota",
    "El año de referencia para el mapa, KPIs y ranking es el último año del rango.",
    "La tasa de pobreza = [Pobreza / Población] × 100.\n
    El índice de Gini va de rango 0 a 100")
)

ui <- page_navbar(
  title = tags$span("📈 Sudamérica: Desigualdad, ingreso y pobreza: evidencia de la curva de Kuznets"),
  theme = tema,
  fillable = TRUE,
  sidebar = filtros,
  header = tags$head(tags$style(HTML(css))),

  # --- Pestaña 3.1: Panorama ---------------------------------------------------
  nav_panel(
    title ="Panorama",
    layout_columns(
      fill = FALSE,
      col_widths = c(3, 3, 3, 3),
      value_box(title = "Gini promedio 2025", value = textOutput("kpi_gini"),
                showcase = plotlyOutput("spark_gini"), showcase_layout = "bottom",
                p(textOutput("kpi_gini_d", inline = TRUE)), class = "vb-1"),
      value_box(title = "PBI per cápita promedio 2025 (Dólar estadounidense)", value = textOutput("kpi_pbi"),
                showcase = plotlyOutput("spark_pbi"), showcase_layout = "bottom",
                p(textOutput("kpi_pbi_d", inline = TRUE)), class = "vb-2"),
      value_box(title = "Tasa de pobreza 2025", value = textOutput("kpi_pob"),
                showcase = plotlyOutput("spark_pob"), showcase_layout = "bottom",
                p(textOutput("kpi_pob_d", inline = TRUE)), class = "vb-3"),
      value_box(title = "Población total 2025", value = textOutput("kpi_pop"),
                showcase = plotlyOutput("spark_pop"), showcase_layout = "bottom",
                p(textOutput("kpi_pop_d", inline = TRUE)), class = "vb-4")
    ),
    div(class = "fuente", style = "margin: -6px 0 4px 4px;", texto_fuente),
    layout_columns(
      col_widths = c(5, 7),
      card(full_screen = TRUE,
           card_header(textOutput("titulo_mapa")),
           plotlyOutput("mapa", height = "100%"), fuente()),
      card(full_screen = TRUE,
           card_header(textOutput("titulo_evol")),
           plotlyOutput("evolucion", height = "100%"), fuente())
    )
  ),

  # --- Pestaña 3.2: Relaciones -------------------------------------------------
  nav_panel(
    "Relaciones", fillable = FALSE,
    card(full_screen = TRUE, min_height = 560,
         card_header("🫧 Gini vs PBI per cápita (tamaño = población) — pulsa ▶ Play para animar"),
         plotlyOutput("burbujas", height = "100%"), fuente()),
    layout_columns(
      col_widths = c(4, 4, 4), min_height = 460,
      card(full_screen = TRUE,
           card_header("📐 Curva de Kuznets: Gini vs ln(PBI pc)"),
           plotlyOutput("kuznets", height = "100%"),
           fuente(textOutput("kuznets_txt"))),
      card(full_screen = TRUE,
           card_header("💸 Pobreza (%) vs PBI per cápita"),
           plotlyOutput("pob_pbi", height = "100%"), fuente()),
      card(full_screen = TRUE,
           card_header("🔗 Matriz de correlaciones"),
           plotlyOutput("correl", height = "100%"), fuente())
    )
  ),

  # --- Pestaña 3.3: Ranking y comparación --------------------------------------
  nav_panel(
    "Ranking", fillable = FALSE,
    layout_columns(
      col_widths = c(5, 7), fill = FALSE,
      card(full_screen = TRUE, height = 500,
           card_header(textOutput("titulo_rank")),
           plotlyOutput("ranking", height = "100%"), fuente()),
      card(full_screen = TRUE, height = 500,
           card_header(textOutput("titulo_heat")),
           plotlyOutput("heatmap", height = "100%"), fuente())
    ),
    card(full_screen = TRUE, height = 460, fill = FALSE,
         card_header(textOutput("titulo_cambio")),
         plotlyOutput("cambio", height = "100%"), fuente())
  ),

  # --- Pestaña 3.4: Modelo econométrico ---------------------------------------
  nav_panel(
    "Modelo", fillable = FALSE,
    
    card(full_screen = TRUE, min_height = 480,
         card_header("📉 Dispersión: Índice de Gini vs PBI per cápita (color y tamaño = población) con recta de regresión"),
         plotlyOutput("disp_modelo", height = "100%"),
         fuente(textOutput("disp_txt"))),
    
    layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      card(full_screen = TRUE, fill = FALSE,
           card_header("🧮 Regresión lineal múltiple (MCO)"),
           div(class = "ecuacion",
               HTML("Gini<sub>it</sub> = β<sub>0</sub> + β<sub>1</sub>·ln(PBIpc)<sub>it</sub>",
                    " + β<sub>2</sub>·ln(PBIpc)<sup>2</sup><sub>it</sub>",
                    " + β<sub>3</sub>·ln(Pobreza)<sub>it</sub> + ε<sub>it</sub>")),
           div(class = "tabla-coef", DTOutput("tabla_coef", fill = FALSE)),
           uiOutput("stats_modelo"),
           p(class = "nota mt-2",
             "Significancia: *** p < 0.01, ** p < 0.05, * p < 0.10.",
             "Pobreza = número de pobres. Estimado con los datos filtrados (país y años)."),
           fuente()),
      card(full_screen = TRUE, fill = FALSE,
           card_header("💡 Interpretación de coeficientes y estadísticos"),
           uiOutput("interpretacion"), fuente())
    )),

  # --- Pestaña 3.5: Variables -------------------------------------------------
  nav_panel(
    "Variables", fillable = FALSE,
    card(fill = FALSE,
      card_header("📚 Definición de variables"),
      div(class = "row g-3",
        div(class = "col-lg-6", div(class = "def def-1",
          h4("⚖️ Índice o coeficiente de Gini"),
          p("Es la medida económica más utilizada para calcular la desigualdad en la",
            "distribución de los ingresos o el gasto dentro de una población."),
          p("El coeficiente va de 0 a 1 (o de 0 a 100 cuando se expresa como índice porcentual):"),
          tags$ul(
            tags$li(tags$b("0 (Igualdad perfecta): "), "todas las personas u hogares reciben",
                    "exactamente el mismo ingreso o realizan el mismo gasto."),
            tags$li(tags$b("1 o 100 (Desigualdad máxima): "), "una sola persona concentra la",
                    "totalidad de los ingresos o de la riqueza del país."),
            tags$li(tags$b("Lectura práctica: "), "mientras más cerca esté de 0, más equitativa",
                    "es la sociedad; mientras más se acerque a 100, mayor es la brecha entre",
                    "ricos y pobres.")))),
        div(class = "col-lg-6", div(class = "def def-2",
          h4("💰 PBI per cápita"),
          p("El PBI per cápita es el Producto Bruto Interno de un país o región dividido entre su",
            "población total. Representa el valor promedio de la producción económica por habitante y se",
            "utiliza como un indicador aproximado del nivel de bienestar material medio de una población."),
          p("Cálculo matemático:"),
          HTML("PBI<sub>per</sub> = PBI/Población"),
          tags$ul(
            tags$li(tags$b("PBI per: "), "PBI per cápita"),
            tags$li(tags$b("PBI: "), "Producto Bruto Interno total"),
            tags$li(tags$b("Población: "), "Número total de habitantes")))),
        div(class = "col-lg-6", div(class = "def def-3",
          h4("🏚️ Tasa de pobreza"),
          p("Es el porcentaje de la población de un país o región cuyo nivel de ingresos o",
            "gasto es inferior al mínimo necesario (conocido como línea de pobreza) para",
            "cubrir sus necesidades básicas de alimentación, vivienda, salud, educación y",
            "vestido."),
          p("Cálculo matemático: "),
          p("TP = [P/N]x100"),
          tags$ul(
            tags$li(tags$b("TP: "), "Tasa de pobreza, expresada en porcentaje."),
            tags$li(tags$b("P: "), "Número de personas en condición de pobreza."),
            tags$li(tags$b("N: "), "Población total.")))),
        div(class = "col-lg-6", div(class = "def def-4",
          h4("📐 Curva de Kuznets"),
          p("Es una teoría económica que plantea que la desigualdad de ingresos primero",
            "aumenta y luego disminuye a medida que un país se desarrolla económicamente,",
            "dibujando una forma de \"U\" invertida."),
          p("Formulada por el economista Simon Kuznets en 1955, esta hipótesis relaciona el",
            "crecimiento del ingreso per cápita (eje horizontal) con el nivel de",
            "desigualdad, medido habitualmente por el índice de Gini (eje vertical).")))
      ),
      card_footer(class = "nota", div(class = "fuente",
        "Fuente: elaboración propia con base en Kuznets (1955) y definiciones estándar de indicadores económicos."))
    )
  ),

  # --- Pestaña 3.5: Datos ------------------------------------------------------
  nav_panel(
    "Datos",
    card(full_screen = TRUE,
         card_header(div(class = "d-flex justify-content-between align-items-center",
                         span("🗂 Datos filtrados"),
                         downloadButton("descargar", "Descargar CSV",
                                        class = "btn-sm btn-info"))),
         DTOutput("tabla"), fuente())
  ),

  nav_spacer(),
  nav_item(tags$span(class = "nota", "Fuente: data_final.xlsx"))
)


# ---- 4. Servidor ------------------------------------------------------------
server <- function(input, output, session) {

  # Países elegidos en la lista desplegable
  paises_sel <- reactive(if (input$pais == "Todos") paises else input$pais)

  # Datos filtrados
  df <- reactive({
    out <- datos %>%
      filter(Pais_es %in% paises_sel(),
             Fecha >= input$anios[1], Fecha <= input$anios[2])
    validate(need(nrow(out) > 0, "No hay datos con esa combinación de filtros."))
    out
  })

  anio_ref <- reactive(input$anios[2])
  anio_ini <- reactive(input$anios[1])
  ind      <- reactive(input$indicador)

  # Agregado regional por año (tasa de pobreza y PBI ponderados por población)
  agregado <- reactive({
    df() %>%
      group_by(Fecha) %>%
      summarise(Gini     = mean(Gini),
                PBI_per  = weighted.mean(PBI_per, Pop),
                Tasa_pob = 100 * sum(Pobreza) / sum(Pop),
                Pop      = sum(Pop), .groups = "drop")
  })

  kpi <- function(var, anio) agregado() %>% filter(Fecha == anio) %>% pull(var)
  variacion <- function(var, unidad = "", d = 1, pct = FALSE) {
    a <- kpi(var, anio_ini()); b <- kpi(var, anio_ref())
    cambio <- if (pct) 100 * (b / a - 1) else b - a
    flecha <- ifelse(cambio >= 0, "▲", "▼")
    paste0(flecha, " ", fmt_num(abs(cambio), d), unidad, " vs ", anio_ini())
  }

  # KPIs
  output$kpi_gini   <- renderText(fmt_num(kpi("Gini", anio_ref()), 1))
  output$kpi_gini_d <- renderText(variacion("Gini", " pts"))
  output$kpi_pbi    <- renderText(paste0("$", fmt_num(kpi("PBI_per", anio_ref()))))
  output$kpi_pbi_d  <- renderText(variacion("PBI_per", "%", pct = TRUE))
  output$kpi_pob    <- renderText(paste0(fmt_num(kpi("Tasa_pob", anio_ref()), 1), "%"))
  output$kpi_pob_d  <- renderText(variacion("Tasa_pob", " pp"))
  output$kpi_pop    <- renderText(fmt_big(kpi("Pop", anio_ref())))
  output$kpi_pop_d  <- renderText(variacion("Pop", "%", pct = TRUE))

  output$spark_gini <- renderPlotly(sparkline(agregado(), ~Gini))
  output$spark_pbi  <- renderPlotly(sparkline(agregado(), ~PBI_per))
  output$spark_pob  <- renderPlotly(sparkline(agregado(), ~Tasa_pob))
  output$spark_pop  <- renderPlotly(sparkline(agregado(), ~Pop))

  # Mapa coroplético
  output$titulo_mapa <- renderText(paste0("🗺 ", etiqueta(ind()), " — ", anio_ref()))
  output$mapa <- renderPlotly({
    d <- df() %>% filter(Fecha == anio_ref())
    d$valor <- d[[ind()]]
    plot_ly(d, type = "choropleth", locations = ~iso3, z = ~valor,
            text = ~paste0("<b>", Pais_es, "</b><br>", etiqueta(ind()), ": ",
                           fmt_num(valor, 1), "<br>Gini: ", fmt_num(Gini, 1),
                           "<br>PBI pc: $", fmt_num(PBI_per),
                           "<br>Pobreza: ", fmt_num(Tasa_pob, 1), "%"),
            hoverinfo = "text", colorscale = escala_color[[ind()]],
            marker = list(line = list(color = "#0b1120", width = 0.8)),
            colorbar = list(title = "", thickness = 12, len = 0.8)) %>%
      layout(geo = list(scope = "south america", projection = list(type = "mercator"),
                        bgcolor = "rgba(0,0,0,0)", showframe = FALSE,
                        showcoastlines = FALSE, landcolor = "#1e293b",
                        showland = TRUE, countrycolor = "#334155",
                        lataxis = list(range = c(-56, 14)),
                        lonaxis = list(range = c(-83, -33))),
             margin = list(t = 0, b = 0, l = 0, r = 0)) %>%
      estilo_plotly(leyenda = FALSE)
  })

  # Evolución temporal
  output$titulo_evol <- renderText(paste0("📈 Evolución de ", etiqueta(ind()),
                                          " (", anio_ini(), "–", anio_ref(), ")"))
  output$evolucion <- renderPlotly({
    d <- df(); d$valor <- d[[ind()]]
    plot_ly(d, x = ~Fecha, y = ~valor, color = ~Pais_es, colors = pal_paises,
            type = "scatter", mode = "lines+markers",
            marker = list(size = 4), line = list(width = 2.5),
            text = ~paste0("<b>", Pais_es, "</b> (", Fecha, ")<br>",
                           etiqueta(ind()), ": ", fmt_num(valor, 1)),
            hoverinfo = "text") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = etiqueta(ind())),
             hovermode = "closest") %>%
      estilo_plotly()
  })

  # Burbujas animadas (estilo Gapminder)
  output$burbujas <- renderPlotly({
    d <- df()
    plot_ly(d, x = ~PBI_per, y = ~Gini, size = ~Pop, color = ~Pais_es,
            colors = pal_paises, frame = ~Fecha, ids = ~Pais_es,
            type = "scatter", mode = "markers", sizes = c(12, 70),
            marker = list(opacity = 0.8, line = list(width = 1, color = "#fff")),
            text = ~paste0("<b>", Pais_es, "</b> (", Fecha, ")<br>Gini: ",
                           fmt_num(Gini, 1), "<br>PBI pc: $", fmt_num(PBI_per),
                           "<br>Pobreza: ", fmt_num(Tasa_pob, 1), "%<br>Población: ",
                           fmt_num(Pop_millon, 1), " M"),
            hoverinfo = "text") %>%
      layout(xaxis = list(title = "PBI per cápita (escala log)", type = "log"),
             yaxis = list(title = "Índice de Gini")) %>%
      animation_opts(frame = 400, transition = 300, redraw = FALSE) %>%
      animation_slider(currentvalue = list(prefix = "Año: ",
                                           font = list(color = "#38bdf8", size = 16))) %>%
      animation_button(label = "▶ Play") %>%
      estilo_plotly() %>%
      layout(legend = list(orientation = "v", x = 1.02, y = 1))
  })

  # Curva de Kuznets (ajuste cuadrático)
  modelo_k <- reactive({
    d <- df() %>% mutate(lpbi = log(PBI_per))
    lm(Gini ~ lpbi + I(lpbi^2), data = d)
  })
  output$kuznets <- renderPlotly({
    d <- df() %>% mutate(lpbi = log(PBI_per))
    m <- modelo_k()
    grid <- tibble(lpbi = seq(min(d$lpbi), max(d$lpbi), length.out = 100))
    grid$fit <- predict(m, grid)
    plot_ly() %>%
      add_markers(data = d, x = ~lpbi, y = ~Gini, color = ~Pais_es,
                  colors = pal_paises, marker = list(size = 6, opacity = 0.6),
                  text = ~paste0(Pais_es, " (", Fecha, ")"), hoverinfo = "text+y") %>%
      add_lines(data = grid, x = ~lpbi, y = ~fit, name = "Ajuste cuadrático",
                line = list(color = "#facc15", width = 4), inherit = FALSE) %>%
      layout(xaxis = list(title = "log(PBI per cápita)"),
             yaxis = list(title = "Gini")) %>%
      estilo_plotly(leyenda = FALSE)
  })
  output$kuznets_txt <- renderText({
    co <- coef(modelo_k()); r2 <- summary(modelo_k())$r.squared
    forma <- if (co[3] < 0) "U invertida (consistente con Kuznets)" else "U (no consistente con Kuznets)"
    paste0("Gini = ", fmt_num(co[1], 1), " + ", fmt_num(co[2], 2), "·ln(PBI) ",
           ifelse(co[3] < 0, "− ", "+ "), fmt_num(abs(co[3]), 2), "·ln(PBI)²  |  R² = ",
           fmt_num(r2, 2), "  |  Forma: ", forma)
  })

  # Pobreza vs PBI
  output$pob_pbi <- renderPlotly({
    d <- df()
    plot_ly(d, x = ~PBI_per, y = ~Tasa_pob, color = ~Pais_es, colors = pal_paises,
            type = "scatter", mode = "markers",
            marker = list(size = 7, opacity = 0.7),
            text = ~paste0("<b>", Pais_es, "</b> (", Fecha, ")<br>Pobreza: ",
                           fmt_num(Tasa_pob, 1), "%<br>PBI pc: $", fmt_num(PBI_per)),
            hoverinfo = "text") %>%
      layout(xaxis = list(title = "PBI per cápita (escala log)", type = "log"),
             yaxis = list(title = "Tasa de pobreza (%)")) %>%
      estilo_plotly(leyenda = FALSE)
  })

  # Matriz de correlaciones
  output$correl <- renderPlotly({
    d <- df() %>% select(Gini, PBI_per, Tasa_pob, Pobreza, Pop)
    cm <- round(cor(d, use = "pairwise.complete.obs"), 2)
    nombres <- c("Gini", "PBI pc", "Pobreza %", "N° pobres", "Población")
    plot_ly(x = nombres, y = nombres, z = cm, type = "heatmap",
            colorscale = list(c(0, "#f87171"), c(0.5, "#0f172a"), c(1, "#38bdf8")),
            zmin = -1, zmax = 1, text = cm, texttemplate = "%{text}",
            hovertemplate = "%{x} vs %{y}: %{z}<extra></extra>") %>%
      layout(yaxis = list(autorange = "reversed")) %>%
      estilo_plotly(leyenda = FALSE)
  })

  # Ranking
  output$titulo_rank <- renderText(paste0("🏆 Ranking de ", etiqueta(ind()), " — ", anio_ref()))
  output$ranking <- renderPlotly({
    d <- df() %>% filter(Fecha == anio_ref())
    d$valor <- d[[ind()]]
    d <- d %>% arrange(valor) %>% mutate(Pais_es = factor(Pais_es, levels = Pais_es))
    plot_ly(d, x = ~valor, y = ~Pais_es, type = "bar", orientation = "h",
            marker = list(color = ~valor, colorscale = escala_color[[ind()]],
                          line = list(color = "#0b1120", width = 1)),
            text = ~fmt_num(valor, 1), textposition = "outside", cliponaxis = FALSE,
            hovertemplate = "%{y}: %{x:,.1f}<extra></extra>") %>%
      layout(xaxis = list(title = etiqueta(ind()), range = c(0, max(d$valor) * 1.15)),
             yaxis = list(title = "")) %>%
      estilo_plotly(leyenda = FALSE)
  })

  # Heatmap país × año
  output$titulo_heat <- renderText(paste0("🔥 Mapa de calor: ", etiqueta(ind()), " por país y año"))
  output$heatmap <- renderPlotly({
    d <- df(); d$valor <- d[[ind()]]
    m <- d %>% select(Pais_es, Fecha, valor) %>%
      pivot_wider(names_from = Fecha, values_from = valor) %>%
      arrange(desc(Pais_es))
    z <- as.matrix(m[, -1])
    plot_ly(x = as.integer(colnames(z)), y = m$Pais_es, z = z, type = "heatmap",
            colorscale = escala_color[[ind()]],
            hovertemplate = "%{y} (%{x}): %{z:,.1f}<extra></extra>",
            colorbar = list(thickness = 12)) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "")) %>%
      estilo_plotly(leyenda = FALSE)
  })

  # Cambio entre año inicial y final (gráfico de pesas / dumbbell)
  output$titulo_cambio <- renderText(paste0("↔ Cambio en ", etiqueta(ind()), ": ",
                                            anio_ini(), " vs ", anio_ref()))
  output$cambio <- renderPlotly({
    d <- df() %>% filter(Fecha %in% c(anio_ini(), anio_ref()))
    d$valor <- d[[ind()]]
    w <- d %>% select(Pais_es, Fecha, valor) %>%
      mutate(Fecha = ifelse(Fecha == anio_ini(), "ini", "fin")) %>%
      pivot_wider(names_from = Fecha, values_from = valor) %>%
      arrange(fin) %>% mutate(Pais_es = factor(Pais_es, levels = Pais_es))
    validate(need(all(c("ini", "fin") %in% names(w)), "Elige un rango de al menos 2 años."))
    plot_ly(w) %>%
      add_segments(x = ~ini, xend = ~fin, y = ~Pais_es, yend = ~Pais_es,
                   line = list(color = "#475569", width = 4), showlegend = FALSE,
                   hoverinfo = "none") %>%
      add_markers(x = ~ini, y = ~Pais_es, name = as.character(anio_ini()),
                  marker = list(color = "#a78bfa", size = 13),
                  hovertemplate = "%{y}: %{x:,.1f}<extra></extra>") %>%
      add_markers(x = ~fin, y = ~Pais_es, name = as.character(anio_ref()),
                  marker = list(color = "#38bdf8", size = 13),
                  hovertemplate = "%{y}: %{x:,.1f}<extra></extra>") %>%
      layout(xaxis = list(title = etiqueta(ind())), yaxis = list(title = "")) %>%
      estilo_plotly()
  })

  # ---------------- Modelo econométrico ----------------
  # Gini = b0 + b1 ln(PBIpc) + b2 ln(PBIpc)^2 + b3 ln(Pobreza) + e
  datos_modelo <- reactive({
    d <- df() %>%
      filter(PBI_per > 0, Pobreza > 0) %>%
      mutate(ln_pbi = log(PBI_per), ln_pbi2 = ln_pbi^2, ln_pob = log(Pobreza))
    validate(need(nrow(d) >= 10, "Se necesitan al menos 10 observaciones para estimar el modelo."))
    d
  })
  modelo <- reactive(lm(Gini ~ ln_pbi + ln_pbi2 + ln_pob, data = datos_modelo()))

  estrellas <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
  fmt_p <- function(p) ifelse(p < 0.0001, "< 0.0001", formatC(p, format = "f", digits = 4))

  output$tabla_coef <- renderDT({
    s  <- summary(modelo())$coefficients
    ic <- confint(modelo())
    tab <- data.frame(
      Variable      = c("Intercepto (β0)", "ln(PBI pc) (β1)", "ln(PBI pc)² (β2)", "ln(Pobreza) (β3)"),
      Coeficiente   = round(s[, 1], 3),
      `Error est.`  = round(s[, 2], 3),
      `t-stat`      = round(s[, 3], 3),
      `Prob.`       = fmt_p(s[, 4]),
      Sig.          = estrellas(s[, 4]),
      `IC 95%`      = paste0("[", formatC(ic[, 1], format = "f", digits = 2), "; ",
                           formatC(ic[, 2], format = "f", digits = 2), "]"),
      check.names = FALSE
    )
    datatable(tab, rownames = FALSE, class = "compact",
              options = list(dom = "t", ordering = FALSE, scrollX = TRUE,
                             columnDefs = list(list(className = "dt-right", targets = 1:6))))
  })

  output$stats_modelo <- renderUI({
    m <- modelo(); s <- summary(m); f <- s$fstatistic
    pf <- pf(f[1], f[2], f[3], lower.tail = FALSE)
    tile <- function(t, v) div(class = "stat-tile", div(class = "stat-v", v), div(class = "stat-t", t))
    div(class = "stat-grid",
        tile("R²", fmt_num(s$r.squared, 4)),
        tile("R² ajustado", fmt_num(s$adj.r.squared, 4)),
        tile(paste0("Estadístico F (", f[2], ", ", f[3], ")"), fmt_num(f[1], 2)),
        tile("Prob. (F)", fmt_p(pf)),
        tile("Observaciones", fmt_num(nobs(m))),
        tile("Error est. residual", fmt_num(s$sigma, 3)),
        tile("AIC", fmt_num(AIC(m), 1)),
        tile("BIC", fmt_num(BIC(m), 1)))
  })

  output$interpretacion <- renderUI({
    m <- modelo(); s <- summary(m); co <- s$coefficients; d <- datos_modelo()
    b <- co[, 1]; p <- co[, 4]
    sig_txt <- function(pv) if (pv < 0.01) "estadísticamente significativo al 1%" else
      if (pv < 0.05) "estadísticamente significativo al 5%" else
      if (pv < 0.10) "estadísticamente significativo al 10%" else
      "no es estadísticamente significativo (p > 0.10)"
    f  <- s$fstatistic; pf <- pf(f[1], f[2], f[3], lower.tail = FALSE)
    n2 <- function(x, d = 3) formatC(x, format = "f", digits = d)

    # Forma de la relación PBI–Gini y punto de inflexión
    forma <- if (b[3] < 0 && b[2] > 0) {
      tp <- exp(-b[2] / (2 * b[3]))
      dentro <- tp >= min(d$PBI_per) && tp <= max(d$PBI_per)
      tagList(
        "β1 > 0 y β2 < 0: la relación tiene forma de ", tags$b("U invertida"),
        ", consistente con la hipótesis de Kuznets. La desigualdad alcanza su máximo cuando el PBI per cápita es de ",
        tags$b(paste0("US$ ", fmt_num(tp))), " (punto de inflexión = exp(−β1 / 2β2)), ",
        if (dentro) "valor que está dentro del rango observado de la muestra." else
          "valor que está fuera del rango observado, por lo que la curva completa no se aprecia en los datos.")
    } else if (b[3] > 0 && b[2] < 0) {
      tagList("β1 < 0 y β2 > 0: la relación tiene forma de ", tags$b("U"),
              ", lo que ", tags$b("no respalda"), " la hipótesis de Kuznets en esta muestra: ",
              "la desigualdad primero cae y luego sube con el ingreso.")
    } else {
      tagList("β1 y β2 tienen el mismo signo, por lo que la relación es monótona en el rango de datos ",
              "y no se observa la forma de U invertida de Kuznets.")
    }
    ln_media <- mean(d$ln_pbi)
    efecto_marg <- b[2] + 2 * b[3] * ln_media

    tagList(
      div(class = "interp",
        h5("🔹 Coeficientes"),
        tags$ul(
          tags$li(tags$b(paste0("Intercepto (β0 = ", n2(b[1]), "): ")),
                  "valor teórico del Gini cuando todas las X son cero. No tiene interpretación ",
                  "económica directa; solo ajusta el nivel de la ecuación."),
          tags$li(tags$b(paste0("ln(PBI pc) (β1 = ", n2(b[2]), ") y ln(PBI pc)² (β2 = ", n2(b[3]), "): ")),
                  "deben leerse juntos. ", forma,
                  paste0(" β1 ", sig_txt(p[2]), "; β2 ", sig_txt(p[3]), ".")),
          tags$li(tags$b("Efecto marginal del ingreso: "),
                  "∂Gini/∂ln(PBI) = β1 + 2β2·ln(PBI). Evaluado en la media de la muestra (PBI ≈ US$ ",
                  fmt_num(exp(ln_media)), "), un aumento de 1% en el PBI per cápita cambia el Gini en ",
                  tags$b(n2(efecto_marg / 100, 4)), " puntos."),
          tags$li(tags$b(paste0("ln(Pobreza) (β3 = ", n2(b[4]), "): ")),
                  "manteniendo constante el ingreso, un aumento de 1% en el número de pobres se asocia con un ",
                  if (b[4] >= 0) "aumento" else "descenso", " de ", tags$b(n2(abs(b[4]) / 100, 4)),
                  " puntos en el Gini (un 10% más de pobres: ", n2(abs(b[4]) * log(1.1), 3), " puntos). ",
                  paste0("El coeficiente ", sig_txt(p[4]), "."))
        ),
        h5("🔹 Estadísticos"),
        tags$ul(
          tags$li(tags$b("t-statistic y Prob.: "),
                  "el t contrasta H0: β = 0. Si la probabilidad (p-valor) es menor que 0.05 se rechaza H0 ",
                  "y la variable es significativa al 5%."),
          tags$li(tags$b(paste0("R² = ", n2(s$r.squared), ": ")),
                  paste0("el modelo explica el ", n2(100 * s$r.squared, 1), "% de la variación del índice de Gini. El"),
                  tags$b(paste0("R² ajustado (", n2(s$adj.r.squared), ")")),
                  " corrige por el número de regresores."),
          tags$li(tags$b(paste0("Estadístico F = ", n2(f[1], 2), " (Prob. = ", fmt_p(pf), "): ")),
                  if (pf < 0.05) "se rechaza que todos los coeficientes sean cero a la vez; las variables son conjuntamente significativas." else
                    "no se rechaza que todos los coeficientes sean cero; el modelo no es conjuntamente significativo."),
          tags$li(tags$b(paste0("Error estándar residual = ", n2(s$sigma), ": ")),
                  "desviación típica del error de predicción, en puntos de Gini."),
          tags$li(tags$b("AIC / BIC: "), "útiles para comparar especificaciones; menor es mejor.")
        ),
        h5("🔹 Precauciones"),
        p(class = "nota",
          "Es una regresión MCO agrupada (pooled) con datos de panel: no controla efectos fijos por país ",
          "ni autocorrelación, y ln(PBI) y ln(PBI)² están muy correlacionadas por construcción. ",
          "Los resultados describen asociaciones, no causalidad.")
      )
    )
  })

  output$disp_modelo <- renderPlotly({
    d <- df()
    m <- lm(Gini ~ PBI_per, data = d)
    grid <- tibble(PBI_per = seq(min(d$PBI_per), max(d$PBI_per), length.out = 100))
    pr <- predict(m, grid, interval = "confidence")
    grid$fit <- pr[, "fit"]; grid$lwr <- pr[, "lwr"]; grid$upr <- pr[, "upr"]
    plot_ly() %>%
      add_ribbons(data = grid, x = ~PBI_per, ymin = ~lwr, ymax = ~upr,
                  fillcolor = "rgba(250,204,21,.18)", line = list(width = 0),
                  name = "IC 95%", hoverinfo = "none") %>%
      # Color y tamaño de cada punto en función de la población (millones)
      add_markers(data = d, x = ~PBI_per, y = ~Gini, name = "Países (color y tamaño = población)",
                  marker = list(
                    size = ~Pop_millon, sizemode = "area", sizemin = 4,
                    sizeref = 2 * max(d$Pop_millon) / (45^2),
                    color = ~Pop_millon, colorscale = "Viridis", showscale = TRUE,
                    colorbar = list(title = list(text = "Población<br>(millones)"), thickness = 12, len = 0.7, y = 0.4),
                    opacity = 0.75, line = list(width = .5, color = "#fff")),
                  text = ~paste0("<b>", Pais_es, "</b> (", Fecha, ")<br>Gini: ", fmt_num(Gini, 1),
                                 "<br>PBI pc: $", fmt_num(PBI_per),
                                 "<br>Población: ", fmt_num(Pop_millon, 1), " M"),
                  hoverinfo = "text") %>%
      add_lines(data = grid, x = ~PBI_per, y = ~fit, name = "Recta de regresión",
                line = list(color = "#facc15", width = 4)) %>%
      layout(xaxis = list(title = "PBI per cápita (US$)"),
             yaxis = list(title = "Índice de Gini")) %>%
      estilo_plotly() %>%
      layout(legend = list(orientation = "h", x = 0, y = 1.08))
  })
  output$disp_txt <- renderText({
    m <- lm(Gini ~ PBI_per, data = df()); s <- summary(m)$coefficients
    paste0("Recta: Gini = ", fmt_num(s[1, 1], 2), ifelse(s[2, 1] >= 0, " + ", " − "),
           formatC(abs(s[2, 1]), format = "f", digits = 5), "·PBIpc   |   Por cada US$ 1,000 más de PBI per cápita el Gini ",
           ifelse(s[2, 1] >= 0, "sube ", "baja "), fmt_num(abs(s[2, 1]) * 1000, 3),
           " puntos   |   p-valor = ", fmt_p(s[2, 4]),
           "   |   R² = ", fmt_num(summary(m)$r.squared, 3))
  })

  # Tabla de datos
  tabla_df <- reactive({
    df() %>%
      transmute(`Año` = Fecha, `País` = Pais_es, `Tamaño` = Tamano,
                Gini = round(Gini, 2), `PBI per cápita` = round(PBI_per, 0),
                `N° pobres` = Pobreza, `Tasa pobreza (%)` = round(Tasa_pob, 2),
                `Población` = Pop)
  })
  output$tabla <- renderDT({
    datatable(tabla_df(), rownames = FALSE, filter = "top",
              options = list(pageLength = 15, scrollX = TRUE, dom = "frtip"),
              style = "default", class = "compact hover") %>%
      formatRound(c("PBI per cápita", "N° pobres", "Población"), digits = 0, mark = ",")
  })
  output$descargar <- downloadHandler(
    filename = function() paste0("datos_filtrados_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(tabla_df(), file, row.names = FALSE,
                                        fileEncoding = "UTF-8")
  )
}

# ---- 5. AppShiny ------------------------------------------------------------
shinyApp(ui, server)
