library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)
library(gbm)

# -----------------------------------------------------------------------------
# Carga de datos pre-procesados desde Colab
# -----------------------------------------------------------------------------
DATA_PATHS <- c("data/dashboard_data.rds", "dashboard_data.rds")
data_path <- DATA_PATHS[file.exists(DATA_PATHS)][1]
datos <- if (!is.na(data_path)) readRDS(data_path) else NULL

fmt_num <- function(x, digits = 1) {
  formatC(x, format = "f", digits = digits, big.mark = ".", decimal.mark = ",")
}

fmt_int <- function(x) {
  formatC(round(x), format = "d", big.mark = ".")
}

# -----------------------------------------------------------------------------
# Tema oscuro ejecutivo (estilo Streamlit Dark + UGR Grupo 17)
# -----------------------------------------------------------------------------
tema_app <- bs_theme(
  version = 5,
  bg = "#0B1220",
  fg = "#E2E8F0",
  primary = "#06B6D4",
  secondary = "#10B981",
  success = "#10B981",
  info = "#38BDF8",
  warning = "#F59E0B",
  base_font = font_google("Inter"),
  heading_font = font_google("Space Grotesk")
)

app_css <- tags$head(tags$style(HTML("
  body, .bslib-page-sidebar {
    background-color: #0B1220 !important;
    color: #E2E8F0 !important;
  }
  .bslib-sidebar-layout > .sidebar {
    background-color: #0F172A !important;
    border-right: 1px solid #1E293B !important;
    color: #E2E8F0 !important;
  }
  .bslib-sidebar-layout > .main {
    background-color: #0B1220 !important;
    padding: 1.5rem 2rem !important;
  }
  .card {
    background-color: #111C2E !important;
    border: 1px solid #1E293B !important;
    border-radius: 12px !important;
    color: #E2E8F0 !important;
    box-shadow: 0 4px 20px rgba(0, 0, 0, 0.25);
  }
  .card-header {
    background-color: #0F172A !important;
    border-bottom: 1px solid #1E293B !important;
    color: #F8FAFC !important;
    font-weight: 600 !important;
  }
  .hero-banner {
    background: linear-gradient(135deg, #0D2B3E 0%, #0F172A 65%, #111C2E 100%);
    border: 1px solid #1E3A5F;
    border-radius: 14px;
    padding: 1.5rem 1.75rem;
    margin-bottom: 1.25rem;
    box-shadow: 0 8px 28px rgba(6, 182, 212, 0.08);
  }
  .hero-pill {
    display: inline-block;
    background: rgba(6, 182, 212, 0.14);
    color: #22D3EE;
    border: 1px solid rgba(6, 182, 212, 0.35);
    border-radius: 999px;
    padding: 0.22rem 0.75rem;
    font-size: 0.72rem;
    font-weight: 700;
    letter-spacing: 0.06em;
    text-transform: uppercase;
    margin-bottom: 0.65rem;
  }
  .hero-title {
    color: #F8FAFC;
    font-size: 1.75rem;
    font-weight: 700;
    margin: 0 0 0.4rem 0;
  }
  .hero-sub {
    color: #94A3B8;
    font-size: 0.94rem;
    margin: 0;
    line-height: 1.5;
  }
  .kpi-card {
    background: #111C2E;
    border: 1px solid #1E293B;
    border-radius: 12px;
    padding: 1rem 1.15rem;
    height: 100%;
  }
  .kpi-card.kpi-highlight {
    border-color: #10B981;
    box-shadow: 0 0 0 1px rgba(16, 185, 129, 0.25);
  }
  .kpi-label {
    color: #94A3B8;
    font-size: 0.8rem;
    font-weight: 500;
    margin-bottom: 0.35rem;
  }
  .kpi-value {
    color: #F8FAFC;
    font-size: 1.55rem;
    font-weight: 700;
    line-height: 1.15;
    margin-bottom: 0.5rem;
  }
  .kpi-badge {
    display: inline-block;
    font-size: 0.74rem;
    font-weight: 600;
    padding: 0.18rem 0.55rem;
    border-radius: 999px;
  }
  .kpi-badge-success {
    background: rgba(16, 185, 129, 0.15);
    color: #34D399;
    border: 1px solid rgba(16, 185, 129, 0.3);
  }
  .kpi-badge-info {
    background: rgba(6, 182, 212, 0.15);
    color: #22D3EE;
    border: 1px solid rgba(6, 182, 212, 0.3);
  }
  .kpi-badge-warn {
    background: rgba(245, 158, 11, 0.15);
    color: #FBBF24;
    border: 1px solid rgba(245, 158, 11, 0.3);
  }
  .sidebar-box {
    background: #0B1220;
    border: 1px solid #1E293B;
    border-radius: 10px;
    padding: 0.85rem 0.95rem;
    margin-top: 0.9rem;
    font-size: 0.8rem;
    line-height: 1.45;
  }
  .sidebar-box h6 {
    color: #38BDF8;
    font-size: 0.82rem;
    font-weight: 700;
    margin-bottom: 0.45rem;
  }
  .status-dot {
    display: inline-block;
    width: 8px;
    height: 8px;
    border-radius: 50%;
    background: #10B981;
    margin-right: 6px;
    box-shadow: 0 0 8px #10B981;
  }
  .accordion-item {
    background-color: #111C2E !important;
    border: 1px solid #1E293B !important;
    color: #E2E8F0 !important;
    margin-bottom: 0.5rem;
    border-radius: 10px !important;
    overflow: hidden;
  }
  .accordion-button {
    background-color: #0F172A !important;
    color: #F1F5F9 !important;
    font-weight: 600 !important;
    font-size: 0.92rem !important;
  }
  .accordion-button:not(.collapsed) {
    background-color: #13233A !important;
    color: #22D3EE !important;
  }
  .accordion-body {
    background-color: #111C2E !important;
    color: #CBD5E1 !important;
    font-size: 0.9rem;
  }
  .nav-underline .nav-link {
    color: #94A3B8 !important;
  }
  .nav-underline .nav-link.active {
    color: #22D3EE !important;
    border-bottom-color: #06B6D4 !important;
  }
  .form-control, .form-select, .selectize-input {
    background-color: #0B1220 !important;
    border-color: #334155 !important;
    color: #F8FAFC !important;
  }
  .selectize-dropdown {
    background-color: #0F172A !important;
    border-color: #334155 !important;
    color: #F8FAFC !important;
  }
  .selectize-dropdown .active {
    background-color: #1E293B !important;
    color: #22D3EE !important;
  }
  .radio label, .checkbox label, .control-label {
    color: #CBD5E1 !important;
    font-size: 0.86rem;
  }
  #seccion .shiny-options-group {
    display: flex;
    flex-direction: column;
    gap: 0.35rem;
  }
  #seccion .radio label {
    display: block;
    padding: 0.42rem 0.6rem;
    border-radius: 8px;
    transition: background 0.15s;
  }
  #seccion .radio label:hover {
    background: rgba(6, 182, 212, 0.1);
  }
  code {
    background: rgba(6, 182, 212, 0.12);
    color: #38BDF8;
    padding: 0.1rem 0.35rem;
    border-radius: 4px;
  }
  /* Dark styling for DT tables */
  table.dataTable {
    color: #E2E8F0 !important;
    border-color: #1E293B !important;
  }
  table.dataTable thead th {
    background-color: #0F172A !important;
    color: #94A3B8 !important;
    border-bottom: 1px solid #334155 !important;
    font-size: 0.8rem;
  }
  table.dataTable tbody tr {
    background-color: #111C2E !important;
    color: #E2E8F0 !important;
  }
  table.dataTable.stripe tbody tr.odd,
  table.dataTable.display tbody tr.odd {
    background-color: #162238 !important;
  }
  table.dataTable tbody td {
    border-top: 1px solid #1E293B !important;
    font-size: 0.83rem;
  }
  .dataTables_wrapper .dataTables_length,
  .dataTables_wrapper .dataTables_filter,
  .dataTables_wrapper .dataTables_info,
  .dataTables_wrapper .dataTables_paginate {
    color: #94A3B8 !important;
    font-size: 0.8rem;
  }
  .dataTables_wrapper .dataTables_filter input,
  .dataTables_wrapper .dataTables_length select {
    background-color: #0B1220 !important;
    border: 1px solid #334155 !important;
    color: #E2E8F0 !important;
  }
  .dataTables_wrapper .dataTables_paginate .paginate_button {
    color: #CBD5E1 !important;
  }
")))

hero_banner <- function(pill, title, subtitle) {
  div(
    class = "hero-banner",
    div(class = "hero-pill", pill),
    h2(class = "hero-title", title),
    p(class = "hero-sub", subtitle)
  )
}

kpi_card <- function(label, value, badge, accent = "success", highlight = FALSE) {
  badge_cls <- paste0("kpi-badge kpi-badge-", accent)
  card_cls <- if (highlight) "kpi-card kpi-highlight" else "kpi-card"
  div(
    class = card_cls,
    div(class = "kpi-label", label),
    div(class = "kpi-value", value),
    span(class = badge_cls, badge)
  )
}

dark_plotly <- function(p) {
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = "#CBD5E1", family = "Inter, sans-serif"),
      xaxis = list(gridcolor = "#1E293B", zerolinecolor = "#334155"),
      yaxis = list(gridcolor = "#1E293B", zerolinecolor = "#334155"),
      hoverlabel = list(
        bgcolor = "#0F172A",
        bordercolor = "#06B6D4",
        font = list(color = "#F8FAFC")
      )
    ) %>%
    config(displaylogo = FALSE)
}

if (is.null(datos)) {
  ui <- page_fluid(
    theme = tema_app,
    app_css,
    div(
      class = "container py-5",
      hero_banner(
        "CONFIGURACIÓN REQUERIDA",
        "No se encontró dashboard_data.rds",
        "Generá y descargá el archivo desde Google Colab para iniciar el dashboard."
      ),
      card(
        card_body(
          tags$ol(
            tags$li("Ejecutá todo tu notebook de Colab y corré el script de exportación."),
            tags$li("Descargá ", tags$code("dashboard_data.rds"), " y guardalo en ", tags$code("data/dashboard_data.rds"), "."),
            tags$li("Recargá la aplicación.")
          )
        )
      )
    )
  )
  server <- function(input, output, session) {}
  shinyApp(ui, server)
} else {
  anios_disp <- sort(unique(datos$produccion$Anio))
  anio_min <- min(anios_disp, na.rm = TRUE)
  anio_max <- max(anios_disp, na.rm = TRUE)
  paises_disp <- sort(unique(datos$produccion$Pais))
  productos_disp <- sort(unique(datos$produccion$Producto))

  n_paises_reales <- length(paises_disp)
  n_fuentes <- length(productos_disp)
  n_paises_pca <- nrow(datos$matriz_paises)
  n_cols_pca <- ncol(datos$matriz_paises) - 1L

  row_sums_pca <- rowSums(as.matrix(datos$matriz_paises[, setdiff(colnames(datos$matriz_paises), "Pais"), drop = FALSE]), na.rm = TRUE)
  es_composicion_pct <- all(abs(row_sums_pca - 100) < 1.5, na.rm = TRUE)

  mejor_modelo_row <- datos$comparativa_final %>%
    arrange(desc(R2_Test)) %>%
    slice(1)

  modelos_disponibles <- c(
    "Gradient Boosting" = "boosting",
    "Random Forest" = "rf",
    "Árbol de Decisión" = "arbol",
    "Regresión Lineal Baseline" = "lm"
  )

  max_pcs <- min(5L, ncol(datos$pca_resultado$x))
  pc_choices <- paste0("PC", seq_len(max_pcs))
  var_exp_all <- (datos$pca_resultado$sdev^2) / sum(datos$pca_resultado$sdev^2)
  var_pc12 <- sum(var_exp_all[seq_len(min(2L, length(var_exp_all)))]) * 100
  var_pc123 <- sum(var_exp_all[seq_len(min(3L, length(var_exp_all)))]) * 100

  paises_comp_default <- intersect(
    c("China", "Estados Unidos", "India", "Brasil", "Argentina", "Alemania"),
    paises_disp
  )

  paleta_clusters <- c("#06B6D4", "#10B981", "#F59E0B", "#F43F5E", "#A855F7", "#38BDF8", "#EC4899", "#84CC16")

  ui <- page_sidebar(
    title = NULL,
    theme = tema_app,
    app_css,
    fillable = FALSE,
    sidebar = sidebar(
      width = 305,
      open = "always",
      div(
        class = "mb-3",
        h5(class = "mb-1 fw-bold text-white", "⚡ Trabajo Práctico Integrador"),
        p(class = "small text-secondary mb-0", "Producción de energía registrada mundialmente")
      ),
      hr(style = "border-color: #1E293B; margin: 0.75rem 0;"),
      radioButtons(
        "seccion",
        "Secciones del Trabajo Práctico",
        choices = c(
          "1.1 Definición y Limpieza de Datos" = "1.1",
          "1.2 Análisis Exploratorio (EDA)" = "1.2",
          "2. Aprendizaje Supervisado" = "2",
          "3. Aprendizaje No Supervisado" = "3",
          "4. Conclusión Final y Síntesis" = "4"
        ),
        selected = "1.1"
      ),
      div(
        class = "sidebar-box",
        div(
          class = "fw-semibold mb-1",
          span(class = "status-dot"),
          span(style = "color: #34D399;", "Fuente de datos activa")
        ),
        div(
          style = "color: #38BDF8; font-weight: 500;",
          "World Energy Balances Highlights 2025.xlsx · hoja 'Nuestra Selección'"
        ),
        div(
          class = "mt-1",
          style = "color: #94A3B8;",
          "Dataset original: ", tags$strong(style = "color: #E2E8F0;", "6.832 × 60"), br(),
          "Producción limpia: ",
          tags$strong(style = "color: #E2E8F0;", paste0(fmt_int(nrow(datos$produccion)), " reg. · ", n_paises_reales, " países"))
        )
      ),
      div(
        class = "sidebar-box",
        h6("Universidad del Gran Rosario"),
        div(style = "color: #94A3B8; margin-bottom: 0.5rem;", "Introducción al Aprendizaje Automático · Grupo 17"),
        div(style = "color: #E2E8F0; font-weight: 600;", "Integrantes:"),
        tags$ul(
          style = "padding-left: 1.1rem; margin-bottom: 0.5rem; color: #CBD5E1;",
          tags$li("Fischer, Florencia Maria"),
          tags$li("Gariglio, Clarisa"),
          tags$li("González, Ezequiel"),
          tags$li("Roth, Florencia"),
          tags$li("Lopez, Marcelo")
        ),
        div(style = "color: #E2E8F0; font-weight: 600;", "Docentes:"),
        tags$ul(
          style = "padding-left: 1.1rem; margin-bottom: 0; color: #CBD5E1;",
          tags$li("Pascal, Guadalupe"),
          tags$li("Mendez, Joaquín"),
          tags$li("Tevez Sauco, Milagros"),
          tags$li("Tornillo, Julián")
        )
      )
    ),

    # =========================================================================
    # SECCIÓN 1.1: DEFINICIÓN Y LIMPIEZA DE DATOS
    # =========================================================================
    conditionalPanel(
      condition = "input.seccion == '1.1'",
      hero_banner(
        "1.1 DEFINICIÓN Y COMPRENSIÓN DEL PROBLEMA",
        "Producción de energía registrada mundialmente",
        paste0(
          "Exploración de la dinámica del sistema energético global mediante la base pública ",
          "\"World Energy Balances Highlights 2025\" de la Agencia Internacional de Energía (IEA) ",
          "para el período 1971–2024, integrando limpieza de datos, análisis exploratorio, ",
          "aprendizaje supervisado y aprendizaje no supervisado."
        )
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        kpi_card("Dataset Original", "6.832 × 60", "↑ 6 categóricas + 54 años (1971–2024)", "success"),
        kpi_card(
          "Dataset Limpio (Producción)",
          paste0(fmt_int(nrow(datos$produccion)), " × 5"),
          paste0("↑ ", n_paises_reales, " países · ", n_fuentes, " fuentes (PJ)"),
          "success"
        ),
        kpi_card("Anomalías IEA Imputadas", "43.740", "↑ '..' (43.704) · 'c' (35) · '<<' (1)", "info"),
        kpi_card("Control Físico y Filtros", paste0(datos$calidad$duplicados, " duplicados"), "↑ 10 agregados y 'Total' excluidos", "success")
      ),
      div(
        class = "mt-3 mb-4",
        accordion(
          open = FALSE,
          accordion_panel(
            "🎯 Motivo de elección y Objetivos del estudio",
            tags$ul(
              class = "mb-0",
              tags$li(tags$strong("Motivo de elección: "), "Comprender cómo evolucionó la producción energética primaria mundial durante más de cinco décadas y qué diferencias estructurales existen entre las principales economías."),
              tags$li(tags$strong("Objetivo Supervisado: "), "Predecir el volumen de producción energética primaria (PJ) a partir de País, Producto y Año comparando regresión lineal, árbol de decisión, Random Forest y Gradient Boosting."),
              tags$li(tags$strong("Objetivo No Supervisado: "), "Identificar perfiles energéticos nacionales y agrupar a los ", n_paises_reales, " países reales mediante PCA y K-Means sin sesgo de agregados regionales.")
            )
          )
        )
      ),
      h3(class = "fw-bold mb-3 text-white", "Comprensión y Limpieza de Datos"),
      layout_columns(
        col_widths = c(7, 5),
        accordion(
          open = c("1. Reemplazo de valores especiales de la IEA ('..', '<<', 'c')",
                   "2. Estandarización numérica de años y limpieza de textos"),
          accordion_panel(
            "1. Reemplazo de valores especiales de la IEA ('..', '<<', 'c')",
            p("Se identificaron notaciones de texto de la IEA que impedían los cálculos numéricos y se convirtieron a ", tags$code("NA"), ":"),
            tags$ul(
              tags$li(tags$code(".."), " (No disponibilidad): ", tags$strong("43.704 celdas"), " → ", tags$code("NA")),
              tags$li(tags$code("c"), " (Registros confidenciales): ", tags$strong("35 celdas"), " → ", tags$code("NA")),
              tags$li(tags$code("<<"), " (Valores insignificantes): ", tags$strong("1 celda"), " → ", tags$code("NA"))
            )
          ),
          accordion_panel(
            "2. Estandarización numérica de años y limpieza de textos",
            tags$ul(
              class = "mb-0",
              tags$li("Las ", tags$strong("54 columnas de años"), " (1971–2024 Provisional) se convirtieron a tipo numérico continuo."),
              tags$li("Se aplicó ", tags$code("trimws()"), " en todas las columnas de texto para evitar categorías duplicadas por espacios extra.")
            )
          ),
          accordion_panel(
            "3. Extracción de Flujo_Limpio y Unidad (PJ / GWh) + Formato longitudinal",
            p(
              class = "mb-0",
              "Se separó la unidad de medida desde ", tags$code("Flujo"), " (", tags$code("PJ"), " y ", tags$code("GWh"),
              ") y se transformó la tabla de formato ancho (6.832 × 62) a formato largo tidy (368.928 filas) mediante ",
              tags$code("pivot_longer()"), "."
            )
          ),
          accordion_panel(
            "4. Control físico, exclusión de agregados y eliminación de 'Total'",
            tags$ul(
              class = "mb-0",
              tags$li("Se verificaron ", tags$strong("0 valores negativos"), " en el flujo Producción."),
              tags$li("Se excluyeron exactamente los ", tags$strong("10 agregados"), " regionales/mundiales (conservando los ", tags$strong(n_paises_reales, " países reales"), ", incluidos Países Bajos y Sudáfrica)."),
              tags$li("Se excluyó ", tags$code("Producto == 'Total'"), " (doble conteo) y las categorías secundarias en cero (", tags$code("Electricidad"), " y ", tags$code("Productos petrolíferos"), ").")
            )
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Resumen del Proceso de Limpieza y Estructuración"),
          card_body(plotlyOutput("plot_funnel", height = "420px"))
        )
      ),
      h4(class = "fw-bold mt-4 mb-3 text-white", "¿Cómo quedó el dataset final?"),
      card(
        full_screen = TRUE,
        card_body(
          navset_underline(
            nav_panel(
              "✅ Dataset Final Limpio (Producción Primaria)",
              br(),
              layout_columns(
                col_widths = c(3, 3, 3, 3),
                selectInput("exp_pais", "Filtrar por País:", choices = c("Todos" = "__ALL__", paises_disp), selected = "__ALL__"),
                selectInput("exp_producto", "Filtrar por Producto:", choices = c("Todos" = "__ALL__", productos_disp), selected = "__ALL__"),
                sliderInput("exp_filas", "Filas por página:", min = 10, max = 100, value = 25, step = 5),
                div(class = "pt-4", downloadButton("descargar_csv", "Descargar CSV filtrado", class = "btn-primary w-100"))
              ),
              DTOutput("tabla_explorador")
            ),
            nav_panel(
              "🔍 Diagnóstico de Valores Faltantes (NAs)",
              br(),
              p(
                class = "text-secondary small",
                "17 de los 51 países reales (incluidos China, India, Brasil y Argentina) comienzan a reportar en 1990 (NA en 1971–1989) y 2024 es un año provisional."
              ),
              DTOutput("tabla_nas")
            )
          )
        )
      )
    ),

    # =========================================================================
    # SECCIÓN 1.2: ANÁLISIS EXPLORATORIO (EDA)
    # =========================================================================
    conditionalPanel(
      condition = "input.seccion == '1.2'",
      hero_banner(
        "1.2 ANÁLISIS EXPLORATORIO DE DATOS (EDA)",
        "Distribución, evolución histórica y comparador de países",
        "Exploración interactiva de las series de producción primaria (PJ) sobre los 51 países reales sin doble conteo."
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        kpi_card("Mediana (PJ)", fmt_num(datos$stats_objetivo$Mediana, 2), "50% de registros debajo", "info"),
        kpi_card("Media (PJ)", fmt_num(datos$stats_objetivo$Media, 1), "Sesgo positivo extremo", "warn"),
        kpi_card("Rango Intercuartílico", fmt_num(datos$stats_objetivo$Rango_Intercuartilico, 1), "Dispersión central (IQR)", "info"),
        kpi_card("Máximo Observado (PJ)", fmt_num(datos$stats_objetivo$Maximo, 1), "China · Carbón", "success")
      ),
      card(
        class = "mt-3 mb-3",
        card_header("Controles Exploratorios"),
        card_body(
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            sliderInput("rango_anios", "Rango de años:", min = anio_min, max = anio_max, value = c(anio_min, anio_max), sep = ""),
            selectizeInput(
              "productos_eda", "Productos energéticos:",
              choices = productos_disp, selected = productos_disp, multiple = TRUE,
              options = list(plugins = list("remove_button"))
            ),
            selectInput("pais_eda", "País (Evolución):", choices = c("Todos (Suma 51 países)" = "__ALL__", paises_disp), selected = "__ALL__"),
            radioButtons("tipo_evol", "Estilo de gráfico:", choices = c("Líneas" = "line", "Área apilada" = "area"), selected = "line", inline = TRUE)
          ),
          layout_columns(
            col_widths = c(4, 4, 4),
            sliderInput(
              "anio_top", "Año para Top Países (2023 = último completo):",
              min = anio_min, max = anio_max,
              value = if (2023 %in% anios_disp) 2023 else anio_max,
              step = 1, sep = ""
            ),
            sliderInput("top_n", "Cantidad de países en Top:", min = 5, max = 20, value = 10, step = 1),
            div(class = "pt-4", checkboxInput("escala_log", "Escala logarítmica (Log10) en Boxplot", value = TRUE))
          )
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Evolución Histórica de la Producción Primaria por Fuente"),
        card_body(plotlyOutput("plot_evolucion", height = "370px"))
      ),
      layout_columns(
        class = "mt-3",
        col_widths = c(6, 6),
        card(
          full_screen = TRUE,
          card_header("Top Países Productores"),
          card_body(plotlyOutput("plot_top_paises", height = "370px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Distribución y Valores Atípicos por Fuente"),
          card_body(plotlyOutput("plot_boxplot", height = "370px"))
        )
      ),
      card(
        class = "mt-3",
        full_screen = TRUE,
        card_header("Comparador Directo de Producción Total entre Países"),
        card_body(
          selectizeInput(
            "paises_comp",
            "Seleccioná países para comparar (1971–2024):",
            choices = paises_disp,
            selected = paises_comp_default,
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          ),
          plotlyOutput("plot_comparador_paises", height = "340px")
        )
      )
    ),

    # =========================================================================
    # SECCIÓN 2: APRENDIZAJE SUPERVISADO
    # =========================================================================
    conditionalPanel(
      condition = "input.seccion == '2'",
      hero_banner(
        "2. APRENDIZAJE SUPERVISADO · MODELADO PREDICTIVO",
        "Predicción de Producción Energética (PJ)",
        "Comparativa de Regresión Lineal, Árbol de Decisión, Random Forest y Gradient Boosting sobre datos no vistos (Test 20%)."
      ),
      uiOutput("cards_modelos_sup"),
      card(
        class = "mt-3 mb-3",
        card_body(
          class = "py-2",
          p(
            class = "mb-0 small text-secondary",
            tags$strong(class = "text-white", "Partición Train / Test: "),
            fmt_int(datos$split_info$n_train), " entrenamiento (", round(datos$split_info$prop_train * 100), "%) y ",
            fmt_int(datos$split_info$n_test), " prueba (", round(datos$split_info$prop_test * 100), "%). ",
            tags$strong(class = "text-white", "Fugas detectadas: "), datos$split_info$coincidencias, ". ",
            tags$strong(class = "text-white", "R² ajustado Train (Lineal): "), fmt_num(datos$split_info$lm_adj_r2_train, 4),
            " — El split aleatorio evalúa interpolación histórica dentro del período ", anio_min, "–", anio_max, "."
          )
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          full_screen = TRUE,
          card_header(
            class = "d-flex justify-content-between align-items-center",
            span("Comparativa de Modelos en Test"),
            radioButtons(
              "metrica_sup", label = NULL,
              choices = c("R² en Test" = "R2_Test", "RMSE en Test" = "RMSE"),
              selected = "R2_Test", inline = TRUE
            )
          ),
          card_body(plotlyOutput("plot_comparativa_sup", height = "340px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Métricas e Importancia de Variables (Random Forest)"),
          card_body(
            DTOutput("tabla_modelos"),
            br(),
            plotlyOutput("plot_rf_imp", height = "200px")
          )
        )
      ),
      card(
        class = "mt-3",
        full_screen = TRUE,
        card_header("Diagnóstico en Test: Real vs Predicho y Residuos"),
        card_body(
          layout_columns(
            col_widths = c(4, 4, 4),
            selectInput("modelo_diag", "Modelo a diagnosticar:", choices = modelos_disponibles, selected = "boosting"),
            selectInput("producto_diag", "Filtrar por producto:", choices = c("Todos" = "__ALL__", productos_disp), selected = "__ALL__"),
            div(class = "pt-4 text-secondary small", "Submuestra reproducible de hasta 3.000 puntos cuando el filtro supera ese tamaño.")
          ),
          layout_columns(
            col_widths = c(6, 6),
            plotlyOutput("plot_real_pred", height = "350px"),
            plotlyOutput("plot_residuos", height = "350px")
          )
        )
      ),
      card(
        class = "mt-3",
        full_screen = TRUE,
        card_header("Simulador de Predicción en Vivo (Gradient Boosting)"),
        card_body(
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            selectInput("sim_pais", "País:", choices = paises_disp, selected = if ("China" %in% paises_disp) "China" else paises_disp[1]),
            selectInput("sim_producto", "Producto:", choices = productos_disp, selected = productos_disp[1]),
            sliderInput(
              "sim_anio", "Año (interpolación histórica):",
              min = anio_min, max = anio_max,
              value = if (2023 %in% anios_disp) 2023 else anio_max,
              step = 1, sep = ""
            ),
            uiOutput("sim_resultado_box")
          ),
          p(class = "small text-secondary mb-2", "Nota: los modelos basados en árboles interpolan dentro del rango histórico observado (", anio_min, "–", anio_max, ")."),
          plotlyOutput("plot_simulador", height = "320px")
        )
      )
    ),

    # =========================================================================
    # SECCIÓN 3: APRENDIZAJE NO SUPERVISADO
    # =========================================================================
    conditionalPanel(
      condition = "input.seccion == '3'",
      hero_banner(
        "3. APRENDIZAJE NO SUPERVISADO · PCA & K-MEANS",
        "Segmentación de Matrices Energéticas Nacionales",
        if (es_composicion_pct) {
          paste0("Reducción dimensional (PCA) y clustering K-Means sobre perfiles porcentuales (%) en la ventana común 1990–2023 (", n_paises_pca, " países × ", n_cols_pca, " fuentes).")
        } else {
          paste0("Reducción dimensional (PCA) y clustering K-Means sobre ", n_paises_pca, " países reales y ", n_cols_pca, " fuentes primarias.")
        }
      ),
      card(
        class = "mb-3",
        card_header("Controles Interactivos de PCA & K-Means"),
        card_body(
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            sliderInput("k_clusters", "Número de Clusters (k):", min = 2, max = 8, value = 4, step = 1),
            selectInput("pc_x", "Eje X (PCA):", choices = pc_choices, selected = "PC1"),
            selectInput("pc_y", "Eje Y (PCA):", choices = pc_choices, selected = if ("PC2" %in% pc_choices) "PC2" else "PC1"),
            div(
              class = "pt-3",
              checkboxInput("mostrar_loadings", "Mostrar vectores de carga (loadings)", value = TRUE),
              span(
                class = "kpi-badge kpi-badge-info",
                if (es_composicion_pct) "Matriz normalizada: 100% por país" else "Matriz en PJ medios (recálculo en vivo)"
              )
            )
          )
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          full_screen = TRUE,
          card_header("Scree Plot — Varianza Explicada y Acumulada"),
          card_body(plotlyOutput("plot_scree", height = "320px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Método del Codo (WSS)"),
          card_body(plotlyOutput("plot_codo", height = "320px"))
        )
      ),
      card(
        class = "mt-3",
        full_screen = TRUE,
        card_header("Biplot Interactivo PCA + Clusters K-Means en Vivo"),
        card_body(plotlyOutput("plot_biplot_clusters", height = "470px"))
      ),
      layout_columns(
        class = "mt-3",
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          card_header(if (es_composicion_pct) "Perfil Porcentual Promedio (%) por Cluster" else "Perfil Promedio por Cluster"),
          card_body(DTOutput("tabla_perfil_clusters"))
        ),
        card(
          full_screen = TRUE,
          card_header("Composición Geopolítica de los Clusters"),
          card_body(DTOutput("tabla_paises_clusters"))
        )
      )
    ),

    # =========================================================================
    # SECCIÓN 4: CONCLUSIÓN FINAL Y SÍNTESIS
    # =========================================================================
    conditionalPanel(
      condition = "input.seccion == '4'",
      hero_banner(
        "4. CONCLUSIÓN FINAL Y SÍNTESIS DEL ESTUDIO",
        "Hallazgos Integrados del Sistema Energético Mundial",
        "Síntesis cuantitativa de los resultados tras la limpieza estricta de agregados regionales y eliminación de doble conteo."
      ),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        kpi_card("Países Reales Analizados", paste0(n_paises_reales, " naciones"), "10 agregados excluidos", "success"),
        kpi_card(
          "Mejor Modelo Predictivo",
          paste0(fmt_num(mejor_modelo_row$R2_Test * 100, 1), "% R²"),
          paste0(mejor_modelo_row$Modelo, " · RMSE ", fmt_num(mejor_modelo_row$RMSE, 1)),
          "success",
          highlight = TRUE
        ),
        kpi_card(
          "Varianza PCA (PC1 + PC2)",
          paste0(fmt_num(var_pc12, 1), "%"),
          paste0("PC1–PC3 acumulan ", fmt_num(var_pc123, 1), "%"),
          "info"
        ),
        kpi_card(
          "Segmentación K-Means",
          "k = 4 perfiles",
          if (es_composicion_pct) "Perfiles porcentuales (1990–2023)" else "Sobre matriz escalada",
          "info"
        )
      ),
      layout_columns(
        class = "mt-3",
        col_widths = c(6, 6),
        card(
          card_header("Aprendizaje Supervisado — Síntesis"),
          card_body(
            tags$ul(
              class = "mb-0",
              tags$li(tags$strong("Asimetría extrema: "), "La regresión lineal clásica resulta insuficiente frente a la concentración de producción en potencias como China y Estados Unidos."),
              tags$li(tags$strong("Ensambles no paramétricos: "), tags$strong(mejor_modelo_row$Modelo), " alcanzó el mejor ajuste en Test (R² = ", fmt_num(mejor_modelo_row$R2_Test, 3), ", RMSE = ", fmt_num(mejor_modelo_row$RMSE, 1), ") sobre ", fmt_int(datos$split_info$n_test), " observaciones no vistas."),
              tags$li(tags$strong("Sin fuga de datos: "), "La intersección Train/Test es exactamente 0, validando la capacidad de interpolación histórica.")
            )
          )
        ),
        card(
          card_header("Aprendizaje No Supervisado — Síntesis"),
          card_body(
            tags$ul(
              class = "mb-0",
              tags$li(tags$strong("Reducción dimensional (PCA): "), "PC1 y PC2 capturan ", fmt_num(var_pc12, 1), "% de la varianza (", fmt_num(var_pc123, 1), "% en 3 componentes) sobre los ", n_paises_pca, " países reales."),
              tags$li(
                tags$strong("Lectura estructural: "),
                if (es_composicion_pct) {
                  "Al normalizar por país a porcentajes (1990–2023), el clustering agrupa por tipo de matriz energética (carbón, gas/crudo, nuclear o renovables) sin sesgo por tamaño económico."
                } else {
                  "Separación clara de las superpotencias productoras frente a las economías de escala intermedia."
                }
              ),
              tags$li(tags$strong("Exploración dinámica: "), "En la sección 3 podés variar k entre 2 y 8 clusters y recalcular la segmentación en tiempo real.")
            )
          )
        )
      ),
      card(
        class = "mt-3",
        card_header("Impacto de la Limpieza de Datos en las Conclusiones"),
        card_body(
          tags$ul(
            class = "mb-0",
            tags$li(tags$strong("Eliminación de 'Total' (doble conteo): "), "En 2024 provisional, países OCDE como Estados Unidos tenían cargada la fila 'Total' y se duplicaban artificialmente; al removerla, China lidera la producción primaria real."),
            tags$li(tags$strong("Recuperación de países reales: "), "Reemplazar filtros de texto amplios por la lista exacta de 10 agregados recuperó a Países Bajos y Sudáfrica (51 países reales completos)."),
            tags$li(tags$strong("Año completo de referencia: "), "Se priorizó 2023 como último año completo para rankings comparativos, dado que 2024 es provisional con faltantes en economías No-OCDE.")
          )
        )
      )
    )
  )

  # ---------------------------------------------------------------------------
  # Server
  # ---------------------------------------------------------------------------
  server <- function(input, output, session) {

    # --- SECCIÓN 1.1: FUNNEL & EXPLORADOR ---
    output$plot_funnel <- renderPlotly({
      df_fun <- data.frame(
        Etapa = factor(
          c(
            "1. Celdas anuales (6.832 × 54)",
            "2. Datos numéricos válidos",
            "3. Flujo Producción limpia",
            "4. Matriz PCA (países × fuentes)"
          ),
          levels = c(
            "1. Celdas anuales (6.832 × 54)",
            "2. Datos numéricos válidos",
            "3. Flujo Producción limpia",
            "4. Matriz PCA (países × fuentes)"
          )
        ),
        Cantidad = c(
          368928,
          325188,
          nrow(datos$produccion),
          n_paises_pca * n_cols_pca
        )
      )

      plot_ly(
        df_fun,
        y = ~Etapa,
        x = ~Cantidad,
        type = "funnel",
        textinfo = "value+percent initial",
        marker = list(color = c("#0E7490", "#0891B2", "#06B6D4", "#10B981")),
        connector = list(line = list(color = "#334155", width = 1))
      ) %>%
        dark_plotly() %>%
        layout(
          margin = list(l = 180, r = 20, t = 20, b = 20),
          yaxis = list(title = "")
        )
    })

    datos_explorador <- reactive({
      df <- datos$produccion
      if (!is.null(input$exp_pais) && input$exp_pais != "__ALL__") {
        df <- df %>% filter(Pais == input$exp_pais)
      }
      if (!is.null(input$exp_producto) && input$exp_producto != "__ALL__") {
        df <- df %>% filter(Producto == input$exp_producto)
      }
      df
    })

    output$tabla_explorador <- renderDT({
      n_len <- if (is.null(input$exp_filas)) 25 else input$exp_filas
      datatable(
        datos_explorador(),
        options = list(pageLength = n_len, scrollX = TRUE, dom = "ftip"),
        rownames = FALSE
      )
    })

    output$descargar_csv <- downloadHandler(
      filename = function() paste0("energia_mundial_limpia_", Sys.Date(), ".csv"),
      content = function(file) write.csv(datos_explorador(), file, row.names = FALSE)
    )

    output$tabla_nas <- renderDT({
      datatable(
        datos$calidad$resumen_nas %>% head(20),
        options = list(pageLength = 10, dom = "tp", scrollX = TRUE),
        rownames = FALSE
      )
    })

    # --- SECCIÓN 1.2: EDA ---
    datos_eda_filtrados <- reactive({
      req(input$rango_anios)
      df <- datos$produccion %>%
        filter(Anio >= input$rango_anios[1], Anio <= input$rango_anios[2])
      if (!is.null(input$productos_eda) && length(input$productos_eda) > 0) {
        df <- df %>% filter(Producto %in% input$productos_eda)
      } else {
        df <- df %>% slice(0)
      }
      df
    })

    output$plot_evolucion <- renderPlotly({
      df <- datos_eda_filtrados()
      if (!is.null(input$pais_eda) && input$pais_eda != "__ALL__") {
        df <- df %>% filter(Pais == input$pais_eda)
      }
      validate(need(nrow(df) > 0, "No hay registros para la combinación de filtros seleccionada."))

      df_agg <- df %>%
        group_by(Anio, Producto) %>%
        summarise(Total_Produccion = sum(Valor, na.rm = TRUE), .groups = "drop")

      titulo_pais <- if (input$pais_eda == "__ALL__") paste0("Suma de ", n_paises_reales, " países") else input$pais_eda

      if (identical(input$tipo_evol, "area")) {
        plt <- plot_ly(
          df_agg,
          x = ~Anio,
          y = ~Total_Produccion,
          color = ~Producto,
          type = "scatter",
          mode = "lines",
          stackgroup = "one"
        )
      } else {
        plt <- plot_ly(
          df_agg,
          x = ~Anio,
          y = ~Total_Produccion,
          color = ~Producto,
          type = "scatter",
          mode = "lines",
          line = list(width = 2.2)
        )
      }

      plt %>%
        dark_plotly() %>%
        layout(
          title = list(text = paste("Producción Primaria —", titulo_pais), font = list(size = 14)),
          xaxis = list(title = "Año"),
          yaxis = list(title = "Producción (PJ)"),
          legend = list(orientation = "h", y = -0.22)
        )
    })

    output$plot_top_paises <- renderPlotly({
      df <- datos$produccion %>% filter(Anio == input$anio_top)
      if (!is.null(input$productos_eda) && length(input$productos_eda) > 0) {
        df <- df %>% filter(Producto %in% input$productos_eda)
      } else {
        df <- df %>% slice(0)
      }
      validate(need(nrow(df) > 0, "No hay datos para ese año y productos seleccionados."))

      top_df <- df %>%
        group_by(Pais) %>%
        summarise(Produccion_Total = sum(Valor, na.rm = TRUE), .groups = "drop") %>%
        arrange(desc(Produccion_Total)) %>%
        slice_head(n = input$top_n) %>%
        arrange(Produccion_Total)

      top_df$Pais <- factor(top_df$Pais, levels = top_df$Pais)

      plot_ly(
        top_df,
        x = ~Produccion_Total,
        y = ~Pais,
        type = "bar",
        orientation = "h",
        marker = list(
          color = ~Produccion_Total,
          colorscale = list(c(0, "#0E7490"), c(1, "#22D3EE"))
        ),
        hovertemplate = "%{y}: %{x:,.1f} PJ<extra></extra>"
      ) %>%
        dark_plotly() %>%
        layout(
          title = list(text = paste("Top", input$top_n, "Países en", input$anio_top), font = list(size = 14)),
          xaxis = list(title = "Producción Total (PJ)"),
          yaxis = list(title = "")
        )
    })

    output$plot_boxplot <- renderPlotly({
      df <- datos_eda_filtrados()
      if (isTRUE(input$escala_log)) {
        df <- df %>% filter(Valor > 0)
      }
      validate(need(nrow(df) > 0, "No hay valores positivos para mostrar con estos filtros."))

      ord <- df %>%
        group_by(Producto) %>%
        summarise(med = median(Valor, na.rm = TRUE), .groups = "drop") %>%
        arrange(med)
      df$Producto <- factor(df$Producto, levels = ord$Producto)

      plot_ly(
        df,
        x = ~Producto,
        y = ~Valor,
        color = ~Producto,
        type = "box",
        boxpoints = "outliers"
      ) %>%
        dark_plotly() %>%
        layout(
          showlegend = FALSE,
          xaxis = list(title = "", tickangle = -25),
          yaxis = list(
            title = if (isTRUE(input$escala_log)) "Producción PJ (Log10)" else "Producción (PJ)",
            type = if (isTRUE(input$escala_log)) "log" else "linear"
          )
        )
    })

    output$plot_comparador_paises <- renderPlotly({
      req(input$rango_anios)
      validate(need(!is.null(input$paises_comp) && length(input$paises_comp) > 0, "Seleccioná al menos un país para comparar."))

      df_comp <- datos_eda_filtrados() %>%
        filter(Pais %in% input$paises_comp) %>%
        group_by(Anio, Pais) %>%
        summarise(Produccion_Total = sum(Valor, na.rm = TRUE), .groups = "drop")

      validate(need(nrow(df_comp) > 0, "Sin registros para los países seleccionados."))

      plot_ly(
        df_comp,
        x = ~Anio,
        y = ~Produccion_Total,
        color = ~Pais,
        type = "scatter",
        mode = "lines",
        line = list(width = 2.3)
      ) %>%
        dark_plotly() %>%
        layout(
          xaxis = list(title = "Año"),
          yaxis = list(title = "Producción Primaria Total (PJ)"),
          legend = list(orientation = "h", y = -0.2)
        )
    })

    # --- SECCIÓN 2: SUPERVISADO ---
    output$cards_modelos_sup <- renderUI({
      comp <- datos$comparativa_final
      best_name <- mejor_modelo_row$Modelo[1]

      cols <- lapply(seq_len(nrow(comp)), function(i) {
        fila <- comp[i, ]
        es_mejor <- identical(fila$Modelo, best_name)
        kpi_card(
          label = fila$Modelo,
          value = paste0("R² = ", fmt_num(fila$R2_Test, 3)),
          badge = paste0("RMSE: ", fmt_num(fila$RMSE, 1), if (es_mejor) " · Mejor" else ""),
          accent = if (es_mejor) "success" else "info",
          highlight = es_mejor
        )
      })
      layout_columns(col_widths = rep(3, nrow(comp)), !!!cols)
    })

    output$plot_comparativa_sup <- renderPlotly({
      comp <- datos$comparativa_final
      metrica <- input$metrica_sup
      etiqueta <- if (metrica == "R2_Test") "R² en Test (mayor es mejor)" else "RMSE en Test (menor es mejor)"

      df_plot <- comp %>%
        mutate(Valor_Metrica = .data[[metrica]]) %>%
        arrange(Valor_Metrica)
      df_plot$Modelo <- factor(df_plot$Modelo, levels = df_plot$Modelo)

      colores <- c(
        "Regresión Lineal Baseline" = "#F59E0B",
        "Árbol de Decisión" = "#10B981",
        "Random Forest" = "#38BDF8",
        "Gradient Boosting" = "#06B6D4"
      )

      plot_ly(
        df_plot,
        x = ~Modelo,
        y = ~Valor_Metrica,
        type = "bar",
        marker = list(color = unname(colores[as.character(df_plot$Modelo)])),
        text = ~fmt_num(Valor_Metrica, if (metrica == "R2_Test") 3 else 1),
        textposition = "outside"
      ) %>%
        dark_plotly() %>%
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = etiqueta)
        )
    })

    output$tabla_modelos <- renderDT({
      comp <- datos$comparativa_final %>%
        mutate(RMSE = round(RMSE, 2), R2_Test = round(R2_Test, 4))
      datatable(comp, options = list(dom = "t", pageLength = 5), rownames = FALSE)
    })

    output$plot_rf_imp <- renderPlotly({
      imp <- datos$rf_importance
      validate(need(!is.null(imp) && nrow(imp) > 0, "Sin datos de importancia de variables."))
      imp <- imp %>% arrange(Importancia)
      imp$Variable <- factor(imp$Variable, levels = imp$Variable)

      plot_ly(
        imp,
        x = ~Importancia,
        y = ~Variable,
        type = "bar",
        orientation = "h",
        marker = list(color = "#06B6D4")
      ) %>%
        dark_plotly() %>%
        layout(
          title = list(text = "Importancia de Variables (Random Forest)", font = list(size = 13)),
          xaxis = list(title = "Impurity"),
          yaxis = list(title = "")
        )
    })

    diag_data <- reactive({
      df <- datos$test_predicciones
      if (!is.null(input$producto_diag) && input$producto_diag != "__ALL__") {
        df <- df %>% filter(Producto == input$producto_diag)
      }
      pred_col <- paste0("pred_", input$modelo_diag)
      df %>%
        mutate(Predicho = .data[[pred_col]], Residuo = Real - Predicho) %>%
        filter(!is.na(Real), !is.na(Predicho))
    })

    output$plot_real_pred <- renderPlotly({
      df <- diag_data()
      validate(need(nrow(df) > 0, "No hay observaciones para diagnosticar."))

      subtitulo <- "Conjunto completo"
      if (nrow(df) > 3000) {
        set.seed(42)
        df <- df %>% slice_sample(n = 3000)
        subtitulo <- "Submuestra 3.000 puntos"
      }
      rango <- range(c(df$Real, df$Predicho), na.rm = TRUE)

      plot_ly(
        df,
        x = ~Real,
        y = ~Predicho,
        type = "scatter",
        mode = "markers",
        marker = list(size = 5, opacity = 0.55, color = "#22D3EE"),
        text = ~paste0(Pais, "<br>", Producto, " (", Anio, ")<br>Real: ", fmt_num(Real, 1), "<br>Predicho: ", fmt_num(Predicho, 1)),
        hoverinfo = "text"
      ) %>%
        add_segments(
          x = rango[1], xend = rango[2],
          y = rango[1], yend = rango[2],
          line = list(color = "#F59E0B", dash = "dash"),
          inherit = FALSE, showlegend = FALSE
        ) %>%
        dark_plotly() %>%
        layout(
          title = list(text = paste0("Real vs Predicho (", subtitulo, ")"), font = list(size = 13)),
          xaxis = list(title = "Valor Real (PJ)"),
          yaxis = list(title = "Valor Predicho (PJ)")
        )
    })

    output$plot_residuos <- renderPlotly({
      df <- diag_data()
      validate(need(nrow(df) > 0, "No hay residuos para mostrar."))

      plot_ly(
        df,
        x = ~Residuo,
        type = "histogram",
        nbinsx = 40,
        marker = list(color = "#10B981", line = list(color = "#0B1220", width = 0.6))
      ) %>%
        dark_plotly() %>%
        layout(
          title = list(text = "Distribución de Residuos (Real - Predicho)", font = list(size = 13)),
          xaxis = list(title = "Residuo (PJ)"),
          yaxis = list(title = "Frecuencia")
        )
    })

    sim_prediccion <- reactive({
      req(input$sim_pais, input$sim_producto, input$sim_anio)
      if (is.null(datos$boosting_modelo)) return(NA_real_)
      nuevo <- data.frame(
        Anio = as.numeric(input$sim_anio),
        Producto = factor(input$sim_producto, levels = datos$gbm_levels$Producto),
        Pais = factor(input$sim_pais, levels = datos$gbm_levels$Pais)
      )
      as.numeric(predict(datos$boosting_modelo, newdata = nuevo, n.trees = datos$num_arboles_optimo))
    })

    output$sim_resultado_box <- renderUI({
      val <- sim_prediccion()
      if (is.na(val)) return(kpi_card("Predicción GBM", "N/D", "Sin modelo", "warn"))
      kpi_card(
        label = paste("Predicción GBM", input$sim_anio),
        value = paste0(fmt_num(val, 1), " PJ"),
        badge = paste0(input$sim_pais, " · ", input$sim_producto),
        accent = "success",
        highlight = TRUE
      )
    })

    output$plot_simulador <- renderPlotly({
      req(input$sim_pais, input$sim_producto, input$sim_anio)
      hist_df <- datos$produccion %>%
        filter(Pais == input$sim_pais, Producto == input$sim_producto) %>%
        arrange(Anio)

      pred_val <- sim_prediccion()
      validate(need(nrow(hist_df) > 0 || !is.na(pred_val), "Sin historial ni predicción para esa combinación."))

      plt <- plot_ly()
      if (nrow(hist_df) > 0) {
        plt <- plt %>%
          add_trace(
            data = hist_df, x = ~Anio, y = ~Valor,
            type = "scatter", mode = "lines+markers",
            name = "Histórico real",
            line = list(color = "#38BDF8", width = 2.2),
            marker = list(color = "#38BDF8", size = 5)
          )
      }
      if (!is.na(pred_val)) {
        plt <- plt %>%
          add_trace(
            x = input$sim_anio, y = pred_val,
            type = "scatter", mode = "markers",
            name = "Predicción GBM",
            marker = list(color = "#F59E0B", size = 13, symbol = "diamond")
          )
      }
      plt %>%
        dark_plotly() %>%
        layout(
          title = list(text = paste(input$sim_pais, "—", input$sim_producto), font = list(size = 14)),
          xaxis = list(title = "Año"),
          yaxis = list(title = "Producción (PJ)")
        )
    })

    # --- SECCIÓN 3: NO SUPERVISADO ---
    kmeans_vivo <- reactive({
      set.seed(42)
      kmeans(datos$matriz_escalada, centers = input$k_clusters, nstart = 25)
    })

    output$plot_scree <- renderPlotly({
      var_exp <- (datos$pca_resultado$sdev^2) / sum(datos$pca_resultado$sdev^2)
      df_var <- data.frame(
        Componente = factor(paste0("PC", seq_along(var_exp)), levels = paste0("PC", seq_along(var_exp))),
        Varianza = var_exp * 100,
        Acumulada = cumsum(var_exp) * 100
      )

      plot_ly(df_var, x = ~Componente) %>%
        add_bars(y = ~Varianza, name = "Varianza (%)", marker = list(color = "#06B6D4")) %>%
        add_trace(
          y = ~Acumulada, name = "Acumulada (%)",
          type = "scatter", mode = "lines+markers",
          line = list(color = "#F59E0B", width = 2.2),
          marker = list(color = "#F59E0B", size = 7)
        ) %>%
        dark_plotly() %>%
        layout(
          xaxis = list(title = "Componente Principal"),
          yaxis = list(title = "% Varianza Explicada"),
          legend = list(orientation = "h", y = -0.2)
        )
    })

    output$plot_codo <- renderPlotly({
      df_el <- datos$df_elbow
      sel <- df_el %>% filter(k == input$k_clusters)

      plot_ly(
        df_el, x = ~k, y = ~WSS,
        type = "scatter", mode = "lines+markers",
        name = "WSS",
        line = list(color = "#38BDF8", width = 2.2),
        marker = list(size = 8, color = "#38BDF8")
      ) %>%
        add_trace(
          data = sel, x = ~k, y = ~WSS,
          type = "scatter", mode = "markers",
          name = paste("k =", input$k_clusters),
          marker = list(size = 15, color = "#F59E0B", symbol = "circle-open", line = list(width = 3))
        ) %>%
        dark_plotly() %>%
        layout(
          xaxis = list(title = "Número de Clusters (k)", dtick = 1),
          yaxis = list(title = "WSS Intra-grupo"),
          showlegend = FALSE
        )
    })

    output$plot_biplot_clusters <- renderPlotly({
      req(input$pc_x, input$pc_y)
      pca <- datos$pca_resultado
      km <- kmeans_vivo()

      scores <- as.data.frame(pca$x)
      scores$Pais <- rownames(pca$x)
      scores$Cluster <- factor(paste("Cluster", km$cluster))

      num_cols <- setdiff(colnames(datos$matriz_paises), "Pais")
      mat_only <- as.matrix(datos$matriz_paises[, num_cols, drop = FALSE])
      idx_max <- max.col(mat_only, ties.method = "first")
      dom_df <- data.frame(
        Pais = datos$matriz_paises$Pais,
        Fuente_Principal = num_cols[idx_max],
        Val_Principal = mat_only[cbind(seq_len(nrow(mat_only)), idx_max)],
        stringsAsFactors = FALSE
      )
      scores <- scores %>% left_join(dom_df, by = "Pais")

      var_exp <- (pca$sdev^2) / sum(pca$sdev^2)
      idx_x <- match(input$pc_x, colnames(pca$x))
      idx_y <- match(input$pc_y, colnames(pca$x))

      scores$X_val <- scores[[input$pc_x]]
      scores$Y_val <- scores[[input$pc_y]]

      unidad_lbl <- if (es_composicion_pct) "%" else " PJ"

      plt <- plot_ly(
        scores,
        x = ~X_val,
        y = ~Y_val,
        color = ~Cluster,
        colors = paleta_clusters[seq_len(input$k_clusters)],
        type = "scatter",
        mode = "markers+text",
        text = ~Pais,
        textposition = "top center",
        textfont = list(size = 10, color = "#CBD5E1"),
        marker = list(size = 10, opacity = 0.9),
        hovertext = ~paste0(
          "<b>", Pais, "</b><br>",
          Cluster, "<br>",
          input$pc_x, ": ", fmt_num(X_val, 2), "<br>",
          input$pc_y, ": ", fmt_num(Y_val, 2), "<br>",
          "Fuente principal: ", Fuente_Principal, " (", fmt_num(Val_Principal, 1), unidad_lbl, ")"
        ),
        hoverinfo = "text"
      )

      if (isTRUE(input$mostrar_loadings)) {
        rot <- as.data.frame(pca$rotation)
        rot$Variable <- rownames(pca$rotation)
        scale_factor <- max(abs(c(scores$X_val, scores$Y_val)), na.rm = TRUE) * 0.75
        max_rot <- max(abs(c(rot[[input$pc_x]], rot[[input$pc_y]])), na.rm = TRUE)
        mult <- if (max_rot > 0) scale_factor / max_rot else 1

        shapes_list <- lapply(seq_len(nrow(rot)), function(i) {
          list(
            type = "line",
            x0 = 0, y0 = 0,
            x1 = rot[[input$pc_x]][i] * mult,
            y1 = rot[[input$pc_y]][i] * mult,
            line = list(color = "rgba(245, 158, 11, 0.75)", width = 1.8)
          )
        })

        plt <- plt %>%
          add_annotations(
            x = rot[[input$pc_x]] * mult,
            y = rot[[input$pc_y]] * mult,
            text = rot$Variable,
            showarrow = FALSE,
            font = list(color = "#FBBF24", size = 10),
            xanchor = "left"
          ) %>%
          layout(shapes = shapes_list)
      }

      plt %>%
        dark_plotly() %>%
        layout(
          xaxis = list(title = sprintf("%s (%.1f%% var.)", input$pc_x, var_exp[idx_x] * 100)),
          yaxis = list(title = sprintf("%s (%.1f%% var.)", input$pc_y, var_exp[idx_y] * 100)),
          legend = list(orientation = "h", y = -0.15)
        )
    })

    output$tabla_perfil_clusters <- renderDT({
      km <- kmeans_vivo()
      df_perf <- datos$matriz_paises %>%
        mutate(Cluster = factor(km$cluster)) %>%
        group_by(Cluster) %>%
        summarise(
          Paises = n(),
          across(where(is.numeric), ~ round(mean(.x, na.rm = TRUE), 1)),
          .groups = "drop"
        )
      datatable(df_perf, options = list(dom = "t", scrollX = TRUE, pageLength = 10), rownames = FALSE)
    })

    output$tabla_paises_clusters <- renderDT({
      km <- kmeans_vivo()
      df_comp <- datos$matriz_paises %>%
        mutate(Cluster = km$cluster) %>%
        group_by(Cluster) %>%
        summarise(
          Cantidad = n(),
          Paises = paste(sort(Pais), collapse = ", "),
          .groups = "drop"
        ) %>%
        arrange(Cluster)
      datatable(df_comp, options = list(dom = "t", pageLength = 10), rownames = FALSE)
    })
  }

  shinyApp(ui, server)
}
