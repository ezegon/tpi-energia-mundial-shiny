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
# Tema y UI
# -----------------------------------------------------------------------------
tema_app <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#0B4F6C",
  secondary = "#01BAEF",
  base_font = font_google("Inter"),
  heading_font = font_google("Space Grotesk")
)

if (is.null(datos)) {
  ui <- page_fluid(
    theme = tema_app,
    div(
      class = "container py-5",
      card(
        card_header(
          class = "bg-primary text-white",
          "Energía Mundial 1971–2024 | Falta dashboard_data.rds"
        ),
        card_body(
          h4("No se encontró el archivo de datos pre-procesados"),
          p(
            "Este dashboard carga los resultados exportados desde tu notebook de Google Colab ",
            "para iniciar en pocos segundos sin re-entrenar los modelos."
          ),
          tags$ol(
            tags$li("Abrí tu notebook en Google Colab y ejecutá todas las celdas (0 a 3)."),
            tags$li("Ejecutá la celda final de la sección ", tags$strong("5. Exportación de Datos para el Dashboard Shiny"), "."),
            tags$li("Descargá ", tags$code("dashboard_data.rds"), " desde el panel de archivos de Colab."),
            tags$li("Guardalo en ", tags$code("data/dashboard_data.rds"), " dentro de este proyecto y recargá la app.")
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

  ui <- page_navbar(
    title = "Energía Mundial 1971–2024 | TPI",
    theme = tema_app,
    fillable = FALSE,

    # =========================================================================
    # TAB 1: RESUMEN & EDA
    # =========================================================================
    nav_panel(
      title = "Resumen & EDA",
      layout_sidebar(
        sidebar = sidebar(
          width = 300,
          title = "Filtros Exploratorios",
          sliderInput(
            "rango_anios",
            "Rango de años:",
            min = anio_min,
            max = anio_max,
            value = c(anio_min, anio_max),
            sep = ""
          ),
          selectizeInput(
            "productos_eda",
            "Productos energéticos:",
            choices = productos_disp,
            selected = productos_disp,
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          ),
          selectInput(
            "pais_eda",
            "País / Región (Evolución):",
            choices = c("Todos (Agregado Mundial)" = "__ALL__", paises_disp),
            selected = "__ALL__"
          ),
          hr(),
          sliderInput(
            "anio_top",
            "Año para Top Países:",
            min = anio_min,
            max = anio_max,
            value = anio_max,
            step = 1,
            sep = ""
          ),
          sliderInput(
            "top_n",
            "Cantidad de países en Top:",
            min = 5,
            max = 20,
            value = 10,
            step = 1
          ),
          checkboxInput(
            "escala_log",
            "Escala logarítmica en Boxplot",
            value = TRUE
          )
        ),
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          value_box(
            title = "Registros de Producción",
            value = fmt_int(nrow(datos$produccion)),
            theme = "primary",
            p(paste0("Muestra limpia sin agregados globales"))
          ),
          value_box(
            title = "Países Analizados",
            value = fmt_int(length(paises_disp)),
            theme = "info",
            p("Naciones reales con registros históricos")
          ),
          value_box(
            title = "Período Histórico",
            value = paste0(anio_min, "–", anio_max),
            theme = "secondary",
            p(paste0(length(anios_disp), " años cubiertos"))
          ),
          value_box(
            title = "Mejor Modelo (Test R²)",
            value = paste0(fmt_num(mejor_modelo_row$R2_Test * 100, 1), "%"),
            theme = "success",
            p(mejor_modelo_row$Modelo)
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Evolución de la Producción Energética por Producto"),
          card_body(plotlyOutput("plot_evolucion", height = "380px"))
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            full_screen = TRUE,
            card_header("Top Países Productores"),
            card_body(plotlyOutput("plot_top_paises", height = "380px"))
          ),
          card(
            full_screen = TRUE,
            card_header("Distribución y Valores Atípicos por Producto"),
            card_body(plotlyOutput("plot_boxplot", height = "380px"))
          )
        ),
        card(
          card_header("Resumen de Limpieza y Calidad de Datos"),
          card_body(
            layout_columns(
              col_widths = c(4, 8),
              div(
                tags$ul(
                  tags$li(tags$strong("Filas duplicadas detectadas: "), datos$calidad$duplicados),
                  tags$li(
                    tags$strong("Marcadores especiales convertidos a NA: "),
                    paste(datos$calidad$marcadores_na, collapse = ", ")
                  ),
                  tags$li(
                    tags$strong("Producción negativa: "),
                    "valores estrictamente negativos corregidos a 0."
                  ),
                  tags$li(
                    tags$strong("Unidades y alcance: "),
                    "Producción primaria expresada íntegramente en PJ (Petajulios); excluidos 10 agregados regionales/mundiales y 3 productos redundantes o en cero (Total, Electricidad, Productos petrolíferos)."
                  ),
                  tags$li(
                    tags$strong("Mediana vs Media global: "),
                    fmt_num(datos$stats_objetivo$Mediana, 2),
                    " vs ",
                    fmt_num(datos$stats_objetivo$Media, 1),
                    " (asimetría positiva extrema)."
                  )
                )
              ),
              DTOutput("tabla_nas")
            )
          )
        )
      )
    ),

    # =========================================================================
    # TAB 2: APRENDIZAJE SUPERVISADO
    # =========================================================================
    nav_panel(
      title = "Aprendizaje Supervisado",
      uiOutput("cards_modelos_sup"),
      card(
        card_body(
          class = "py-2",
          p(
            class = "mb-0",
            tags$strong("Partición Train / Test: "),
            fmt_int(datos$split_info$n_train), " registros de entrenamiento (",
            round(datos$split_info$prop_train * 100), "%) y ",
            fmt_int(datos$split_info$n_test), " de prueba (",
            round(datos$split_info$prop_test * 100), "%). ",
            tags$strong("Intersección Train/Test: "), datos$split_info$coincidencias,
            " (sin fuga de datos). ",
            tags$strong("R² ajustado en Train (Regresión Lineal): "),
            fmt_num(datos$split_info$lm_adj_r2_train, 4), "."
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
              "metrica_sup",
              label = NULL,
              choices = c("R² en Test" = "R2_Test", "RMSE en Test" = "RMSE"),
              selected = "R2_Test",
              inline = TRUE
            )
          ),
          card_body(plotlyOutput("plot_comparativa_sup", height = "340px"))
        ),
        card(
          full_screen = TRUE,
          card_header("Tabla Comparativa e Importancia de Variables (Random Forest)"),
          card_body(
            DTOutput("tabla_modelos"),
            br(),
            plotlyOutput("plot_rf_imp", height = "200px")
          )
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Diagnóstico en Conjunto de Prueba (Test): Real vs Predicho y Residuos"),
        card_body(
          layout_columns(
            col_widths = c(4, 4, 4),
            selectInput(
              "modelo_diag",
              "Modelo a diagnosticar:",
              choices = modelos_disponibles,
              selected = "boosting"
            ),
            selectInput(
              "producto_diag",
              "Filtrar por producto:",
              choices = c("Todos" = "__ALL__", productos_disp),
              selected = "__ALL__"
            ),
            div(
              class = "pt-4 text-muted small",
              "Si la muestra filtrada supera los 3.000 puntos, se grafica una submuestra reproducible de 3.000 registros."
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            plotlyOutput("plot_real_pred", height = "360px"),
            plotlyOutput("plot_residuos", height = "360px")
          )
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Simulador de Predicción en Vivo (Gradient Boosting)"),
        card_body(
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            selectInput("sim_pais", "País:", choices = paises_disp, selected = paises_disp[1]),
            selectInput("sim_producto", "Producto:", choices = productos_disp, selected = productos_disp[1]),
            sliderInput(
              "sim_anio",
              "Año a predecir:",
              min = anio_min,
              max = 2030,
              value = min(2025, 2030),
              step = 1,
              sep = ""
            ),
            uiOutput("sim_resultado_box")
          ),
          plotlyOutput("plot_simulador", height = "320px")
        )
      )
    ),

    # =========================================================================
    # TAB 3: NO SUPERVISADO (PCA & K-MEANS)
    # =========================================================================
    nav_panel(
      title = "No Supervisado (PCA & K-Means)",
      layout_sidebar(
        sidebar = sidebar(
          width = 290,
          title = "Parámetros PCA & Clustering",
          sliderInput(
            "k_clusters",
            "Número de Clusters (k):",
            min = 2,
            max = 8,
            value = 4,
            step = 1
          ),
          selectInput("pc_x", "Eje X (PCA):", choices = pc_choices, selected = "PC1"),
          selectInput("pc_y", "Eje Y (PCA):", choices = pc_choices, selected = if ("PC2" %in% pc_choices) "PC2" else "PC1"),
          checkboxInput("mostrar_loadings", "Mostrar vectores de carga (loadings)", value = TRUE),
          hr(),
          p(
            class = "small text-muted",
            "El clustering K-Means se recalcula en vivo sobre la matriz escalada de ",
            nrow(datos$matriz_escalada), " países reales al cambiar k."
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            full_screen = TRUE,
            card_header("Scree Plot - Varianza Explicada (PCA)"),
            card_body(plotlyOutput("plot_scree", height = "320px"))
          ),
          card(
            full_screen = TRUE,
            card_header("Método del Codo (WSS)"),
            card_body(plotlyOutput("plot_codo", height = "320px"))
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Biplot Interactivo PCA + Segmentación K-Means"),
          card_body(plotlyOutput("plot_biplot_clusters", height = "460px"))
        ),
        layout_columns(
          col_widths = c(7, 5),
          card(
            full_screen = TRUE,
            card_header("Perfil Promedio de Producción por Cluster"),
            card_body(DTOutput("tabla_perfil_clusters"))
          ),
          card(
            full_screen = TRUE,
            card_header("Composición Geopolítica de los Clusters"),
            card_body(DTOutput("tabla_paises_clusters"))
          )
        )
      )
    ),

    # =========================================================================
    # TAB 4: CONCLUSIONES & DATOS
    # =========================================================================
    nav_panel(
      title = "Conclusiones & Datos",
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Conclusiones — Aprendizaje Supervisado"),
          card_body(
            tags$ul(
              tags$li(
                tags$strong("Superación de la linealidad: "),
                "La regresión lineal baseline resultó insuficiente (R² ≈ 0,359) por la asimetría extrema entre superproductores y el resto del mundo."
              ),
              tags$li(
                tags$strong("Modelos basados en árboles: "),
                "El árbol de decisión mejoró el ajuste (R² ≈ 0,886), Random Forest obtuvo R² ≈ 0,501 (penalizado por mtry = 1 al tener solo 3 predictores) y ",
                tags$strong("Gradient Boosting (GBM)"),
                " alcanzó el mejor desempeño en Test (R² = ",
                fmt_num(mejor_modelo_row$R2_Test, 3),
                ", RMSE = ",
                fmt_num(mejor_modelo_row$RMSE, 1),
                ")."
              ),
              tags$li(
                tags$strong("Capacidad de generalización: "),
                "Los ensambles capturaron las interacciones entre País, Producto y Año sin fuga de datos (11.607 train / 2.902 test)."
              )
            )
          )
        ),
        card(
          card_header("Conclusiones — Aprendizaje No Supervisado"),
          card_body(
            tags$ul(
              tags$li(
                tags$strong("Reducción dimensional (PCA): "),
                "Sobre los 51 países reales y 6 fuentes primarias, PC1 (57,8%) y PC2 (18,6%) retienen el 76,4% de la varianza, y las tres primeras componentes alcanzan el 92,8%."
              ),
              tags$li(
                tags$strong("Escala vs composición: "),
                "PC1 separa el volumen absoluto de producción; PC2 contrasta el peso conjunto de Carbón y Renovables frente a matrices con mayor peso de Nuclear, Gas y Calor; PC3 (16,5%) está dominado por Calor."
              ),
              tags$li(
                tags$strong("Segmentación K-Means (k = 4): "),
                "Aísla a EE. UU. (1) y China (1), identifica un bloque de 5 países con peso en Calor, Renovables y Nuclear (Brasil, Bélgica, Lituania, Suecia y Ucrania) y agrupa a los 44 países restantes de escala moderada."
              )
            )
          )
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Explorador Interactivo de Datos Limpios (Producción)"),
        card_body(
          layout_columns(
            col_widths = c(4, 4, 4),
            selectInput("exp_pais", "País:", choices = c("Todos" = "__ALL__", paises_disp), selected = "__ALL__"),
            selectInput("exp_producto", "Producto:", choices = c("Todos" = "__ALL__", productos_disp), selected = "__ALL__"),
            div(
              class = "pt-4",
              downloadButton("descargar_csv", "Descargar CSV filtrado", class = "btn-primary")
            )
          ),
          DTOutput("tabla_explorador")
        )
      )
    )
  )

  # ---------------------------------------------------------------------------
  # Server
  # ---------------------------------------------------------------------------
  server <- function(input, output, session) {

    # --- TAB 1: EDA ---
    datos_eda_filtrados <- reactive({
      req(input$rango_anios)
      df <- datos$produccion %>%
        filter(
          Anio >= input$rango_anios[1],
          Anio <= input$rango_anios[2]
        )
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

      titulo_pais <- if (input$pais_eda == "__ALL__") "Mundial (países filtrados)" else input$pais_eda

      p <- ggplot(df_agg, aes(x = Anio, y = Total_Produccion, color = Producto)) +
        geom_line(linewidth = 0.9) +
        scale_y_continuous(labels = label_comma()) +
        labs(
          title = paste("Producción Energética —", titulo_pais),
          x = "Año",
          y = "Producción (PJ / GWh según producto)",
          color = "Producto"
        ) +
        theme_minimal()

      ggplotly(p) %>%
        layout(legend = list(orientation = "h", y = -0.22))
    })

    output$plot_top_paises <- renderPlotly({
      df <- datos$produccion %>%
        filter(Anio == input$anio_top)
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
        slice_head(n = input$top_n)

      p <- ggplot(top_df, aes(x = reorder(Pais, Produccion_Total), y = Produccion_Total, fill = Produccion_Total)) +
        geom_col() +
        coord_flip() +
        scale_y_continuous(labels = label_comma()) +
        scale_fill_gradient(low = "#56B4E9", high = "#0B4F6C") +
        labs(
          title = paste("Top", input$top_n, "Países en", input$anio_top),
          x = NULL,
          y = "Producción Total"
        ) +
        theme_minimal() +
        theme(legend.position = "none")

      ggplotly(p)
    })

    output$plot_boxplot <- renderPlotly({
      df <- datos_eda_filtrados()
      if (isTRUE(input$escala_log)) {
        df <- df %>% filter(Valor > 0)
      }
      validate(need(nrow(df) > 0, "No hay valores positivos para mostrar con estos filtros."))

      p <- ggplot(df, aes(x = reorder(Producto, Valor, FUN = median), y = Valor, fill = Producto)) +
        geom_boxplot(outlier.alpha = 0.35, outlier.size = 1) +
        labs(
          x = NULL,
          y = if (isTRUE(input$escala_log)) "Producción (Escala Log10)" else "Producción"
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 30, hjust = 1),
          legend.position = "none"
        )

      if (isTRUE(input$escala_log)) {
        p <- p + scale_y_log10(labels = label_comma())
      } else {
        p <- p + scale_y_continuous(labels = label_comma())
      }

      ggplotly(p)
    })

    output$tabla_nas <- renderDT({
      datatable(
        datos$calidad$resumen_nas %>% head(15),
        options = list(pageLength = 5, dom = "tp", scrollX = TRUE),
        rownames = FALSE
      )
    })

    # --- TAB 2: APRENDIZAJE SUPERVISADO ---
    output$cards_modelos_sup <- renderUI({
      comp <- datos$comparativa_final
      best_name <- mejor_modelo_row$Modelo[1]

      cols <- lapply(seq_len(nrow(comp)), function(i) {
        fila <- comp[i, ]
        es_mejor <- identical(fila$Modelo, best_name)
        value_box(
          title = fila$Modelo,
          value = paste0("R² = ", fmt_num(fila$R2_Test, 3)),
          theme = if (es_mejor) "success" else "light",
          p(paste0("RMSE: ", fmt_num(fila$RMSE, 1)))
        )
      })
      layout_columns(col_widths = rep(3, nrow(comp)), !!!cols)
    })

    output$plot_comparativa_sup <- renderPlotly({
      comp <- datos$comparativa_final
      metrica <- input$metrica_sup
      etiqueta <- if (metrica == "R2_Test") "R² en Test (mayor es mejor)" else "RMSE en Test (menor es mejor)"

      df_plot <- comp %>%
        mutate(Valor_Metrica = .data[[metrica]])

      p <- ggplot(df_plot, aes(x = reorder(Modelo, Valor_Metrica), y = Valor_Metrica, fill = Modelo)) +
        geom_col(width = 0.6) +
        scale_fill_manual(values = c(
          "Regresión Lineal Baseline" = "#E69F00",
          "Árbol de Decisión" = "#009E73",
          "Random Forest" = "#0072B2",
          "Gradient Boosting" = "#CC79A7"
        )) +
        scale_y_continuous(labels = label_comma()) +
        labs(x = NULL, y = etiqueta) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 15, hjust = 1),
          legend.position = "none"
        )

      ggplotly(p)
    })

    output$tabla_modelos <- renderDT({
      comp <- datos$comparativa_final %>%
        mutate(
          RMSE = round(RMSE, 2),
          R2_Test = round(R2_Test, 4)
        )
      datatable(comp, options = list(dom = "t", pageLength = 5), rownames = FALSE)
    })

    output$plot_rf_imp <- renderPlotly({
      imp <- datos$rf_importance
      validate(need(!is.null(imp) && nrow(imp) > 0, "Sin datos de importancia de variables."))

      p <- ggplot(imp, aes(x = reorder(Variable, Importancia), y = Importancia, fill = Importancia)) +
        geom_col() +
        coord_flip() +
        scale_y_continuous(labels = label_comma()) +
        scale_fill_gradient(low = "#56B4E9", high = "#0B4F6C") +
        labs(title = "Importancia de Variables (Random Forest)", x = NULL, y = "Impurity") +
        theme_minimal() +
        theme(legend.position = "none")

      ggplotly(p)
    })

    diag_data <- reactive({
      df <- datos$test_predicciones
      if (!is.null(input$producto_diag) && input$producto_diag != "__ALL__") {
        df <- df %>% filter(Producto == input$producto_diag)
      }
      pred_col <- paste0("pred_", input$modelo_diag)
      df <- df %>%
        mutate(
          Predicho = .data[[pred_col]],
          Residuo = Real - Predicho
        ) %>%
        filter(!is.na(Real), !is.na(Predicho))
      df
    })

    output$plot_real_pred <- renderPlotly({
      df <- diag_data()
      validate(need(nrow(df) > 0, "No hay observaciones para diagnosticar."))

      subtitulo <- "Conjunto completo filtrado"
      if (nrow(df) > 3000) {
        set.seed(42)
        df <- df %>% slice_sample(n = 3000)
        subtitulo <- "Muestra reproducible de 3.000 puntos"
      }

      rango <- range(c(df$Real, df$Predicho), na.rm = TRUE)

      plot_ly(
        df,
        x = ~Real,
        y = ~Predicho,
        type = "scatter",
        mode = "markers",
        marker = list(size = 5, opacity = 0.45, color = "#0B4F6C"),
        text = ~paste0(Pais, "<br>", Producto, " (", Anio, ")<br>Real: ", fmt_num(Real, 1), "<br>Predicho: ", fmt_num(Predicho, 1)),
        hoverinfo = "text"
      ) %>%
        add_segments(
          x = rango[1], xend = rango[2],
          y = rango[1], yend = rango[2],
          line = list(color = "#D55E00", dash = "dash"),
          inherit = FALSE,
          showlegend = FALSE
        ) %>%
        layout(
          title = list(text = paste0("Real vs Predicho (", subtitulo, ")"), font = list(size = 13)),
          xaxis = list(title = "Valor Real"),
          yaxis = list(title = "Valor Predicho")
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
        marker = list(color = "#01BAEF", line = list(color = "#0B4F6C", width = 0.5))
      ) %>%
        layout(
          title = list(text = "Distribución de Residuos (Real - Predicho)", font = list(size = 13)),
          xaxis = list(title = "Residuo"),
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
      if (is.na(val)) {
        return(value_box(title = "Predicción GBM", value = "N/D", theme = "warning"))
      }
      value_box(
        title = paste("Predicción", input$sim_anio),
        value = fmt_num(val, 1),
        theme = "primary",
        p("Estimación Gradient Boosting")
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
            data = hist_df,
            x = ~Anio,
            y = ~Valor,
            type = "scatter",
            mode = "lines+markers",
            name = "Histórico real",
            line = list(color = "#0B4F6C"),
            marker = list(color = "#0B4F6C", size = 5)
          )
      }
      if (!is.na(pred_val)) {
        plt <- plt %>%
          add_trace(
            x = input$sim_anio,
            y = pred_val,
            type = "scatter",
            mode = "markers",
            name = "Predicción GBM",
            marker = list(color = "#D55E00", size = 13, symbol = "diamond")
          )
      }
      plt %>%
        layout(
          title = paste(input$sim_pais, "—", input$sim_producto),
          xaxis = list(title = "Año"),
          yaxis = list(title = "Producción")
        )
    })

    # --- TAB 3: NO SUPERVISADO ---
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
        add_bars(y = ~Varianza, name = "Varianza (%)", marker = list(color = "#0B4F6C")) %>%
        add_trace(
          y = ~Acumulada,
          name = "Acumulada (%)",
          type = "scatter",
          mode = "lines+markers",
          line = list(color = "#D55E00"),
          marker = list(color = "#D55E00")
        ) %>%
        layout(
          xaxis = list(title = "Componente Principal"),
          yaxis = list(title = "% de Varianza Explicada"),
          legend = list(orientation = "h", y = -0.2)
        )
    })

    output$plot_codo <- renderPlotly({
      df_el <- datos$df_elbow
      sel <- df_el %>% filter(k == input$k_clusters)

      plot_ly(df_el, x = ~k, y = ~WSS, type = "scatter", mode = "lines+markers",
              name = "WSS", line = list(color = "#0072B2"), marker = list(size = 8, color = "#0072B2")) %>%
        add_trace(
          data = sel, x = ~k, y = ~WSS, type = "scatter", mode = "markers",
          name = paste("k =", input$k_clusters),
          marker = list(size = 14, color = "#D55E00", symbol = "circle-open", line = list(width = 3))
        ) %>%
        layout(
          xaxis = list(title = "Número de Clusters (k)", dtick = 1),
          yaxis = list(title = "Suma de Cuadrados Intra-grupo (WSS)"),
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

      # Agregar producción media total para tooltip informativo
      if ("Total" %in% colnames(datos$matriz_paises)) {
        prod_tot <- datos$matriz_paises %>% select(Pais, Total)
      } else {
        prod_tot <- datos$matriz_paises %>%
          mutate(Total = rowSums(across(where(is.numeric)), na.rm = TRUE)) %>%
          select(Pais, Total)
      }
      scores <- scores %>% left_join(prod_tot, by = "Pais")

      var_exp <- (pca$sdev^2) / sum(pca$sdev^2)
      idx_x <- match(input$pc_x, colnames(pca$x))
      idx_y <- match(input$pc_y, colnames(pca$x))

      scores$X_val <- scores[[input$pc_x]]
      scores$Y_val <- scores[[input$pc_y]]

      plt <- plot_ly(
        scores,
        x = ~X_val,
        y = ~Y_val,
        color = ~Cluster,
        type = "scatter",
        mode = "markers+text",
        text = ~Pais,
        textposition = "top center",
        textfont = list(size = 10),
        marker = list(size = 9, opacity = 0.85),
        hovertext = ~paste0(
          "<b>", Pais, "</b><br>",
          Cluster, "<br>",
          input$pc_x, ": ", fmt_num(X_val, 2), "<br>",
          input$pc_y, ": ", fmt_num(Y_val, 2),
          ifelse(is.na(Total), "", paste0("<br>Media Total: ", fmt_num(Total, 1)))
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
            line = list(color = "rgba(211, 84, 0, 0.65)", width = 1.8)
          )
        })

        plt <- plt %>%
          add_annotations(
            x = rot[[input$pc_x]] * mult,
            y = rot[[input$pc_y]] * mult,
            text = rot$Variable,
            showarrow = FALSE,
            font = list(color = "#D35400", size = 10),
            xanchor = "left"
          ) %>%
          layout(shapes = shapes_list)
      }

      plt %>%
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

    # --- TAB 4: EXPLORADOR DE DATOS ---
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
      datatable(
        datos_explorador(),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })

    output$descargar_csv <- downloadHandler(
      filename = function() {
        paste0("energia_mundial_filtrado_", Sys.Date(), ".csv")
      },
      content = function(file) {
        write.csv(datos_explorador(), file, row.names = FALSE)
      }
    )
  }

  shinyApp(ui, server)
}
