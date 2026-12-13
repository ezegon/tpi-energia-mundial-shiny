# =============================================================================
# EXPORTACIÓN DE DATOS Y MODELOS PARA EL DASHBOARD SHINY (TPI)
# Ejecutar este bloque en Google Colab DESPUÉS de correr todas las celdas (0 a 3)
# =============================================================================

objetos_requeridos <- c(
  "df_produccion", "resumen_nas", "cantidad_duplicados",
  "tamanio_muestra", "n_train", "n_test", "prop_train", "prop_test",
  "coincidencias", "stats_objetivo", "comparativa_final", "summary_modelo",
  "df_test_completo", "real", "predicciones", "pred_arbol", "pred_rf",
  "pred_boosting", "rf_modelo", "boosting_modelo", "num_arboles_optimo",
  "df_train_gbm", "matriz_paises", "columnas_filtradas",
  "matriz_escalada", "pca_resultado", "df_elbow"
)

faltantes_obj <- objetos_requeridos[!sapply(objetos_requeridos, exists)]
if (length(faltantes_obj) > 0) {
  stop(
    "Faltan objetos en el entorno de Colab. Ejecutá todas las celdas anteriores primero. Faltantes: ",
    paste(faltantes_obj, collapse = ", ")
  )
}

# 1. Filtrar países reales (sin agregados regionales/mundiales) y fuentes primarias para el dashboard
agregados_excl <- if (exists("agregados_a_excluir")) {
  agregados_a_excluir
} else {
  c(
    "OCDE Total", "No-OCDE Total", "Africa",
    "No-OCDE Americas", "No-OCDE Asia (incluye China)",
    "No-OCDE Europa y Eurasia", "Medio Oriente",
    "IEA Total", "IEA and Accession/Association countries", "Mundo"
  )
}

productos_excl <- if (exists("productos_a_excluir")) {
  productos_a_excluir
} else {
  c("Total", "Electricidad", "Productos petrolíferos")
}

produccion_limpia <- df_produccion %>%
  filter(!Pais %in% agregados_excl, !Producto %in% productos_excl) %>%
  select(Pais, Producto, Unidad, Anio, Valor) %>%
  arrange(Pais, Producto, Anio)

# 2. Empaquetar predicciones en Test para gráficos de diagnóstico
test_predicciones <- df_test_completo %>%
  select(Pais, Producto, Anio) %>%
  mutate(
    Real = as.numeric(real),
    pred_lm = as.numeric(predicciones),
    pred_arbol = as.numeric(pred_arbol),
    pred_rf = as.numeric(pred_rf),
    pred_boosting = as.numeric(pred_boosting)
  )

# 3. Importancia de variables de Random Forest
imp_vec <- ranger::importance(rf_modelo)
rf_importance <- data.frame(
  Variable = names(imp_vec),
  Importancia = as.numeric(imp_vec),
  stringsAsFactors = FALSE
)

# 4. Empaquetar todo en un único objeto .rds liviano y rápido
dashboard_data <- list(
  produccion = produccion_limpia,
  calidad = list(
    duplicados = cantidad_duplicados,
    marcadores_na = c("..", "<<", "c"),
    resumen_nas = resumen_nas
  ),
  stats_objetivo = stats_objetivo,
  split_info = list(
    tamanio_muestra = tamanio_muestra,
    n_train = n_train,
    n_test = n_test,
    prop_train = prop_train,
    prop_test = prop_test,
    coincidencias = nrow(coincidencias),
    lm_adj_r2_train = summary_modelo$adj.r.squared
  ),
  comparativa_final = comparativa_final,
  rf_importance = rf_importance,
  test_predicciones = test_predicciones,
  boosting_modelo = boosting_modelo,
  num_arboles_optimo = num_arboles_optimo,
  gbm_levels = list(
    Producto = levels(df_train_gbm$Producto),
    Pais = levels(df_train_gbm$Pais)
  ),
  matriz_paises = matriz_paises,
  columnas_filtradas = columnas_filtradas,
  matriz_escalada = matriz_escalada,
  pca_resultado = pca_resultado,
  df_elbow = df_elbow
)

saveRDS(dashboard_data, "dashboard_data.rds", compress = "xz")

tamano_mb <- round(file.info("dashboard_data.rds")$size / (1024^2), 2)
cat("✔ Archivo 'dashboard_data.rds' generado con éxito (", tamano_mb, " MB).\n", sep = "")
cat("  - Registros de producción:", nrow(produccion_limpia), "\n")
cat("  - Países en PCA/Clustering:", nrow(matriz_paises), "\n")
cat("  - Modelos en comparativa:\n")
print(comparativa_final)
cat("\nSiguiente paso: descargá 'dashboard_data.rds' desde el panel lateral de Archivos de Colab\n")
cat("y guardalo en 'data/dashboard_data.rds' dentro de tu repositorio del dashboard.\n")
