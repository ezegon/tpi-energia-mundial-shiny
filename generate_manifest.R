# =============================================================================
# GENERAR manifest.json PARA POSIT CONNECT CLOUD
# Ejecutar en la carpeta raíz del proyecto (donde está app.R)
# =============================================================================

# En Linux, configurar Posit Package Manager (binarios precompilados) para instalar rápido
if (Sys.info()[["sysname"]] == "Linux") {
  codename <- tryCatch({
    os_rel <- readLines("/etc/os-release", warn = FALSE)
    line <- grep("^VERSION_CODENAME=", os_rel, value = TRUE)[1]
    sub("^VERSION_CODENAME=", "", gsub('"', "", line))
  }, error = function(e) "")

  if (nzchar(codename)) {
    options(repos = c(
      CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/latest")
    ))
  } else {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
} else {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

paquetes_app <- c(
  "shiny", "bslib", "dplyr", "tidyr", "ggplot2",
  "plotly", "DT", "scales", "gbm", "rsconnect"
)

faltantes <- paquetes_app[!sapply(paquetes_app, requireNamespace, quietly = TRUE)]
if (length(faltantes) > 0) {
  cat("Instalando paquetes faltantes:", paste(faltantes, collapse = ", "), "\n")
  install.packages(faltantes)
}

if (!file.exists("app.R")) {
  stop("No se encontró 'app.R' en el directorio actual: ", getwd())
}

rsconnect::writeManifest(appDir = ".", appPrimaryDoc = "app.R")

if (file.exists("manifest.json")) {
  cat("✔ 'manifest.json' generado correctamente en", getwd(), "\n")
  cat("Subí 'app.R', 'manifest.json' y 'data/dashboard_data.rds' a tu repo público de GitHub.\n")
} else {
  stop("No se pudo generar 'manifest.json'.")
}
