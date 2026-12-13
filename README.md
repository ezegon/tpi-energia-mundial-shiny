# Dashboard Shiny — Producción de Energía Mundial (1971–2024)

Webapp interactiva en **R + Shiny (`bslib` + `plotly` + `DT`)** para presentar el Trabajo Práctico Integrador (TPI) de Inteligencia Artificial Aplicada (IAA), equivalente a un dashboard de Streamlit pero 100% en R.

## Estructura del proyecto

- `app.R`: aplicación Shiny con 4 pestañas (`Resumen & EDA`, `Aprendizaje Supervisado`, `No Supervisado (PCA & K-Means)`, `Conclusiones & Datos`).
- `export_from_colab.R`: script para ejecutar en Google Colab al final del notebook y generar `dashboard_data.rds`.
- `generate_manifest.R`: script para generar `manifest.json` (requerido por Posit Connect Cloud al desplegar desde GitHub).
- `data/dashboard_data.rds`: datos y modelos pre-procesados exportados desde Colab (debés colocarlo aquí antes de publicar).

---

## Cómo publicarlo gratis en Posit Connect Cloud

### Paso 1: Exportar los datos desde tu Colab
1. Abrí tu notebook en Google Colab y ejecutá **todas las celdas** (desde la sección `0` hasta la `3`).
2. Al final del notebook ya tenés agregada la sección **`5. Exportación de Datos para el Dashboard Shiny`**. Ejecutá esa celda.
3. En el panel izquierdo de Colab (**Archivos**), descargá el archivo `dashboard_data.rds`.
4. Guardalo dentro de este proyecto en:
   ```
   data/dashboard_data.rds
   ```

### Paso 2: Generar `manifest.json`
Posit Connect Cloud usa `manifest.json` para saber qué paquetes de R instalar.

- **Opción A — Directamente en Colab (sin instalar R en tu PC):**
  1. Subí `app.R` y `generate_manifest.R` a la carpeta de archivos de Colab (o creá una celda temporal).
  2. Ejecutá en una celda de R en Colab:
     ```r
     source("generate_manifest.R")
     ```
  3. Descargá el `manifest.json` generado y guardalo en la raíz de este proyecto (junto a `app.R`).

- **Opción B — Si tenés R instalado localmente:**
  ```bash
  Rscript generate_manifest.R
  ```

### Paso 3: Subir a un repositorio público de GitHub
Asegurate de subir (hacer commit y push) estos archivos:
- `app.R`
- `manifest.json`
- `data/dashboard_data.rds`

```bash
git init
git add app.R manifest.json data/dashboard_data.rds .gitignore README.md
git commit -m "Dashboard Shiny TPI Energia Mundial"
git branch -M main
git remote add origin https://github.com/TU_USUARIO/TU_REPO.git
git push -u origin main
```

### Paso 4: Publicar en Posit Connect Cloud (Gratis)
1. Entrá a [connect.posit.cloud](https://connect.posit.cloud/) e iniciá sesión con tu cuenta de **GitHub**.
2. Hacé clic en **Publish** → **Select GitHub Repository**.
3. Elegí tu repositorio, la rama `main` y como archivo principal `app.R`.
4. Hacé clic en **Publish** y esperá unos minutos a que construya el entorno. ¡Listo! Te va a dar una URL pública para tu presentación.
