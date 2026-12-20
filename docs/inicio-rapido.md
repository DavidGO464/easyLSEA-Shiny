# Primeros pasos con easyLSEA Shiny

[English README](../README.md) · [Paquete de R](https://github.com/DavidGO464/easyLSEA)

## Ejecuta la aplicación en tu equipo

Descarga el [repositorio en ZIP](https://github.com/DavidGO464/easyLSEA-Shiny/archive/refs/heads/main.zip) y descomprímelo. Abre una sesión nueva de R y usa como directorio de trabajo la carpeta que contiene `app.R`.

Instala las dependencias una sola vez. Este código instala la versión 0.3.1 de easyLSEA que se probó con la aplicación.

```r
install.packages(c(
  "BiocManager", "remotes", "shiny", "bslib", "DT", "htmltools", "ggplot2",
  "scales", "jsonlite", "zip", "withr", "digest", "ggrepel", "ragg",
  "colourpicker", "openxlsx", "knitr", "rmarkdown"
))
BiocManager::install(c("limma", "fgsea"), ask = FALSE, update = FALSE)
remotes::install_github(
  "DavidGO464/easyLSEA@20a77dfafd2ff6ae05d1fb7ddde8710ba4b0303c",
  upgrade = "never"
)
```

Para abrir la aplicación, ejecuta el siguiente bloque desde la misma carpeta.

```r
stopifnot(as.character(packageVersion("easyLSEA")) == "0.3.1")
shiny::runApp(".", launch.browser = TRUE)
```

## Prueba las muestras simuladas

1. Selecciona **Español** antes de comenzar. Cambiar de idioma reinicia la sesión.
2. En **Datos**, elige **Muestras simuladas** y pulsa **Ejecutar análisis**. El ejemplo incluye 60 lípidos y 12 muestras.
3. En **Resultados LSEA**, consulta la tasa de falsos descubrimientos (FDR) por clase. Para estas muestras, la prueba principal es CAMERA.
4. En **Gráficos de cadena**, compara los mapas de calor de TG y Cer. Cada celda resume los cambios de los lípidos que contienen esa cadena. Consulta **Estructura y QC** para ver las pruebas de tendencia.

![Mapas de calor de TG y Cer con datos simulados](tg-cer.png)

## Reproduce el análisis

En **Código R**, descarga **Código y datos (.zip)**. Extrae el ZIP, abre R en la carpeta extraída y ejecuta `source("reproduce.R")`. Para guardar las figuras personalizadas, usa **Exportar**.

El ZIP contiene los datos de entrada. Si trabajas con datos restringidos, ejecuta la aplicación localmente y conserva el ZIP en un lugar privado.
