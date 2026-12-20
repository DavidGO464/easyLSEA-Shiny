<img src="www/logo.png" align="right" width="105" alt="easyLSEA logo">

# easyLSEA Shiny

Explore lipid set enrichment and fatty acyl chain patterns in a bilingual Shiny interface. The [easyLSEA R package](https://github.com/DavidGO464/easyLSEA) runs the statistical analysis. This repository contains the app (UI11), which requires **easyLSEA 0.3.1**.

[Package on CRAN](https://cran.r-project.org/package=easyLSEA) · [Report an app issue](https://github.com/DavidGO464/easyLSEA-Shiny/issues) · [Español](#inicio-rápido)

## Try the app

Select **Synthetic samples** and click **Run analysis**. The example contains 60 lipids measured in 12 simulated samples. Open **LSEA results** to inspect the class-level FDR. In **Chain plots**, select TG and compare it with Cer. The heatmap and chain trends answer different questions from the class-level test.

| Input | Primary enrichment test | Additional analyses |
| --- | --- | --- |
| Normalized log2 abundances and sample metadata | CAMERA | KS, fgsea or both |
| Differential table with lipid names and log2 fold changes | Selected test, initially fgsea when both are run | The other test, if selected |

- **Structure & QC** shows annotation, exclusions, structural sets and chain trends.
- **Distribution** can highlight every set passing KS, every set passing fgsea, or their intersection. Highlighting leaves primary calls unchanged.
- **Chain plots** can filter displayed cells by cumulative frequency or relative signal. Cell means use equal weights per chain occurrence by default. Heatmap colors describe changes in the parent lipids.
- **R code** provides the analysis call and a ZIP with prepared inputs and session information. Use **Export** for customized figures.

## Example plots

![TG and Cer chain heatmaps from simulated samples](docs/tg-cer.png)

**Chain coverage.** Each panel retains at least 95% of the relative signal attributed to chain occurrences in that class. The cell color shows the mean log2 fold change. All observations remain in the analysis.

![Distributions of log2 fold changes by lipid class with KS highlighting](docs/distribution-ks.png)

**Lipid classes.** In Example 1 the boxes highlight all classes passing KS at FDR < 0.05. The primary test is fgsea. LPE passes KS alone, as shown by its blue points.

## Run locally

Download the repository and extract it. Open R in the folder containing `app.R`. The interface was tested with R 4.5. Start with a fresh R session. Install the dependencies once.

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

Run the app from that folder.

```r
stopifnot(as.character(packageVersion("easyLSEA")) == "0.3.1")
shiny::runApp(".", launch.browser = TRUE)
```

Use the templates under **My samples** for the abundance matrix and metadata. Sample names must match across files. The two group labels must match the case and reference settings. Choose your language before starting because switching languages resets the session.

**Privacy.** Use a local session for restricted data. Downloaded analysis bundles contain the input data. Keep them private and use synthetic examples when reporting issues.

## Inicio rápido

Instala las dependencias y ejecuta el código anterior desde la carpeta que contiene `app.R`. Selecciona **Español** antes de comenzar. En **Datos**, elige **Muestras simuladas** y pulsa **Ejecutar análisis**. Consulta las tablas en **Resultados LSEA**, las tendencias en **Estructura y QC** y las figuras en **Gráficos de cadena**.

Para repetir el análisis, descarga **Código y datos** desde **Código R** y ejecuta `reproduce.R` en la carpeta extraída. El ZIP contiene tus datos de entrada. Consérvalo en privado.

## Citation and credits

- David Guardamino Ojeda. [easyLSEA](https://doi.org/10.32614/CRAN.package.easyLSEA).
- Examples 1 and 2 are differential results from the murine serum dataset distributed with [lipidr](https://bioconductor.org/packages/lipidr/). See [Mohamed, Molendijk & Hill (2020)](https://doi.org/10.1021/acs.jproteome.0c00082). The app reads both contrast tables from the installed easyLSEA package at full precision. See the [data preparation script](https://github.com/DavidGO464/easyLSEA/blob/20a77dfafd2ff6ae05d1fb7ddde8710ba4b0303c/data-raw/lipidr_examples.R). The sample matrix under Synthetic samples is simulated separately.
- [CAMERA](https://doi.org/10.1093/nar/gks461) and [limma](https://doi.org/10.1093/nar/gkv007).

The application code is distributed under the [MIT License](LICENSE). See the license for the lipidr attribution. The flag icons and Inter font retain their [flag-icons](www/flags-license.txt) and [font](www/inter-license.txt) notices.
