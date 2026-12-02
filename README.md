# CAfA — Conditional Analysis for All

<img src="inst/www/cafa-logo-3d.png" align="right" width="135" alt="CAfA logo" />

**Version** 0.6.1 · **License** GPL-3 · **Developer** Abdullah Faruk KILIÇ

## Overview

CAfA is an **R/Shiny** application for mediation, moderation, and conditional
process analysis with a Turkish and English interface.

- Draw your model on the canvas. CAfA runs independently of the PROCESS macro.
- Analyze **observed variables** with ordinary least squares (OLS) path models
  and bootstrap confidence intervals.
- Analyze **latent variables** with full structural equation modeling (SEM)
  using lavaan.
- The canvas supports 1–5 predictors (X) and 1–5 outcomes (Y). In latent SEM,
  each factor requires at least three distinct indicators. Draw a double-headed
  arrow (↔) to estimate a covariance between two X variables or two Y variables.
  Pairs without an arrow are constrained to zero. For pairs of outcomes, the
  model estimates residual covariances.
- Results include path diagrams with coefficient estimates, model fit indices,
  bootstrap confidence intervals, Johnson–Neyman regions, and summary findings.
  Export reports to Word, diagrams to SVG or PNG, and analyses as R scripts.

Version 0.6 adds χ², df, p, χ²/df, CFI, TLI, SRMR, and RMSEA with a 90%
confidence interval to the observed path analysis results.

Version 0.6.1 improves CSV/TXT imports, project restoration, conditional
indirect-effect summaries, and Windows desktop shutdown.

## R dependencies

### Required packages (`DESCRIPTION` → Imports)

| Package | Purpose |
|---|---|
| **shiny** | Web interface |
| **bslib** | Bootstrap 5 theme |
| **htmltools** | HTML escaping and tags |
| **lavaan** | Latent SEM estimation and observed path model fit |
| **jsonlite** | Canvas and project JSON |
| **readxl** | Excel (.xls and .xlsx) import |
| **haven** | SPSS (.sav) import |
| **glue** | Summary findings text |
| **officer** | Word (.docx) reports |
| **flextable** | Word tables |
| **stats** | Regression, distributions, and statistical utilities |
| **utils** | File and data utilities |
| **graphics** | Diagnostic and moderation plots |
| **parallel** | Parallel bootstrapping |

### Optional packages (`DESCRIPTION` → Suggests)

| Package | Purpose |
|---|---|
| **httr2** | Optional use of Ollama to polish summary findings |

R includes standard packages such as `stats`, `utils`, and `tools`. The
Electron desktop shell is optional. You can run CAfA in a browser or from
RStudio with the R package alone.

## Windows desktop app

The Windows x64 installer, `CAfA-Setup-0.6.1.exe`, bundles Electron, R, and
the required R packages. After installation, open CAfA from the Start menu or
the desktop shortcut.

To build the installer from source, install the R dependencies and use
`scripts/setup-desktop.ps1` to set up the Electron runtime. Run the build
script from the project root.

```powershell
powershell -ExecutionPolicy Bypass -File scripts/build-desktop.ps1
```

The build writes the installer to `.build/installers/`.

## Install and run the R package

### Requirements

- [R](https://cran.r-project.org/) **4.1 or later**. The latest version is recommended.
- [RStudio](https://docs.posit.co/ide/user/download.html#rstudio-desktop) is optional.
- A local copy of this repository.

### Install

Run these commands in R or the RStudio console from the project root.

```r
# Install dependencies from CRAN
install.packages(c(
  "lavaan", "shiny", "bslib", "htmltools", "readxl", "haven",
  "jsonlite", "officer", "flextable", "glue", "httr2"
))

# Install CAfA from the source directory
install.packages(".", repos = NULL, type = "source")
```

From PowerShell, run the following from the project root. Replace the
`Rscript.exe` path with the one for your R installation.

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" -e "install.packages(c('lavaan','shiny','bslib','htmltools','readxl','haven','jsonlite','officer','flextable','glue','httr2')); install.packages('.', repos=NULL, type='source')"
```

### Launch

```r
library(CAfA)
run_app()
```

To open CAfA in your browser, use the following command.

```r
library(CAfA)
run_app(launch.browser = TRUE)
```

### First use

1. Choose Turkish or English.
2. On the **Data** tab, import a CSV, TXT, Excel, or SAV file, or open a demo model.
3. In the **Model builder**, add variables to the canvas and draw the paths.
4. Run the analysis. Results appear in **Statistical output** and **Summary findings**.

Use the **Theme** menu to choose Classic, Academic, or Dark. CAfA remembers
your choice across sessions. Word, SVG, and PNG exports use a white background.

### Troubleshooting

- If `library(CAfA)` fails, check that your R version is 4.1 or later and reinstall the package.
- For Excel and SAV imports, check that `readxl` and `haven` are installed, respectively.
- For Word export, check that `officer` and `flextable` are installed.

## Citation

Kilic, A. F. (2026). *CAfA: Conditional Analysis for All* (Version 0.6.1) [R package].

For latent models, also cite lavaan using `citation("lavaan")`.
