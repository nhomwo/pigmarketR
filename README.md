# pigmarketR

An **S7** object-oriented R package for finishing swine market weight optimization (carcass-based and farm-gate live-weight MOFFC), 75-pig barn weight sampling statistics, normal-distribution split marketing forecasts (`NORM.DIST`), 2D feed-by-pig price sensitivity analysis, `ggplot2` visualization, and automated Excel reporting — with full **Thai (`"th"`) and English (`"en"`)** input and output support.

## Installation

```r
# Install from source archive
install.packages("pigmarketR_0.3.1.tar.gz", repos = NULL, type = "source")

# Or install directly from GitHub
pak::pak("nhomwo/pigmarketR")
```

## Bilingual Quick Start (Thai & English)

```r
library(pigmarketR)

# 1. Auto-detect language from Excel workbook (Thai or English)
th_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
en_file <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")

inp_th <- read_pig_input(th_file)   # auto-detected: lang = "th"
inp_en <- read_pig_input(en_file)   # auto-detected: lang = "en"

# 2. Run core analysis (inherits workbook language or override via `lang`)
res_th <- analyze_market(inp_th)
res_en <- analyze_market(inp_en)    # or analyze_market(inp_th, lang = "en")
print(res_en)
summary(res_en)

# 3. Generate ggplot2 figures (switch language on the fly)
plot(res_th, type = "dashboard", base_family = "Sarabun")
plot(res_th, type = "dashboard", lang = "en")

# 4. Export 5-sheet Excel reports with embedded charts
export_excel(res_th, "output_pigmarketR_th.xlsx", base_family = "Sarabun")
export_excel(res_en, "output_pigmarketR_en.xlsx", lang = "en")

# 5. Two-dimensional sensitivity analysis for both systems
sens_both <- run_sensitivity(res_en, system = "both", lang = "en")
print(sens_both)
plot_sensitivity(sens_both, lang = "en")
export_excel(sens_both, "sensitivity_both_en.xlsx", lang = "en")
```
