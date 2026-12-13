# Complete bilingual workflow for pigmarketR (v0.3.1)
library(pigmarketR)

# ==============================================================================
# English Workflow (all results, tables, plots, and Excel sheets in English)
# ==============================================================================
en_path <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")
inp_en  <- read_pig_input(en_path)          # auto-detected: lang = "en"
res_en  <- analyze_market(inp_en)           # results in English
print(res_en)
summary(res_en)

print(plot_carcass_moffc(res_en))
print(plot_pen_weights(res_en))
print(plot_weight_distribution(res_en))
print(plot_live_moffc(res_en))
export_excel(res_en, "output_pigmarketR_en.xlsx")

sens_en <- run_sensitivity(
  res_en,
  system              = "both",
  feed_prices         = c(14.5, 15.5, 16.5, 17.5, 18.5),
  carcass_base_prices = c(86, 91, 96, 101, 106),
  base_live_prices    = c(62, 67, 72, 77, 82)
)
print(sens_en)
plot(sens_en)
export_excel(sens_en, "sensitivity_both_en.xlsx")

# ==============================================================================
# Tip: Force English output on any workbook (including Thai workbooks)
# ==============================================================================
# set_pigmarket_lang("en")
# th_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
# res_th_as_en <- analyze_market(read_pig_input(th_path))
