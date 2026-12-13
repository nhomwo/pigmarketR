test_that("read_pig_input auto-detects Thai and English workbooks with identical numeric results", {
  th_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
  en_path <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")
  skip_if(th_path == "" || en_path == "", "Sample workbooks not found in inst/extdata")

  inp_th <- read_pig_input(th_path)
  inp_en <- read_pig_input(en_path)

  expect_equal(inp_th@lang, "th")
  expect_equal(inp_en@lang, "en")
  expect_equal(nrow(inp_th@live_weight), 75)
  expect_equal(nrow(inp_en@live_weight), 75)

  res_th <- analyze_market(inp_th)
  res_en <- analyze_market(inp_en)

  expect_equal(res_th@lang, "th")
  expect_equal(res_en@lang, "en")
  expect_equal(res_en@carcass_opt$optimum_weight, res_th@carcass_opt$optimum_weight)
  expect_equal(res_en@carcass_opt$inc_moffc, res_th@carcass_opt$inc_moffc, tolerance = 1e-8)
  expect_equal(res_en@live_opt$optimum_weight, res_th@live_opt$optimum_weight)
  expect_equal(res_en@live_opt$inc_moffc, res_th@live_opt$inc_moffc, tolerance = 1e-8)
  expect_equal(res_en@sampling_stats$value, res_th@sampling_stats$value, tolerance = 1e-8)

  expect_true(any(grepl("Optimum Market Weight", res_en@dashboard$kpi)))
  expect_true(any(grepl("น้ำหนักส่งตลาดเหมาะสม", res_th@dashboard$kpi)))
})

test_that("On-the-fly lang override works across analyze_market, plots, sensitivity, and export_excel", {
  th_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
  skip_if(th_path == "", "sample_pig_input.xlsx not found")

  inp_th <- read_pig_input(th_path)
  res_th <- analyze_market(inp_th)
  res_en <- analyze_market(inp_th, lang = "en")

  expect_equal(res_en@lang, "en")
  expect_equal(res_en@split_plan$cut_plan[1], "Cut 1")

  # Cross-language plots from Thai analysis object
  p_car  <- plot_carcass_moffc(res_th, lang = "en")
  p_pen  <- plot_pen_weights(res_th, lang = "en")
  p_dist <- plot_weight_distribution(res_th, lang = "en")
  expect_s3_class(p_car, "ggplot")
  expect_s3_class(p_pen, "ggplot")
  expect_s3_class(p_dist, "ggplot")
  expect_true(grepl("Carcass System", p_car$labels$title))

  # Cross-language Excel export checks English worksheet names
  tmp_en <- tempfile(fileext = ".xlsx")
  export_excel(res_th, tmp_en, lang = "en")
  expect_true(file.exists(tmp_en))
  expect_equal(
    readxl::excel_sheets(tmp_en),
    c("Dashboard_Summary", "1_MOFFC_Carcass", "2_Barn_Sampling_75", "3_Weight_Forecast", "4_MOFFC_Live_Weight")
  )
  unlink(tmp_en)

  # Sensitivity in English
  sens_en <- run_sensitivity(res_th, system = "both", lang = "en")
  expect_equal(sens_en@lang, "en")
  expect_equal(sens_en@carcass@lang, "en")
  expect_equal(sens_en@live@lang, "en")
  p_sens <- plot_sensitivity(sens_en@carcass, lang = "en")
  expect_s3_class(p_sens, "ggplot")
  expect_true(grepl("Sensitivity Heatmap", p_sens$labels$title))

  # Invalid language rejected
  expect_error(analyze_market(inp_th, lang = "fr"))
})

test_that("English mode translates Thai pen labels and excludes Baht symbol from Thai detection", {
  th_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
  skip_if(th_path == "", "sample_pig_input.xlsx not found")

  # Force English on Thai workbook: pen labels, dashboard, and plots must have zero Thai letters
  inp <- read_pig_input(th_path, lang = "en")
  res <- analyze_market(inp)
  expect_true(all(grepl("^Pen ", res@pen_summary$pen)))
  expect_false(any(grepl("[\u0E01-\u0E3A\u0E40-\u0E5B]", res@dashboard$kpi)))
  expect_false(any(grepl("[\u0E01-\u0E3A\u0E40-\u0E5B]", res@dashboard$value)))

  p_pen <- plot_pen_weights(res)
  expect_s3_class(p_pen, "ggplot")
  expect_false(grepl("[\u0E01-\u0E3A\u0E40-\u0E5B]", p_pen$labels$title))

  # Global language helper
  on.exit(set_pigmarket_lang("auto"), add = TRUE)
  set_pigmarket_lang("en")
  expect_equal(get_pigmarket_lang(), "en")
  inp_global <- read_pig_input(th_path)
  expect_equal(inp_global@lang, "en")
})
