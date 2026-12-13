test_that("run_sensitivity คำนวณตารางความไวระบบซากและระบบขายมีชีวิตถูกต้อง", {
  inp <- make_sample_input()
  res <- analyze_market(inp)

  sens_car <- run_sensitivity(
    res,
    system      = "carcass",
    feed_prices = c(14.5, 15.5, 16.5, 17.5, 18.5),
    pig_prices  = c(86, 91, 96, 101, 106)
  )

  expect_true(S7::S7_inherits(sens_car, PigSensitivityAnalysis))
  expect_equal(nrow(sens_car@grid_result), 25)
  expect_equal(sum(sens_car@grid_result$is_baseline), 1)

  base_row <- sens_car@grid_result[sens_car@grid_result$is_baseline, ]
  high_feed_row <- sens_car@grid_result[
    sens_car@grid_result$pig_price == 96 & sens_car@grid_result$feed_price == 18.5,
  ]
  expect_equal(base_row$optimum_weight, 125)
  expect_equal(high_feed_row$optimum_weight, 120)

  sens_live <- run_sensitivity(
    inp,
    system      = "live",
    feed_prices = c(14.5, 16.5, 18.5),
    pig_prices  = c(62, 72, 82)
  )
  worst_case <- sens_live@grid_result[
    sens_live@grid_result$pig_price == 62 & sens_live@grid_result$feed_price == 18.5,
  ]
  expect_equal(worst_case$optimum_weight, 100)

  p_sens <- plot_sensitivity(sens_car)
  expect_s3_class(p_sens, "ggplot")
})
