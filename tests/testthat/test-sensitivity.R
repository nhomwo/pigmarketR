test_that("run_sensitivity ระบบซาก (Carcass Base Price x Feed Price) คำนวณถูกต้องและสอดคล้องทิศทางเศรษฐศาสตร์", {
  inp <- make_sample_input()
  res <- analyze_market(inp)

  sens_car <- run_sensitivity(
    res,
    system              = "carcass",
    feed_prices         = c(14.5, 15.5, 16.5, 17.5, 18.5),
    carcass_base_prices = c(86, 91, 96, 101, 106)
  )

  expect_true(S7::S7_inherits(sens_car, PigSensitivityAnalysis))
  expect_equal(sens_car@system, "carcass")
  expect_equal(nrow(sens_car@grid_result), 25)
  expect_equal(sum(sens_car@grid_result$is_baseline), 1)

  # ตรวจสอบค่าจุดสำคัญ (น้ำหนักเหมาะสม และ Incremental MOFFC)
  get_row <- function(df, pp, fp) df[df$pig_price == pp & df$feed_price == fp, ]

  r_base <- get_row(sens_car@grid_result, 96, 16.5)
  expect_true(r_base$is_baseline)
  expect_equal(r_base$optimum_weight, 125)
  expect_equal(r_base$inc_moffc, 6.288194, tolerance = 1e-5)

  r_hi_feed <- get_row(sens_car@grid_result, 96, 18.5)
  expect_equal(r_hi_feed$optimum_weight, 120)
  expect_equal(r_hi_feed$inc_moffc, 55.788194, tolerance = 1e-5)

  r_lo_price_hi_feed <- get_row(sens_car@grid_result, 86, 18.5)
  expect_equal(r_lo_price_hi_feed$optimum_weight, 120)
  expect_equal(r_lo_price_hi_feed$inc_moffc, 18.288194, tolerance = 1e-5)

  r_hi_price_lo_feed <- get_row(sens_car@grid_result, 106, 14.5)
  expect_equal(r_hi_price_lo_feed$optimum_weight, 125)
  expect_equal(r_hi_price_lo_feed$inc_moffc, 80.288194, tolerance = 1e-5)

  # ตรวจสอบ Monotonicity: ราคาอาหารเพิ่ม -> น้ำหนักเหมาะสมไม่เพิ่มขึ้น
  for (pp in unique(sens_car@grid_result$pig_price)) {
    sub_df <- sens_car@grid_result[sens_car@grid_result$pig_price == pp, ]
    sub_df <- sub_df[order(sub_df$feed_price), ]
    expect_true(all(diff(sub_df$optimum_weight) <= 0))
  }

  # ตรวจสอบ Monotonicity: ราคาซากพื้นฐานเพิ่ม -> น้ำหนักเหมาะสมไม่ลดลง
  for (fp in unique(sens_car@grid_result$feed_price)) {
    sub_df <- sens_car@grid_result[sens_car@grid_result$feed_price == fp, ]
    sub_df <- sub_df[order(sub_df$pig_price), ]
    expect_true(all(diff(sub_df$optimum_weight) >= 0))
  }

  expect_s3_class(plot_sensitivity(sens_car), "ggplot")
})

test_that("run_sensitivity ระบบขายสุกรมีชีวิตหน้าฟาร์ม (Base Live Price x Feed Price) คำนวณถูกต้อง", {
  inp <- make_sample_input()

  sens_live <- run_sensitivity(
    inp,
    system           = "live",
    feed_prices      = c(14.5, 15.5, 16.5, 17.5, 18.5),
    base_live_prices = c(62, 67, 72, 77, 82)
  )

  expect_true(S7::S7_inherits(sens_live, PigSensitivityAnalysis))
  expect_equal(sens_live@system, "live")
  expect_equal(nrow(sens_live@grid_result), 25)
  expect_equal(sum(sens_live@grid_result$is_baseline), 1)

  get_row <- function(df, pp, fp) df[df$pig_price == pp & df$feed_price == fp, ]

  # จุดฐาน (72 บาท/กก., อาหาร 16.5 บาท/กก.)
  r_base <- get_row(sens_live@grid_result, 72, 16.5)
  expect_true(r_base$is_baseline)
  expect_equal(r_base$optimum_weight, 120)
  expect_equal(r_base$inc_moffc, 24.194444, tolerance = 1e-5)

  # กรณีราคาสุกรต่ำ (62) + อาหารแพง (18.5) -> ควรจับเร็วขึ้นที่ 100 กก.
  r_worst <- get_row(sens_live@grid_result, 62, 18.5)
  expect_equal(r_worst$optimum_weight, 100)
  expect_equal(r_worst$inc_moffc, 11.194444, tolerance = 1e-5)

  # กรณีราคาสุกรต่ำ (62) + อาหารฐาน (16.5) -> 110 กก.
  r_low <- get_row(sens_live@grid_result, 62, 16.5)
  expect_equal(r_low$optimum_weight, 110)
  expect_equal(r_low$inc_moffc, 11.319444, tolerance = 1e-5)

  # กรณีราคาสุกรฐาน (72) + อาหารแพง (18.5) -> 115 กก.
  r_hi_feed <- get_row(sens_live@grid_result, 72, 18.5)
  expect_equal(r_hi_feed$optimum_weight, 115)
  expect_equal(r_hi_feed$inc_moffc, 10.319444, tolerance = 1e-5)

  # กรณีราคาสุกรสูง (82) + อาหารแพง (18.5) -> ยังอยู่ที่พิกัดบน 120 กก. (เพราะเกิน 120 โดนหักราคา)
  r_hi_price <- get_row(sens_live@grid_result, 82, 18.5)
  expect_equal(r_hi_price$optimum_weight, 120)
  expect_equal(r_hi_price$inc_moffc, 37.194444, tolerance = 1e-5)

  # ตรวจสอบ Monotonicity ทั้ง 2 แกน
  for (pp in unique(sens_live@grid_result$pig_price)) {
    sub_df <- sens_live@grid_result[sens_live@grid_result$pig_price == pp, ]
    sub_df <- sub_df[order(sub_df$feed_price), ]
    expect_true(all(diff(sub_df$optimum_weight) <= 0))
  }
  for (fp in unique(sens_live@grid_result$feed_price)) {
    sub_df <- sens_live@grid_result[sens_live@grid_result$feed_price == fp, ]
    sub_df <- sub_df[order(sub_df$pig_price), ]
    expect_true(all(diff(sub_df$optimum_weight) >= 0))
  }

  expect_s3_class(plot_sensitivity(sens_live), "ggplot")
})

test_that("run_sensitivity รองรับ system = 'both' ทั้งระบบซากและระบบขายมีชีวิตพร้อมกัน พร้อมส่งออก Excel", {
  inp <- make_sample_input()
  res <- analyze_market(inp)

  sens_both <- run_sensitivity(
    res,
    system              = "both",
    feed_prices         = c(14.5, 16.5, 18.5),
    carcass_base_prices = c(86, 96, 106),
    base_live_prices    = c(62, 72, 82)
  )

  expect_true(S7::S7_inherits(sens_both, PigDualSensitivityAnalysis))
  expect_true(S7::S7_inherits(sens_both@carcass, PigSensitivityAnalysis))
  expect_true(S7::S7_inherits(sens_both@live, PigSensitivityAnalysis))
  expect_equal(nrow(sens_both@carcass@grid_result), 9)
  expect_equal(nrow(sens_both@live@grid_result), 9)

  # ทดสอบ plot_sensitivity และ export_excel สำหรับ Dual Sensitivity
  p_dual <- plot_sensitivity(sens_both)
  expect_true(inherits(p_dual, "ggplot") || is.list(p_dual))

  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)
  export_excel(sens_both, tmp_xlsx)
  expect_true(file.exists(tmp_xlsx))
  expect_equal(
    readxl::excel_sheets(tmp_xlsx),
    c("Carcass_Matrix", "Carcass_Detail", "Live_Matrix", "Live_Detail")
  )
})

test_that("run_sensitivity รองรับ pig_prices เดิมและตรวจจับอินพุตที่ไม่ถูกต้องได้", {
  inp <- make_sample_input()

  # backward compatibility กับ pig_prices
  sens_legacy <- run_sensitivity(inp, system = "carcass", feed_prices = c(16.5), pig_prices = c(96))
  expect_equal(sens_legacy@grid_result$optimum_weight, 125)

  # อินพุตผิดพลาด (ราคาติดลบ / 0)
  expect_error(
    run_sensitivity(inp, system = "carcass", feed_prices = c(-1, 16.5)),
    "feed_prices"
  )
  expect_error(
    run_sensitivity(inp, system = "live", base_live_prices = c(0, 72)),
    "base_live_prices"
  )
})
