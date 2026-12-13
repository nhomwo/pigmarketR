test_that("analyze_market คำนวณค่าทุกแท็บตรงตามไฟล์ Excel ต้นฉบับ", {
  inp <- make_sample_input()
  res <- analyze_market(inp)

  expect_true(S7::S7_inherits(res, PigMarketAnalysis))

  # 1. ตรวจสอบ MOFFC ระบบซาก
  expect_equal(res@carcass_opt$carcass_yield, 0.75)
  expect_equal(res@carcass_opt$optimum_weight, 125)
  expect_equal(res@carcass_opt$inc_moffc, 6.28819444, tolerance = 1e-5)

  # 2. ตรวจสอบสถิติการสุ่มชั่ง 75 ตัว
  stats_vec <- stats::setNames(res@sampling_stats$value, res@sampling_stats$metric)
  expect_equal(unname(stats_vec["จำนวนสุกรที่ชั่งจริง (Sample Size, n)"]), 75)
  expect_equal(unname(stats_vec["ค่าเฉลี่ยน้ำหนัก (Mean)"]), 113.50133333, tolerance = 1e-6)
  expect_equal(unname(stats_vec["ค่ามัธยฐาน (Median)"]), 114.8, tolerance = 1e-6)
  expect_equal(unname(stats_vec["ส่วนเบี่ยงเบนมาตรฐาน (SD)"]), 10.78999153, tolerance = 1e-6)
  expect_equal(unname(stats_vec["สัมประสิทธิ์การแปรผัน (CV%)"]), 0.09506489, tolerance = 1e-6)
  expect_equal(nrow(res@pen_summary), 15)

  # 3. ตรวจสอบการพยากรณ์ NORM.DIST และแผนแบ่งรอบจับ
  cut1      <- res@split_plan[res@split_plan$cut_plan == "รอบที่ 1 (Cut 1)", ]
  cut2      <- res@split_plan[res@split_plan$cut_plan == "รอบที่ 2 (Cut 2)", ]
  close_out <- res@split_plan[res@split_plan$cut_plan == "รอบปิดเล้า (Close-out)", ]

  expect_equal(cut1$n_pigs, 273.491709, tolerance = 1e-4)
  expect_equal(cut2$n_pigs, 353.727866, tolerance = 1e-4)
  expect_equal(close_out$n_pigs, 372.780425, tolerance = 1e-4)
  expect_equal(sum(res@weight_forecast$n_pigs), 1000, tolerance = 1e-6)

  # 4. ตรวจสอบ MOFFC ระบบขายมีชีวิต
  expect_equal(res@live_opt$optimum_weight, 120)
  expect_equal(res@live_opt$inc_moffc, 24.19444444, tolerance = 1e-5)
})
