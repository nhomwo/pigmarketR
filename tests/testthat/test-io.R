test_that("read_pig_input อ่านไฟล์ตัวอย่างใหม่จาก inst/extdata ได้ถูกต้อง", {
  sample_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
  skip_if(sample_path == "", "ไม่พบไฟล์ sample_pig_input.xlsx ใน inst/extdata")

  inp <- read_pig_input(sample_path)
  expect_true(S7::S7_inherits(inp, PigMarketInput))
  expect_equal(nrow(inp@live_weight), 75)
  expect_equal(inp@house$total_pigs, 1000)
  expect_equal(inp@carcass$carcass_base_price, 90)
  expect_equal(inp@finisher_farm$base_live_price, 62)

  res <- analyze_market(inp)
  expect_equal(res@carcass_opt$optimum_weight, 120)
  expect_equal(res@carcass_opt$inc_moffc, 67.788194, tolerance = 1e-5)
  expect_equal(res@live_opt$optimum_weight, 110)
  expect_equal(res@live_opt$inc_moffc, 11.319444, tolerance = 1e-5)
})
