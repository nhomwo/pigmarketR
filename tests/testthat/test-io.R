test_that("read_pig_input อ่านไฟล์ตัวอย่างจาก inst/extdata ได้ถูกต้อง", {
  sample_path <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
  skip_if(sample_path == "", "ไม่พบไฟล์ sample_pig_input.xlsx ใน inst/extdata")

  inp <- read_pig_input(sample_path)
  expect_true(S7::S7_inherits(inp, PigMarketInput))
  expect_equal(nrow(inp@live_weight), 75)
  expect_equal(inp@house$total_pigs, 1000)

  res <- analyze_market(inp)
  expect_equal(res@carcass_opt$optimum_weight, 125)
  expect_equal(res@live_opt$optimum_weight, 120)
})
