test_that("ฟังก์ชันกราฟทุกชุดคืนค่า ggplot และ export_excel สร้างไฟล์ 5 แท็บสำเร็จ", {
  inp <- make_sample_input()
  res <- analyze_market(inp)

  expect_s3_class(plot_carcass_moffc(res), "ggplot")
  expect_s3_class(plot_carcass_premium(res), "ggplot")
  expect_s3_class(plot_pen_weights(res), "ggplot")
  expect_s3_class(plot_weight_distribution(res), "ggplot")
  expect_s3_class(plot_live_moffc(res), "ggplot")

  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)

  export_excel(res, tmp_xlsx)
  expect_true(file.exists(tmp_xlsx))

  sheets <- readxl::excel_sheets(tmp_xlsx)
  expect_equal(
    sheets,
    c(
      "Dashboard_สรุปผล",
      "1_MOFFC_ระบบซาก_บาท",
      "2_สุ่มชั่ง_75ตัว",
      "3_พยากรณ์ช่วงน้ำหนัก",
      "4_MOFFC_ขายมีชีวิต_บาท"
    )
  )
})
