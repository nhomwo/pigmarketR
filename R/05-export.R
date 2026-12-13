#' @export
export_excel <- S7::new_generic("export_excel", "x")

S7::method(export_excel, PigMarketAnalysis) <- function(x, path, base_family = "sans") {
  wb <- openxlsx::createWorkbook()
  hdr_style <- openxlsx::createStyle(
    fontColour = "#FFFFFF", fgFill = "#1F4E78",
    halign = "center", textDecoration = "bold", border = "Bottom"
  )

  add_plot_to_sheet <- function(wb, sheet, gg_obj, start_col, start_row, w = 7, h = 4.2) {
    tmp_png <- tempfile(fileext = ".png")
    ggplot2::ggsave(tmp_png, plot = gg_obj, width = w, height = h, dpi = 150, bg = "white")
    openxlsx::insertImage(wb, sheet, tmp_png, startCol = start_col, startRow = start_row, width = w, height = h)
  }

  # 1. Dashboard_สรุปผล
  openxlsx::addWorksheet(wb, "Dashboard_สรุปผล")
  openxlsx::writeData(wb, "Dashboard_สรุปผล", x@dashboard, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, "Dashboard_สรุปผล", plot_carcass_moffc(x, base_family), start_col = 1, start_row = 12)
  add_plot_to_sheet(wb, "Dashboard_สรุปผล", plot_weight_distribution(x, base_family), start_col = 10, start_row = 12)

  # 2. 1_MOFFC_ระบบซาก_บาท
  openxlsx::addWorksheet(wb, "1_MOFFC_ระบบซาก_บาท")
  openxlsx::writeData(wb, "1_MOFFC_ระบบซาก_บาท", x@carcass_moffc, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, "1_MOFFC_ระบบซาก_บาท", plot_carcass_moffc(x, base_family), start_col = 1, start_row = 14)
  add_plot_to_sheet(wb, "1_MOFFC_ระบบซาก_บาท", plot_carcass_premium(x, base_family), start_col = 10, start_row = 14)

  # 3. 2_สุ่มชั่ง_75ตัว
  openxlsx::addWorksheet(wb, "2_สุ่มชั่ง_75ตัว")
  openxlsx::writeData(wb, "2_สุ่มชั่ง_75ตัว", x@sampling_detail, startCol = 1, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, "2_สุ่มชั่ง_75ตัว", x@sampling_stats,  startCol = 7, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, "2_สุ่มชั่ง_75ตัว", x@pen_summary,     startCol = 7, startRow = 13, headerStyle = hdr_style)
  add_plot_to_sheet(wb, "2_สุ่มชั่ง_75ตัว", plot_pen_weights(x, base_family), start_col = 7, start_row = 31)

  # 4. 3_พยากรณ์ช่วงน้ำหนัก
  openxlsx::addWorksheet(wb, "3_พยากรณ์ช่วงน้ำหนัก")
  openxlsx::writeData(wb, "3_พยากรณ์ช่วงน้ำหนัก", x@split_plan,      startCol = 1, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, "3_พยากรณ์ช่วงน้ำหนัก", x@weight_forecast, startCol = 1, startRow = 9, headerStyle = hdr_style)
  add_plot_to_sheet(wb, "3_พยากรณ์ช่วงน้ำหนัก", plot_weight_distribution(x, base_family), start_col = 10, start_row = 2)

  # 5. 4_MOFFC_ขายมีชีวิต_บาท
  openxlsx::addWorksheet(wb, "4_MOFFC_ขายมีชีวิต_บาท")
  openxlsx::writeData(wb, "4_MOFFC_ขายมีชีวิต_บาท", x@live_moffc, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, "4_MOFFC_ขายมีชีวิต_บาท", plot_live_moffc(x, base_family), start_col = 1, start_row = 15)

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
