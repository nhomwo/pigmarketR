#' @export
export_excel <- S7::new_generic("export_excel", "x")

S7::method(export_excel, PigMarketAnalysis) <- function(x, path, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  if (lang != x@lang) {
    x <- analyze_market(x@input, lang = lang)
  }
  tr <- .i18n(lang)
  sh <- tr$sheets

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

  # 1. Dashboard
  openxlsx::addWorksheet(wb, sh[["dash"]])
  openxlsx::writeData(wb, sh[["dash"]], x@dashboard, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, sh[["dash"]], plot_carcass_moffc(x, base_family, lang = lang), start_col = 1, start_row = 12)
  add_plot_to_sheet(wb, sh[["dash"]], plot_weight_distribution(x, base_family, lang = lang), start_col = 10, start_row = 12)

  # 2. Carcass MOFFC
  openxlsx::addWorksheet(wb, sh[["carcass"]])
  openxlsx::writeData(wb, sh[["carcass"]], x@carcass_moffc, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, sh[["carcass"]], plot_carcass_moffc(x, base_family, lang = lang), start_col = 1, start_row = 14)
  add_plot_to_sheet(wb, sh[["carcass"]], plot_carcass_premium(x, base_family, lang = lang), start_col = 10, start_row = 14)

  # 3. Barn sampling (75 pigs)
  openxlsx::addWorksheet(wb, sh[["sample"]])
  openxlsx::writeData(wb, sh[["sample"]], x@sampling_detail, startCol = 1, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, sh[["sample"]], x@sampling_stats,  startCol = 7, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, sh[["sample"]], x@pen_summary,     startCol = 7, startRow = 13, headerStyle = hdr_style)
  add_plot_to_sheet(wb, sh[["sample"]], plot_pen_weights(x, base_family, lang = lang), start_col = 7, start_row = 31)

  # 4. Weight forecast & split marketing
  openxlsx::addWorksheet(wb, sh[["dist"]])
  openxlsx::writeData(wb, sh[["dist"]], x@split_plan,      startCol = 1, startRow = 2, headerStyle = hdr_style)
  openxlsx::writeData(wb, sh[["dist"]], x@weight_forecast, startCol = 1, startRow = 9, headerStyle = hdr_style)
  add_plot_to_sheet(wb, sh[["dist"]], plot_weight_distribution(x, base_family, lang = lang), start_col = 10, start_row = 2)

  # 5. Live-weight MOFFC
  openxlsx::addWorksheet(wb, sh[["live"]])
  openxlsx::writeData(wb, sh[["live"]], x@live_moffc, startRow = 2, headerStyle = hdr_style)
  add_plot_to_sheet(wb, sh[["live"]], plot_live_moffc(x, base_family, lang = lang), start_col = 1, start_row = 15)

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
