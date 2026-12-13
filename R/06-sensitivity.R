#' @export
run_sensitivity <- S7::new_generic("run_sensitivity", "x")

#' @export
plot_sensitivity <- S7::new_generic("plot_sensitivity", "x")

.validate_positive_grid <- function(vec, arg_name) {
  if (!is.numeric(vec) || length(vec) == 0 || any(is.na(vec)) || any(vec <= 0)) {
    stop(sprintf("'%s' must be a positive numeric vector with no NA values.", arg_name), call. = FALSE)
  }
  sort(unique(as.numeric(vec)))
}

.run_single_sensitivity <- function(x, system, feed_prices, pig_prices, lang = NULL) {
  lang       <- .resolve_lang(lang, x@lang)
  base_feed  <- if (system == "carcass") x@carcass$feed_price else x@finisher_farm$feed_price
  base_price <- if (system == "carcass") x@carcass$carcass_base_price else x@finisher_farm$base_live_price

  if (is.null(feed_prices)) {
    feed_prices <- seq(base_feed - 2, base_feed + 2, by = 1)
  } else {
    feed_prices <- .validate_positive_grid(feed_prices, "feed_prices")
  }

  if (is.null(pig_prices)) {
    pig_prices <- seq(base_price - 10, base_price + 10, by = 5)
  } else {
    arg_lbl <- if (system == "carcass") "carcass_base_prices" else "base_live_prices"
    pig_prices <- .validate_positive_grid(pig_prices, arg_lbl)
  }

  combos <- expand.grid(
    pig_price  = pig_prices,
    feed_price = feed_prices,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  results_list <- vector("list", nrow(combos))

  for (i in seq_len(nrow(combos))) {
    fp <- combos$feed_price[i]
    pp <- combos$pig_price[i]

    mod_input <- x
    if (system == "carcass") {
      car_list <- mod_input@carcass
      car_list$feed_price         <- fp
      car_list$carcass_base_price <- pp
      mod_input@carcass <- car_list

      res <- analyze_market(mod_input, lang = lang)
      opt_wt    <- res@carcass_opt$optimum_weight
      inc_moffc <- res@carcass_opt$inc_moffc
      gross_val <- res@carcass_moffc$gross_value[res@carcass_moffc$live_wt == opt_wt]
    } else {
      fin_list <- mod_input@finisher_farm
      fin_list$feed_price      <- fp
      fin_list$base_live_price <- pp
      mod_input@finisher_farm <- fin_list

      res <- analyze_market(mod_input, lang = lang)
      opt_wt    <- res@live_opt$optimum_weight
      inc_moffc <- res@live_opt$inc_moffc
      gross_val <- res@live_moffc$gross_revenue[res@live_moffc$live_wt == opt_wt]
    }

    results_list[[i]] <- data.frame(
      pig_price      = pp,
      feed_price     = fp,
      optimum_weight = opt_wt,
      inc_moffc      = inc_moffc,
      gross_revenue  = gross_val,
      is_baseline    = (abs(pp - base_price) < 1e-9) & (abs(fp - base_feed) < 1e-9),
      stringsAsFactors = FALSE
    )
  }

  grid_df <- dplyr::bind_rows(results_list)

  opt_mat <- tidyr::pivot_wider(
    grid_df[, c("pig_price", "feed_price", "optimum_weight")],
    names_from   = feed_price,
    values_from  = optimum_weight,
    names_prefix = "feed_"
  ) |>
    as.data.frame()

  PigSensitivityAnalysis(
    system      = system,
    base_feed   = base_feed,
    base_price  = base_price,
    grid_result = grid_df,
    opt_matrix  = opt_mat,
    lang        = lang
  )
}

S7::method(run_sensitivity, PigMarketInput) <- function(
    x,
    system = c("carcass", "live", "both"),
    feed_prices = NULL,
    carcass_base_prices = NULL,
    base_live_prices = NULL,
    pig_prices = NULL,
    lang = NULL
) {
  system <- match.arg(system)
  lang   <- .resolve_lang(lang, x@lang)

  if (system == "both") {
    sens_car <- .run_single_sensitivity(
      x,
      system      = "carcass",
      feed_prices = feed_prices,
      pig_prices  = carcass_base_prices,
      lang        = lang
    )
    sens_live <- .run_single_sensitivity(
      x,
      system      = "live",
      feed_prices = feed_prices,
      pig_prices  = base_live_prices,
      lang        = lang
    )
    used_feed <- sort(unique(sens_car@grid_result$feed_price))
    return(PigDualSensitivityAnalysis(
      carcass     = sens_car,
      live        = sens_live,
      feed_prices = used_feed,
      lang        = lang
    ))
  }

  selected_prices <- if (system == "carcass") {
    if (!is.null(carcass_base_prices)) carcass_base_prices else pig_prices
  } else {
    if (!is.null(base_live_prices)) base_live_prices else pig_prices
  }

  .run_single_sensitivity(
    x,
    system      = system,
    feed_prices = feed_prices,
    pig_prices  = selected_prices,
    lang        = lang
  )
}

S7::method(run_sensitivity, PigMarketAnalysis) <- function(
    x,
    system = c("carcass", "live", "both"),
    feed_prices = NULL,
    carcass_base_prices = NULL,
    base_live_prices = NULL,
    pig_prices = NULL,
    lang = NULL
) {
  run_sensitivity(
    x@input,
    system              = match.arg(system),
    feed_prices         = feed_prices,
    carcass_base_prices = carcass_base_prices,
    base_live_prices    = base_live_prices,
    pig_prices          = pig_prices,
    lang                = .resolve_lang(lang, x@lang)
  )
}

# -----------------------------------------------------------------------------
# print methods
# -----------------------------------------------------------------------------
S7::method(print, PigSensitivityAnalysis) <- function(x, lang = NULL, ...) {
  target_lang <- .resolve_lang(lang, x@lang)
  tr <- .i18n(target_lang)
  sys_lbl <- if (x@system == "carcass") tr$sens_car_sys else tr$sens_live_sys
  cat(sprintf(tr$sens_print_hdr, sys_lbl))
  cat(sprintf(tr$sens_print_sub, x@base_price, x@base_feed))
  print(x@opt_matrix, row.names = FALSE)
  invisible(x)
}

S7::method(print, PigDualSensitivityAnalysis) <- function(x, lang = NULL, ...) {
  target_lang <- .resolve_lang(lang, x@lang)
  print(x@carcass, lang = target_lang)
  cat("\n")
  print(x@live, lang = target_lang)
  invisible(x)
}

S7::method(plot, PigSensitivityAnalysis) <- function(x, base_family = "sans", lang = NULL, ...) {
  plot_sensitivity(x, base_family = base_family, lang = lang)
}

S7::method(plot, PigDualSensitivityAnalysis) <- function(x, base_family = "sans", lang = NULL, ...) {
  plot_sensitivity(x, base_family = base_family, lang = lang)
}

# -----------------------------------------------------------------------------
# plot_sensitivity methods
# -----------------------------------------------------------------------------
S7::method(plot_sensitivity, PigSensitivityAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  tr   <- .i18n(lang)

  df <- x@grid_result |>
    dplyr::mutate(
      feed_f = factor(sprintf("%.2f", feed_price), levels = sprintf("%.2f", sort(unique(feed_price)))),
      pig_f  = factor(sprintf("%.0f", pig_price),  levels = sprintf("%.0f", sort(unique(pig_price)))),
      label  = sprintf(tr$sens_cell, optimum_weight, inc_moffc)
    )

  base_cell <- df[df$is_baseline, , drop = FALSE]
  y_lab     <- if (x@system == "carcass") tr$sens_car_sys else tr$sens_live_sys
  title_lbl <- if (x@system == "carcass") tr$sens_car_ttl else tr$sens_live_ttl

  p <- ggplot2::ggplot(df, ggplot2::aes(x = feed_f, y = pig_f, fill = optimum_weight)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = label), size = 3.4, fontface = "bold", family = base_family) +
    ggplot2::scale_fill_gradient(
      low = "#FEE08B", high = "#1A9850",
      name = tr$sens_fill
    ) +
    ggplot2::labs(
      title    = title_lbl,
      subtitle = sprintf(tr$sens_sub, x@base_price, x@base_feed),
      x        = tr$sens_x,
      y        = y_lab
    ) +
    .pig_theme(base_family) +
    ggplot2::theme(legend.position = "right")

  if (nrow(base_cell) > 0) {
    p <- p + ggplot2::geom_tile(
      data = base_cell,
      color = "#111111", fill = NA, linewidth = 1.4
    )
  }
  p
}

S7::method(plot_sensitivity, PigDualSensitivityAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang   <- .resolve_lang(lang, x@lang)
  p_car  <- plot_sensitivity(x@carcass, base_family = base_family, lang = lang)
  p_live <- plot_sensitivity(x@live, base_family = base_family, lang = lang)
  if (requireNamespace("patchwork", quietly = TRUE)) {
    patchwork::wrap_plots(p_car, p_live, ncol = 1)
  } else {
    list(carcass = p_car, live = p_live)
  }
}

# -----------------------------------------------------------------------------
# export_excel methods
# -----------------------------------------------------------------------------
S7::method(export_excel, PigSensitivityAnalysis) <- function(x, path, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  wb <- openxlsx::createWorkbook()
  hdr_style <- openxlsx::createStyle(
    fontColour = "#FFFFFF", fgFill = "#1F4E78",
    halign = "center", textDecoration = "bold"
  )

  openxlsx::addWorksheet(wb, "Sensitivity_Matrix")
  openxlsx::writeData(wb, "Sensitivity_Matrix", x@opt_matrix, startRow = 2, headerStyle = hdr_style)

  tmp_png <- tempfile(fileext = ".png")
  ggplot2::ggsave(tmp_png, plot = plot_sensitivity(x, base_family, lang = lang), width = 7.5, height = 4.8, dpi = 150, bg = "white")
  openxlsx::insertImage(wb, "Sensitivity_Matrix", tmp_png, startCol = 1, startRow = nrow(x@opt_matrix) + 5, width = 7.5, height = 4.8)

  openxlsx::addWorksheet(wb, "Sensitivity_Detail")
  openxlsx::writeData(wb, "Sensitivity_Detail", x@grid_result, startRow = 2, headerStyle = hdr_style)

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

S7::method(export_excel, PigDualSensitivityAnalysis) <- function(x, path, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  wb <- openxlsx::createWorkbook()
  hdr_style <- openxlsx::createStyle(
    fontColour = "#FFFFFF", fgFill = "#1F4E78",
    halign = "center", textDecoration = "bold"
  )

  # 1-2. Carcass sheets
  openxlsx::addWorksheet(wb, "Carcass_Matrix")
  openxlsx::writeData(wb, "Carcass_Matrix", x@carcass@opt_matrix, startRow = 2, headerStyle = hdr_style)
  tmp_car <- tempfile(fileext = ".png")
  ggplot2::ggsave(tmp_car, plot = plot_sensitivity(x@carcass, base_family, lang = lang), width = 7.5, height = 4.8, dpi = 150, bg = "white")
  openxlsx::insertImage(wb, "Carcass_Matrix", tmp_car, startCol = 1, startRow = nrow(x@carcass@opt_matrix) + 5, width = 7.5, height = 4.8)

  openxlsx::addWorksheet(wb, "Carcass_Detail")
  openxlsx::writeData(wb, "Carcass_Detail", x@carcass@grid_result, startRow = 2, headerStyle = hdr_style)

  # 3-4. Live sheets
  openxlsx::addWorksheet(wb, "Live_Matrix")
  openxlsx::writeData(wb, "Live_Matrix", x@live@opt_matrix, startRow = 2, headerStyle = hdr_style)
  tmp_live <- tempfile(fileext = ".png")
  ggplot2::ggsave(tmp_live, plot = plot_sensitivity(x@live, base_family, lang = lang), width = 7.5, height = 4.8, dpi = 150, bg = "white")
  openxlsx::insertImage(wb, "Live_Matrix", tmp_live, startCol = 1, startRow = nrow(x@live@opt_matrix) + 5, width = 7.5, height = 4.8)

  openxlsx::addWorksheet(wb, "Live_Detail")
  openxlsx::writeData(wb, "Live_Detail", x@live@grid_result, startRow = 2, headerStyle = hdr_style)

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
