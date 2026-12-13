# Shared ggplot2 theme supporting Thai & English fonts
.pig_theme <- function(base_family = "sans") {
  ggplot2::theme_minimal(base_size = 12, base_family = base_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 13),
      plot.subtitle = ggplot2::element_text(color = "grey30", size = 10),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' @export
plot_carcass_moffc <- S7::new_generic("plot_carcass_moffc", "x")
#' @export
plot_carcass_premium <- S7::new_generic("plot_carcass_premium", "x")
#' @export
plot_pen_weights <- S7::new_generic("plot_pen_weights", "x")
#' @export
plot_weight_distribution <- S7::new_generic("plot_weight_distribution", "x")
#' @export
plot_live_moffc <- S7::new_generic("plot_live_moffc", "x")

# 1. Carcass MOFFC plot
S7::method(plot_carcass_moffc, PigMarketAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  tr   <- .i18n(lang)

  df <- x@carcass_moffc[-1, , drop = FALSE] |>
    dplyr::select(live_wt, inc_revenue, inc_total_cost, inc_moffc) |>
    tidyr::pivot_longer(
      cols = c(inc_revenue, inc_total_cost, inc_moffc),
      names_to = "series", values_to = "baht"
    ) |>
    dplyr::mutate(
      series = factor(
        series,
        levels = c("inc_revenue", "inc_total_cost", "inc_moffc"),
        labels = tr$series_lbl
      )
    )

  opt_wt <- x@carcass_opt$optimum_weight

  ggplot2::ggplot(df, ggplot2::aes(x = live_wt, y = baht, color = series)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    ggplot2::geom_vline(xintercept = opt_wt, linetype = "dotted", color = "#1B7837", linewidth = 0.9) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::scale_color_manual(values = c("#1F77B4", "#D62728", "#2CA02C")) +
    ggplot2::scale_x_continuous(breaks = unique(df$live_wt)) +
    ggplot2::labs(
      title    = tr$car_title,
      subtitle = sprintf(tr$car_sub, opt_wt, x@carcass_opt$inc_moffc),
      x        = tr$x_live_wt,
      y        = tr$y_baht_pig
    ) +
    .pig_theme(base_family)
}

# 2. Carcass Premium curve
S7::method(plot_carcass_premium, PigMarketAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  tr   <- .i18n(lang)
  df   <- x@carcass_moffc

  ggplot2::ggplot(df, ggplot2::aes(x = live_wt, y = premium_per_kg)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_line(color = "#FF7F0E", linewidth = 1.2) +
    ggplot2::geom_point(color = "#FF7F0E", size = 2.8) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%+.2f", premium_per_kg)),
      vjust = -0.9, size = 3.2, family = base_family
    ) +
    ggplot2::scale_x_continuous(breaks = df$live_wt) +
    ggplot2::labs(
      title = tr$prem_title,
      x     = tr$x_live_wt,
      y     = tr$prem_y
    ) +
    .pig_theme(base_family)
}

# 3. Sampled pen mean weights
S7::method(plot_pen_weights, PigMarketAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  if (lang != x@lang) {
    x <- analyze_market(x@input, lang = lang)
  }
  tr <- .i18n(lang)

  df <- x@pen_summary
  df$pen <- factor(df$pen, levels = df$pen)
  barn_mean <- mean(x@sampling_detail$weight_kg)

  fill_vals <- stats::setNames(
    c("#2CA02C", "#4E79A7", "#E15759"),
    c(tr$pen_heavy, tr$pen_avg, tr$pen_light)
  )

  ggplot2::ggplot(df, ggplot2::aes(x = pen, y = mean_pen, fill = status)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_hline(yintercept = barn_mean, linetype = "dashed", color = "#D62728", linewidth = 0.9) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.1f", mean_pen)),
      vjust = -0.4, size = 3, family = base_family
    ) +
    ggplot2::scale_fill_manual(values = fill_vals) +
    ggplot2::labs(
      title    = tr$pen_title,
      subtitle = sprintf(tr$pen_sub, barn_mean),
      x        = tr$pen_x,
      y        = tr$pen_y
    ) +
    .pig_theme(base_family) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

# 4. Normal-distribution weight forecast
S7::method(plot_weight_distribution, PigMarketAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  if (lang != x@lang) {
    x <- analyze_market(x@input, lang = lang)
  }
  tr <- .i18n(lang)
  df <- x@weight_forecast

  fill_vals <- stats::setNames(
    c("#2CA02C", "#F28E2B", "#4E79A7"),
    c(tr$cut1, tr$cut2, tr$closeout)
  )

  ggplot2::ggplot(df, ggplot2::aes(x = weight_range, y = n_pigs, fill = cut_plan)) +
    ggplot2::geom_col(width = 0.75) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.0f", n_pigs)),
      vjust = -0.4, size = 3.2, family = base_family
    ) +
    ggplot2::scale_fill_manual(values = fill_vals) +
    ggplot2::labs(
      title    = tr$dist_title,
      subtitle = sprintf(tr$dist_sub, scales::comma(x@input@house$total_pigs)),
      x        = tr$dist_x,
      y        = tr$dist_y
    ) +
    .pig_theme(base_family) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1))
}

# 5. Live-weight MOFFC plot
S7::method(plot_live_moffc, PigMarketAnalysis) <- function(x, base_family = "sans", lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  tr   <- .i18n(lang)

  df <- x@live_moffc[-1, , drop = FALSE] |>
    dplyr::select(live_wt, inc_revenue, inc_total_cost, inc_moffc) |>
    tidyr::pivot_longer(
      cols = c(inc_revenue, inc_total_cost, inc_moffc),
      names_to = "series", values_to = "baht"
    ) |>
    dplyr::mutate(
      series = factor(
        series,
        levels = c("inc_revenue", "inc_total_cost", "inc_moffc"),
        labels = tr$series_lbl
      )
    )

  opt_wt <- x@live_opt$optimum_weight

  ggplot2::ggplot(df, ggplot2::aes(x = live_wt, y = baht, color = series)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
    ggplot2::geom_vline(xintercept = opt_wt, linetype = "dotted", color = "#1B7837", linewidth = 0.9) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::scale_color_manual(values = c("#1F77B4", "#D62728", "#2CA02C")) +
    ggplot2::scale_x_continuous(breaks = unique(df$live_wt)) +
    ggplot2::labs(
      title    = tr$live_title,
      subtitle = sprintf(tr$live_sub, opt_wt, x@live_opt$inc_moffc),
      x        = tr$x_live_wt,
      y        = tr$y_baht_pig
    ) +
    .pig_theme(base_family)
}

# S7 Method for base::plot()
S7::method(plot, PigMarketAnalysis) <- function(
    x,
    type = c("dashboard", "carcass_moffc", "carcass_premium", "pen_weights", "weight_dist", "live_moffc"),
    base_family = "sans",
    lang = NULL,
    ...
) {
  type <- match.arg(type)
  switch(
    type,
    carcass_moffc   = plot_carcass_moffc(x, base_family = base_family, lang = lang),
    carcass_premium = plot_carcass_premium(x, base_family = base_family, lang = lang),
    pen_weights     = plot_pen_weights(x, base_family = base_family, lang = lang),
    weight_dist     = plot_weight_distribution(x, base_family = base_family, lang = lang),
    live_moffc      = plot_live_moffc(x, base_family = base_family, lang = lang),
    dashboard       = {
      p1 <- plot_carcass_moffc(x, base_family = base_family, lang = lang)
      p2 <- plot_weight_distribution(x, base_family = base_family, lang = lang)
      if (requireNamespace("patchwork", quietly = TRUE)) {
        p1 / p2
      } else {
        list(carcass_moffc = p1, weight_distribution = p2)
      }
    }
  )
}
