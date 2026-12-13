# กำหนด theme กลางที่รองรับฟอนต์ภาษาไทย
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

# 1. กราฟ MOFFC ระบบซาก
S7::method(plot_carcass_moffc, PigMarketAnalysis) <- function(x, base_family = "sans") {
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
        labels = c("รายได้ส่วนเพิ่ม (บาท)", "ต้นทุนเพิ่มรวม (บาท)", "Incremental MOFFC (บาท)")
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
      title = "วิเคราะห์รายได้ส่วนเพิ่ม ต้นทุนเพิ่ม และ Incremental MOFFC (ระบบซาก)",
      subtitle = sprintf("น้ำหนักส่งตลาดเหมาะสมที่สุด = %.0f กก. (Inc. MOFFC = %+.2f บาท/ตัว)",
                         opt_wt, x@carcass_opt$inc_moffc),
      x = "น้ำหนักมีชีวิต (กก.)",
      y = "บาท / ตัว"
    ) +
    .pig_theme(base_family)
}

# 2. กราฟเส้นโค้งมูลค่าส่วนเพิ่ม (Premium Value)
S7::method(plot_carcass_premium, PigMarketAnalysis) <- function(x, base_family = "sans") {
  df <- x@carcass_moffc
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
      title = "เส้นโค้งมูลค่าส่วนเพิ่ม (Premium Value: บาท/กก.ซาก)",
      x = "น้ำหนักมีชีวิต (กก.)",
      y = "Premium Value (บาท/กก.ซาก)"
    ) +
    .pig_theme(base_family)
}

# 3. กราฟน้ำหนักเฉลี่ยรายคอก (15 คอก)
S7::method(plot_pen_weights, PigMarketAnalysis) <- function(x, base_family = "sans") {
  df <- x@pen_summary
  df$pen <- factor(df$pen, levels = df$pen)
  barn_mean <- x@sampling_stats$value[x@sampling_stats$metric == "ค่าเฉลี่ยน้ำหนัก (Mean)"]

  ggplot2::ggplot(df, ggplot2::aes(x = pen, y = mean_pen, fill = status)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_hline(yintercept = barn_mean, linetype = "dashed", color = "#D62728", linewidth = 0.9) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.1f", mean_pen)),
      vjust = -0.4, size = 3, family = base_family
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "หนักกว่าเฉลี่ย (คัดจับก่อน)" = "#2CA02C",
        "ใกล้เคียงค่าเฉลี่ย"          = "#4E79A7",
        "เบากว่าเฉลี่ย (ขุนต่อ)"      = "#E15759"
      )
    ) +
    ggplot2::labs(
      title = "น้ำหนักเฉลี่ยรายคอกจากการสุ่มชั่ง (กก.)",
      subtitle = sprintf("เส้นประสีแดง = ค่าเฉลี่ยโรงเรือน (%.2f กก.)", barn_mean),
      x = "คอกที่สุ่ม",
      y = "น้ำหนักเฉลี่ย (กก.)"
    ) +
    .pig_theme(base_family) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

# 4. กราฟการกระจายตัวของจำนวนสุกรรายช่วงน้ำหนัก (NORM.DIST)
S7::method(plot_weight_distribution, PigMarketAnalysis) <- function(x, base_family = "sans") {
  df <- x@weight_forecast
  ggplot2::ggplot(df, ggplot2::aes(x = weight_range, y = n_pigs, fill = cut_plan)) +
    ggplot2::geom_col(width = 0.75) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.0f", n_pigs)),
      vjust = -0.4, size = 3.2, family = base_family
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "รอบที่ 1 (Cut 1)"       = "#2CA02C",
        "รอบที่ 2 (Cut 2)"       = "#F28E2B",
        "รอบปิดเล้า (Close-out)" = "#4E79A7"
      )
    ) +
    ggplot2::labs(
      title = "พยากรณ์จำนวนสุกรในโรงเรือนรายช่วงน้ำหนัก (Normal Distribution)",
      subtitle = sprintf("จำนวนสุกรทั้งหมด = %s ตัว", scales::comma(x@input@house$total_pigs)),
      x = "ช่วงน้ำหนัก (กก.)",
      y = "จำนวนสุกรคาดการณ์ (ตัว)"
    ) +
    .pig_theme(base_family) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1))
}

# 5. กราฟ MOFFC ระบบขายสุกรมีชีวิต
S7::method(plot_live_moffc, PigMarketAnalysis) <- function(x, base_family = "sans") {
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
        labels = c("รายได้ส่วนเพิ่ม (บาท)", "ต้นทุนเพิ่มรวม (บาท)", "Incremental MOFFC (บาท)")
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
      title = "วิเคราะห์กำไรส่วนเพิ่ม (Incremental MOFFC) — ระบบขายสุกรมีชีวิต",
      subtitle = sprintf("น้ำหนักจับขายที่แนะนำ = %.0f กก. (Inc. MOFFC = %+.2f บาท/ตัว)",
                         opt_wt, x@live_opt$inc_moffc),
      x = "น้ำหนักมีชีวิต (กก.)",
      y = "บาท / ตัว"
    ) +
    .pig_theme(base_family)
}

# S7 Method สำหรับ base::plot()
S7::method(plot, PigMarketAnalysis) <- function(
    x,
    type = c("dashboard", "carcass_moffc", "carcass_premium", "pen_weights", "weight_dist", "live_moffc"),
    base_family = "sans",
    ...
) {
  type <- match.arg(type)
  switch(
    type,
    carcass_moffc   = plot_carcass_moffc(x, base_family = base_family),
    carcass_premium = plot_carcass_premium(x, base_family = base_family),
    pen_weights     = plot_pen_weights(x, base_family = base_family),
    weight_dist     = plot_weight_distribution(x, base_family = base_family),
    live_moffc      = plot_live_moffc(x, base_family = base_family),
    dashboard       = {
      p1 <- plot_carcass_moffc(x, base_family = base_family)
      p2 <- plot_weight_distribution(x, base_family = base_family)
      if (requireNamespace("patchwork", quietly = TRUE)) {
        p1 / p2
      } else {
        list(carcass_moffc = p1, weight_distribution = p2)
      }
    }
  )
}
