#' @export
analyze_market <- S7::new_generic("analyze_market", "x")

# helper สำหรับคำแนะนำการตัดสินใจ MOFFC
.moffc_decision <- function(inc_moffc) {
  ifelse(
    is.na(inc_moffc), "น้ำหนักฐานเปรียบเทียบ",
    ifelse(
      inc_moffc > 30, "เลี้ยงต่อ (กำไรเพิ่ม)",
      ifelse(inc_moffc >= -30, "จุดเหมาะสมที่สุด (จับขาย)", "หยุดเลี้ยง (ขาดทุนเพิ่ม)")
    )
  )
}

S7::method(analyze_market, PigMarketInput) <- function(x) {
  # ---------------------------------------------------------------------------
  # ส่วนที่ 1: 1_MOFFC_ระบบซาก_บาท
  # ---------------------------------------------------------------------------
  c_par <- x@carcass
  p_coef <- x@premium_coef
  carcass_yield <- c_par$hot_carcass_wt / c_par$farm_live_wt

  carcass_moffc <- x@fcr_carcass |>
    dplyr::mutate(
      carcass_wt        = live_wt * carcass_yield,
      base_value        = carcass_wt * c_par$carcass_base_price,
      premium_per_kg    = p_coef["a"] * live_wt^2 + p_coef["b"] * live_wt + p_coef["c"],
      premium_value     = carcass_wt * premium_per_kg,
      gross_value       = base_value + premium_value,
      inc_revenue       = gross_value - dplyr::lag(gross_value),
      wt_diff           = live_wt - dplyr::lag(live_wt),
      inc_feed_cost     = fcr * wt_diff * c_par$feed_price,
      inc_facility_cost = (wt_diff / c_par$late_adg) * c_par$facility_cost,
      inc_total_cost    = inc_feed_cost + inc_facility_cost,
      inc_moffc         = inc_revenue - inc_total_cost,
      decision          = .moffc_decision(inc_moffc)
    ) |>
    dplyr::select(-wt_diff)

  non_base_car <- carcass_moffc[-1, , drop = FALSE]
  opt_idx_car  <- max(1L, sum(non_base_car$inc_moffc > 0, na.rm = TRUE))
  carcass_opt  <- list(
    carcass_yield  = carcass_yield,
    optimum_weight = non_base_car$live_wt[opt_idx_car],
    inc_moffc      = non_base_car$inc_moffc[opt_idx_car]
  )

  # ---------------------------------------------------------------------------
  # ส่วนที่ 2: 2_สุ่มชั่ง_75ตัว
  # ---------------------------------------------------------------------------
  w <- x@live_weight$weight_kg
  n_wt      <- length(w)
  mean_wt   <- mean(w)
  median_wt <- stats::median(w)
  sd_wt     <- stats::sd(w)
  cv_wt     <- sd_wt / mean_wt
  min_wt    <- min(w)
  max_wt    <- max(w)
  range_wt  <- max_wt - min_wt

  cv_status <- if (cv_wt <= 0.10) {
    "ดีเยี่ยม (CV <= 10%)"
  } else if (cv_wt <= 0.12) {
    "ปานกลาง (10-12%)"
  } else {
    "ความแปรปรวนสูง (>12%)"
  }

  sampling_detail <- x@live_weight |>
    dplyr::mutate(diff_from_mean = weight_kg - mean_wt)

  sampling_stats <- data.frame(
    metric = c(
      "จำนวนสุกรที่ชั่งจริง (Sample Size, n)",
      "ค่าเฉลี่ยน้ำหนัก (Mean)",
      "ค่ามัธยฐาน (Median)",
      "ส่วนเบี่ยงเบนมาตรฐาน (SD)",
      "สัมประสิทธิ์การแปรผัน (CV%)",
      "น้ำหนักต่ำสุด (Min)",
      "น้ำหนักสูงสุด (Max)",
      "พิสัยความต่าง (Range = Max - Min)"
    ),
    value = c(n_wt, mean_wt, median_wt, sd_wt, cv_wt, min_wt, max_wt, range_wt),
    unit  = c("ตัว", "กก.", "กก.", "กก.", "%", "กก.", "กก.", "กก."),
    interpretation = c(
      "มาตรฐานขั้นต่ำ 75 ตัว",
      "ใช้เป็นค่ากลางของโรงเรือน",
      "ใกล้เคียง Mean = กระจายสมมาตร",
      "ความกระจายตัวของน้ำหนักในเล้า",
      cv_status,
      "ตัวที่เบาที่สุดในการสุ่ม",
      "ตัวที่หนักที่สุดในการสุ่ม",
      "ช่วงกว้างระหว่างตัวเบาสุด-หนักสุด"
    ),
    stringsAsFactors = FALSE
  )

  pen_levels <- unique(sampling_detail$pen)
  pen_summary <- sampling_detail |>
    dplyr::mutate(pen = factor(pen, levels = pen_levels)) |>
    dplyr::group_by(pen) |>
    dplyr::summarise(
      n         = dplyr::n(),
      mean_pen  = mean(weight_kg),
      diff_barn = mean_pen - mean_wt,
      status    = ifelse(
        diff_barn >= 3, "หนักกว่าเฉลี่ย (คัดจับก่อน)",
        ifelse(diff_barn <= -3, "เบากว่าเฉลี่ย (ขุนต่อ)", "ใกล้เคียงค่าเฉลี่ย")
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(pen = as.character(pen))

  # ---------------------------------------------------------------------------
  # ส่วนที่ 3: 3_พยากรณ์ช่วงน้ำหนัก (NORM.DIST)
  # ---------------------------------------------------------------------------
  h_par <- x@house
  bins_min <- c(0, seq(90, 140, by = 5))
  bins_max <- c(seq(90, 140, by = 5), Inf)
  bins_lbl <- c(
    "< 90", "90 - 95", "95 - 100", "100 - 105", "105 - 110", "110 - 115",
    "115 - 120", "120 - 125", "125 - 130", "130 - 135", "135 - 140", "> 140"
  )

  cdf_vals  <- ifelse(is.infinite(bins_max), 1, stats::pnorm(bins_max, mean_wt, sd_wt))
  prop_vals <- diff(c(0, cdf_vals))

  cut_plan <- ifelse(
    bins_min >= h_par$cut1_threshold, "รอบที่ 1 (Cut 1)",
    ifelse(bins_min >= h_par$cut2_threshold, "รอบที่ 2 (Cut 2)", "รอบปิดเล้า (Close-out)")
  )
  cut_note <- ifelse(
    cut_plan == "รอบที่ 1 (Cut 1)", "พร้อมจับขายทันที",
    ifelse(cut_plan == "รอบที่ 2 (Cut 2)", "จับขายในอีก 1-2 สัปดาห์", "เลี้ยงขุนต่อถึงปิดเล้า")
  )

  weight_forecast <- data.frame(
    weight_range = factor(bins_lbl, levels = bins_lbl),
    min_kg       = bins_min,
    max_kg       = bins_max,
    cdf          = cdf_vals,
    proportion   = prop_vals,
    n_pigs       = prop_vals * h_par$total_pigs,
    cut_plan     = cut_plan,
    note         = cut_note,
    stringsAsFactors = FALSE
  )

  cut_order <- c("รอบที่ 1 (Cut 1)", "รอบที่ 2 (Cut 2)", "รอบปิดเล้า (Close-out)")
  split_plan <- weight_forecast |>
    dplyr::mutate(cut_plan = factor(cut_plan, levels = cut_order)) |>
    dplyr::group_by(cut_plan) |>
    dplyr::summarise(
      n_pigs     = sum(n_pigs),
      proportion = sum(n_pigs) / h_par$total_pigs,
      n_trucks   = sum(n_pigs) / h_par$truck_capacity,
      .groups    = "drop"
    ) |>
    dplyr::mutate(cut_plan = as.character(cut_plan))

  split_total <- data.frame(
    cut_plan   = "รวมทั้งโรงเรือน",
    n_pigs     = sum(split_plan$n_pigs),
    proportion = sum(split_plan$proportion),
    n_trucks   = sum(split_plan$n_trucks),
    stringsAsFactors = FALSE
  )
  split_plan <- dplyr::bind_rows(split_plan, split_total)

  # ---------------------------------------------------------------------------
  # ส่วนที่ 4: 4_MOFFC_ขายมีชีวิต_บาท
  # ---------------------------------------------------------------------------
  f_par <- x@finisher_farm
  live_moffc <- x@fcr_live |>
    dplyr::mutate(
      actual_price = ifelse(
        live_wt < f_par$target_min,
        f_par$base_live_price - f_par$underweight_penalty,
        ifelse(
          live_wt <= f_par$target_max,
          f_par$base_live_price,
          f_par$base_live_price - ((live_wt - f_par$target_max) / 5) * f_par$overweight_pen_5kg
        )
      ),
      gross_revenue     = live_wt * actual_price,
      inc_revenue       = gross_revenue - dplyr::lag(gross_revenue),
      wt_diff           = live_wt - dplyr::lag(live_wt),
      days_added        = wt_diff / f_par$late_adg,
      inc_feed_cost     = fcr * wt_diff * f_par$feed_price,
      inc_facility_cost = days_added * f_par$facility_cost,
      inc_total_cost    = inc_feed_cost + inc_facility_cost,
      inc_moffc         = inc_revenue - inc_total_cost,
      decision          = .moffc_decision(inc_moffc)
    ) |>
    dplyr::select(-wt_diff)

  non_base_live <- live_moffc[-1, , drop = FALSE]
  opt_idx_live  <- max(1L, sum(non_base_live$inc_moffc > 0, na.rm = TRUE))
  live_opt <- list(
    optimum_weight = non_base_live$live_wt[opt_idx_live],
    inc_moffc      = non_base_live$inc_moffc[opt_idx_live]
  )

  # ---------------------------------------------------------------------------
  # ส่วนที่ 5: Dashboard_สรุปผล
  # ---------------------------------------------------------------------------
  cut1_row <- split_plan[split_plan$cut_plan == "รอบที่ 1 (Cut 1)", ]
  dashboard <- data.frame(
    kpi = c(
      "น้ำหนักส่งตลาดเหมาะสม (ระบบซาก)",
      "น้ำหนักส่งตลาดเหมาะสม (ขายมีชีวิต)",
      "น้ำหนักเฉลี่ยในโรงเรือน (Mean)",
      "ส่วนเบี่ยงเบนมาตรฐาน (SD)",
      "ความสม่ำเสมอของฝูง (CV%)",
      "สุกรพร้อมจับรอบที่ 1 (Cut 1)",
      "จำนวนเที่ยวรถรอบที่ 1"
    ),
    value = c(
      sprintf("%.0f กก.", carcass_opt$optimum_weight),
      sprintf("%.0f กก.", live_opt$optimum_weight),
      sprintf("%.2f กก.", mean_wt),
      sprintf("%.2f กก.", sd_wt),
      sprintf("%.2f%% (%s)", cv_wt * 100, cv_status),
      sprintf("%.1f ตัว (%.1f%%)", cut1_row$n_pigs, cut1_row$proportion * 100),
      sprintf("%.1f เที่ยวรถ", cut1_row$n_trucks)
    ),
    stringsAsFactors = FALSE
  )

  PigMarketAnalysis(
    input           = x,
    carcass_moffc   = carcass_moffc,
    carcass_opt     = carcass_opt,
    sampling_detail = sampling_detail,
    sampling_stats  = sampling_stats,
    pen_summary     = pen_summary,
    weight_forecast = weight_forecast,
    split_plan      = split_plan,
    live_moffc      = live_moffc,
    live_opt        = live_opt,
    dashboard       = dashboard
  )
}

S7::method(print, PigMarketAnalysis) <- function(x, ...) {
  cat("=== แดชบอร์ดสรุปผลการวิเคราะห์การตลาดสุกรขุน (pigmarketR) ===\n")
  print(x@dashboard, row.names = FALSE, right = FALSE)
  invisible(x)
}

S7::method(summary, PigMarketAnalysis) <- function(object, ...) {
  print(object)
  cat("\n--- แผนแบ่งรอบจับขาย (Split Marketing Plan) ---\n")
  print(object@split_plan, row.names = FALSE)
  invisible(object)
}
