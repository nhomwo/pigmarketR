#' @export
analyze_market <- S7::new_generic("analyze_market", "x")

# Helper for localized MOFFC decision labels
.moffc_decision <- function(inc_moffc, tr) {
  ifelse(
    is.na(inc_moffc), tr$dec_base,
    ifelse(
      inc_moffc > 30, tr$dec_keep,
      ifelse(inc_moffc >= -30, tr$dec_opt, tr$dec_stop)
    )
  )
}

S7::method(analyze_market, PigMarketInput) <- function(x, lang = NULL) {
  lang <- .resolve_lang(lang, x@lang)
  tr   <- .i18n(lang)

  # ---------------------------------------------------------------------------
  # Part 1: Carcass-based MOFFC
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
      decision          = .moffc_decision(inc_moffc, tr)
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
  # Part 2: Barn weight sampling statistics (75 pigs)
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
    tr$cv_good
  } else if (cv_wt <= 0.12) {
    tr$cv_mod
  } else {
    tr$cv_high
  }

  sampling_detail <- x@live_weight |>
    dplyr::mutate(
      pen = .normalize_pen_labels(pen, lang),
      diff_from_mean = weight_kg - mean_wt
    )

  stat_interp <- tr$stat_interp
  stat_interp[5] <- cv_status

  sampling_stats <- data.frame(
    metric         = tr$stat_metrics,
    value          = c(n_wt, mean_wt, median_wt, sd_wt, cv_wt, min_wt, max_wt, range_wt),
    unit           = tr$stat_units,
    interpretation = stat_interp,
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
        diff_barn >= 3, tr$pen_heavy,
        ifelse(diff_barn <= -3, tr$pen_light, tr$pen_avg)
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(pen = as.character(pen))

  # ---------------------------------------------------------------------------
  # Part 3: Normal-distribution weight forecast & split marketing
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
    bins_min >= h_par$cut1_threshold, tr$cut1,
    ifelse(bins_min >= h_par$cut2_threshold, tr$cut2, tr$closeout)
  )
  cut_note <- ifelse(
    cut_plan == tr$cut1, tr$note_cut1,
    ifelse(cut_plan == tr$cut2, tr$note_cut2, tr$note_cl)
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

  cut_order <- c(tr$cut1, tr$cut2, tr$closeout)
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
    cut_plan   = tr$cut_total,
    n_pigs     = sum(split_plan$n_pigs),
    proportion = sum(split_plan$proportion),
    n_trucks   = sum(split_plan$n_trucks),
    stringsAsFactors = FALSE
  )
  split_plan <- dplyr::bind_rows(split_plan, split_total)

  # ---------------------------------------------------------------------------
  # Part 4: Farm-gate live-weight MOFFC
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
      decision          = .moffc_decision(inc_moffc, tr)
    ) |>
    dplyr::select(-wt_diff)

  non_base_live <- live_moffc[-1, , drop = FALSE]
  opt_idx_live  <- max(1L, sum(non_base_live$inc_moffc > 0, na.rm = TRUE))
  live_opt <- list(
    optimum_weight = non_base_live$live_wt[opt_idx_live],
    inc_moffc      = non_base_live$inc_moffc[opt_idx_live]
  )

  # ---------------------------------------------------------------------------
  # Part 5: Summary dashboard
  # ---------------------------------------------------------------------------
  cut1_row <- split_plan[split_plan$cut_plan == tr$cut1, ]
  dashboard <- data.frame(
    kpi = tr$kpi,
    value = c(
      sprintf("%.0f %s", carcass_opt$optimum_weight, tr$u_kg),
      sprintf("%.0f %s", live_opt$optimum_weight, tr$u_kg),
      sprintf("%.2f %s", mean_wt, tr$u_kg),
      sprintf("%.2f %s", sd_wt, tr$u_kg),
      sprintf("%.2f%% (%s)", cv_wt * 100, cv_status),
      sprintf("%.1f %s (%.1f%%)", cut1_row$n_pigs, tr$u_pigs, cut1_row$proportion * 100),
      sprintf("%.1f %s", cut1_row$n_trucks, tr$u_loads)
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
    dashboard       = dashboard,
    lang            = lang
  )
}

S7::method(print, PigMarketAnalysis) <- function(x, lang = NULL, ...) {
  target_lang <- .resolve_lang(lang, x@lang)
  if (target_lang != x@lang) {
    x <- analyze_market(x@input, lang = target_lang)
  }
  tr <- .i18n(target_lang)
  cat(tr$hdr_dash)
  print(x@dashboard, row.names = FALSE, right = FALSE)
  invisible(x)
}

S7::method(summary, PigMarketAnalysis) <- function(object, lang = NULL, ...) {
  target_lang <- .resolve_lang(lang, object@lang)
  if (target_lang != object@lang) {
    object <- analyze_market(object@input, lang = target_lang)
  }
  tr <- .i18n(target_lang)
  print(object, lang = target_lang)
  cat(tr$hdr_split)
  print(object@split_plan, row.names = FALSE)
  invisible(object)
}
