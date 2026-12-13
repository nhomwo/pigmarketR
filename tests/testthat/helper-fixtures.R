make_sample_input <- function() {
  weights_75 <- c(
    109.5, 99.3, 117.3, 113.9, 129.3,
    117.2, 105.3, 97.2, 120.5, 110.7,
    113.2, 107.6, 92.9, 123.6, 119.1,
    116.4, 121.0, 100.9, 134.8, 110.7,
    117.8, 121.9, 85.2, 131.7, 114.6,
    96.1, 110.2, 142.9, 111.5, 99.0,
    112.3, 118.1, 107.5, 107.7, 126.5,
    122.8, 114.0, 113.3, 115.6, 109.5,
    113.9, 115.5, 129.6, 101.7, 124.0,
    131.7, 105.0, 116.0, 116.7, 112.3,
    109.0, 103.5, 90.7, 120.1, 79.5,
    119.4, 123.7, 103.1, 120.0, 121.6,
    121.6, 109.3, 117.7, 116.2, 105.5,
    108.5, 120.9, 108.3, 118.8, 115.0,
    111.6, 115.2, 117.6, 114.8, 116.0
  )

  live_weight <- data.frame(
    id        = seq_len(75),
    pen       = paste("คอกที่", rep(1:15, each = 5)),
    pig_no    = rep(1:5, times = 15),
    weight_kg = weights_75,
    stringsAsFactors = FALSE
  )

  fcr_carcass <- data.frame(
    live_wt = seq(100, 140, by = 5),
    fcr     = c(NA_real_, 2.95, 3.10, 3.25, 3.45, 3.65, 3.90, 4.20, 4.55)
  )

  fcr_live <- data.frame(
    live_wt = seq(90, 135, by = 5),
    fcr     = c(NA_real_, 2.75, 2.90, 3.05, 3.25, 3.45, 3.70, 3.95, 4.25, 4.60)
  )

  PigMarketInput(
    live_weight  = live_weight,
    fcr_carcass  = fcr_carcass,
    fcr_live     = fcr_live,
    carcass      = list(
      hot_carcass_wt = 90, farm_live_wt = 120, carcass_base_price = 96,
      feed_price = 16.5, late_adg = 0.9, facility_cost = 5.5
    ),
    premium_coef = c(a = -0.015, b = 3.6, c = -212.5),
    house        = list(
      total_pigs = 1000, cut1_threshold = 120, cut2_threshold = 110, truck_capacity = 120
    ),
    finisher_farm = list(
      base_live_price = 72, feed_price = 16.5, late_adg = 0.9, facility_cost = 5.5,
      target_min = 95, target_max = 120, overweight_pen_5kg = 2, underweight_penalty = 2
    )
  )
}
