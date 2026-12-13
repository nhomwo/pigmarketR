#' @export
PigMarketInput <- S7::new_class(
  "PigMarketInput",
  properties = list(
    live_weight  = S7::class_data.frame,
    fcr_carcass  = S7::class_data.frame,
    fcr_live     = S7::class_data.frame,
    carcass      = S7::class_list,
    premium_coef = S7::new_property(
      S7::class_numeric,
      default = c(a = -0.015, b = 3.6, c = -212.5)
    ),
    house         = S7::class_list,
    finisher_farm = S7::class_list,
    lang          = S7::new_property(S7::class_character, default = "th")
  ),
  validator = function(self) {
    if (nrow(self@live_weight) == 0) {
      return("@live_weight must contain at least 1 row")
    }
    if (!all(c("pen", "weight_kg") %in% names(self@live_weight))) {
      return("@live_weight must contain columns 'pen' and 'weight_kg'")
    }
    if (any(self@live_weight$weight_kg <= 0, na.rm = TRUE)) {
      return("All pig weights in @live_weight$weight_kg must be > 0")
    }
    if (length(self@premium_coef) != 3) {
      return("@premium_coef must have length 3 (a, b, c)")
    }
    if (self@house$total_pigs <= 0 || self@house$truck_capacity <= 0) {
      return("total_pigs and truck_capacity must be > 0")
    }
    if (length(self@lang) != 1 || !self@lang %in% c("th", "en")) {
      return("@lang must be either 'th' or 'en'")
    }
    NULL
  }
)

#' @export
PigMarketAnalysis <- S7::new_class(
  "PigMarketAnalysis",
  properties = list(
    input           = PigMarketInput,
    carcass_moffc   = S7::class_data.frame,
    carcass_opt     = S7::class_list,
    sampling_detail = S7::class_data.frame,
    sampling_stats  = S7::class_data.frame,
    pen_summary     = S7::class_data.frame,
    weight_forecast = S7::class_data.frame,
    split_plan      = S7::class_data.frame,
    live_moffc      = S7::class_data.frame,
    live_opt        = S7::class_list,
    dashboard       = S7::class_data.frame,
    lang            = S7::new_property(S7::class_character, default = "th")
  ),
  validator = function(self) {
    if (length(self@lang) != 1 || !self@lang %in% c("th", "en")) {
      return("@lang must be either 'th' or 'en'")
    }
    NULL
  }
)

#' @export
PigSensitivityAnalysis <- S7::new_class(
  "PigSensitivityAnalysis",
  properties = list(
    system      = S7::class_character,
    base_feed   = S7::class_numeric,
    base_price  = S7::class_numeric,
    grid_result = S7::class_data.frame,
    opt_matrix  = S7::class_data.frame,
    lang        = S7::new_property(S7::class_character, default = "th")
  ),
  validator = function(self) {
    if (!self@system %in% c("carcass", "live")) {
      return("@system must be 'carcass' or 'live'")
    }
    if (nrow(self@grid_result) == 0) {
      return("@grid_result must contain at least 1 row")
    }
    if (length(self@lang) != 1 || !self@lang %in% c("th", "en")) {
      return("@lang must be either 'th' or 'en'")
    }
    NULL
  }
)

#' @export
PigDualSensitivityAnalysis <- S7::new_class(
  "PigDualSensitivityAnalysis",
  properties = list(
    carcass     = PigSensitivityAnalysis,
    live        = PigSensitivityAnalysis,
    feed_prices = S7::class_numeric,
    lang        = S7::new_property(S7::class_character, default = "th")
  ),
  validator = function(self) {
    if (self@carcass@system != "carcass") {
      return("@carcass must be a sensitivity analysis for system 'carcass'")
    }
    if (self@live@system != "live") {
      return("@live must be a sensitivity analysis for system 'live'")
    }
    if (length(self@feed_prices) == 0 || any(self@feed_prices <= 0, na.rm = TRUE)) {
      return("@feed_prices must contain values > 0")
    }
    if (length(self@lang) != 1 || !self@lang %in% c("th", "en")) {
      return("@lang must be either 'th' or 'en'")
    }
    NULL
  }
)
