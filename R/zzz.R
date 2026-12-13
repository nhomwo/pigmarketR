.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}

utils::globalVariables(c(
  "live_wt", "carcass_wt", "premium_per_kg", "base_value", "premium_value",
  "gross_value", "wt_diff", "fcr", "inc_feed_cost", "inc_facility_cost",
  "inc_revenue", "inc_total_cost", "inc_moffc", "weight_kg", "pen",
  "mean_pen", "diff_barn", "n_pigs", "actual_price", "gross_revenue",
  "days_added", "series", "baht", "status", "weight_range", "cut_plan",
  "feed_price", "pig_price", "optimum_weight", "feed_f", "pig_f", "label"
))
