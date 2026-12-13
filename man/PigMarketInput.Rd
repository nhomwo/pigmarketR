\name{PigMarketInput}
\alias{PigMarketInput}
\alias{PigMarketAnalysis}
\alias{PigSensitivityAnalysis}
\title{S7 Classes for Swine Finishing Market Analysis}
\description{
S7 classes representing input data (\code{PigMarketInput}), full market
optimization and split-marketing results (\code{PigMarketAnalysis}), and
two-dimensional price/feed sensitivity analysis (\code{PigSensitivityAnalysis}).
All classes include a \code{lang} property supporting Thai (\code{"th"}) and
English (\code{"en"}) outputs.
}
\usage{
PigMarketInput(
  live_weight = S7::class_missing,
  fcr_carcass = S7::class_missing,
  fcr_live = S7::class_missing,
  carcass = S7::class_missing,
  premium_coef = c(a = -0.015, b = 3.6, c = -212.5),
  house = S7::class_missing,
  finisher_farm = S7::class_missing,
  lang = "th"
)

PigMarketAnalysis(
  input = S7::class_missing,
  carcass_moffc = S7::class_missing,
  carcass_opt = S7::class_missing,
  sampling_detail = S7::class_missing,
  sampling_stats = S7::class_missing,
  pen_summary = S7::class_missing,
  weight_forecast = S7::class_missing,
  split_plan = S7::class_missing,
  live_moffc = S7::class_missing,
  live_opt = S7::class_missing,
  dashboard = S7::class_missing,
  lang = "th"
)

PigSensitivityAnalysis(
  system = S7::class_missing,
  base_feed = S7::class_missing,
  base_price = S7::class_missing,
  grid_result = S7::class_missing,
  opt_matrix = S7::class_missing,
  lang = "th"
)
}
\arguments{
  \item{live_weight}{A \code{data.frame} of sampled pig weights with columns \code{id}, \code{pen}, \code{pig_no}, and \code{weight_kg}.}
  \item{fcr_carcass}{A \code{data.frame} with columns \code{live_wt} and \code{fcr} for the carcass marketing system.}
  \item{fcr_live}{A \code{data.frame} with columns \code{live_wt} and \code{fcr} for the live-weight marketing system.}
  \item{carcass}{A named \code{list} of carcass system parameters (\code{hot_carcass_wt}, \code{farm_live_wt}, \code{carcass_base_price}, \code{feed_price}, \code{late_adg}, \code{facility_cost}).}
  \item{premium_coef}{A numeric vector of length 3 (\code{a}, \code{b}, \code{c}) for the quadratic carcass premium equation \eqn{y = ax^2 + bx + c}.}
  \item{house}{A named \code{list} of barn parameters (\code{total_pigs}, \code{cut1_threshold}, \code{cut2_threshold}, \code{truck_capacity}).}
  \item{finisher_farm}{A named \code{list} of live-weight marketing parameters (\code{base_live_price}, \code{feed_price}, \code{late_adg}, \code{facility_cost}, \code{target_min}, \code{target_max}, \code{overweight_pen_5kg}, \code{underweight_penalty}).}
  \item{input}{A \code{PigMarketInput} object.}
  \item{carcass_moffc, live_moffc}{Data frames of incremental MOFFC tables.}
  \item{carcass_opt, live_opt}{Named lists containing optimum market weight and incremental MOFFC.}
  \item{sampling_detail, sampling_stats, pen_summary}{Data frames summarizing 75-pig barn weight sampling.}
  \item{weight_forecast, split_plan}{Data frames for normal-distribution weight forecasting and split marketing.}
  \item{dashboard}{A summary KPI data frame.}
  \item{system}{Character string: \code{"carcass"} or \code{"live"}.}
  \item{base_feed, base_price}{Numeric baseline feed price and pig price.}
  \item{grid_result, opt_matrix}{Long-format and wide-format sensitivity analysis tables.}
  \item{lang}{Character scalar specifying output language: \code{"th"} (Thai) or \code{"en"} (English).}
}
\value{
An S7 object of class \code{PigMarketInput}, \code{PigMarketAnalysis}, or \code{PigSensitivityAnalysis}.
}
\seealso{
\code{\link{read_pig_input}}, \code{\link{analyze_market}}, \code{\link{run_sensitivity}}
}
