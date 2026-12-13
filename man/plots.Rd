\name{plots}
\alias{plot_carcass_moffc}
\alias{plot_carcass_premium}
\alias{plot_pen_weights}
\alias{plot_weight_distribution}
\alias{plot_live_moffc}
\title{ggplot2 Visualizations for PigMarketAnalysis Objects}
\description{
S7 generic plotting functions producing the five core charts for swine
finishing market analysis: carcass incremental MOFFC, carcass premium curve,
pen-by-pen average weights, normal-distribution weight forecast, and
live-weight incremental MOFFC. Supports both Thai (\code{"th"}) and English
(\code{"en"}) labels.
}
\usage{
plot_carcass_moffc(x, ...)

plot_carcass_premium(x, ...)

plot_pen_weights(x, ...)

plot_weight_distribution(x, ...)

plot_live_moffc(x, ...)
}
\arguments{
  \item{x}{A \code{\link{PigMarketAnalysis}} object.}
  \item{...}{Additional arguments, including \code{base_family} (e.g., \code{"Sarabun"} for Thai or \code{"sans"} for English) and \code{lang} (\code{"th"} or \code{"en"}; defaults to \code{x@lang}).}
}
\value{
A \code{ggplot2::ggplot} object.
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
res <- analyze_market(read_pig_input(sample_file))
plot_carcass_moffc(res, lang = "en")
plot_weight_distribution(res, lang = "en")
}
}
