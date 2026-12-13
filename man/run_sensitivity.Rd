\name{run_sensitivity}
\alias{run_sensitivity}
\alias{plot_sensitivity}
\alias{PigDualSensitivityAnalysis}
\title{Two-Dimensional Feed and Pig Price Sensitivity Analysis}
\description{
S7 generics to evaluate how optimal marketing weight and incremental MOFFC
change across grids of feed prices and pig prices (\code{run_sensitivity}), and
to visualize the results as \code{ggplot2} heatmaps (\code{plot_sensitivity}).
Supports the carcass system (\code{carcass_base_prices}), the farm live-weight
system (\code{base_live_prices}), or both simultaneously (\code{system = "both"}),
with Thai (\code{"th"}) and English (\code{"en"}) output support.
}
\usage{
run_sensitivity(x, ...)

plot_sensitivity(x, ...)
}
\arguments{
  \item{x}{For \code{run_sensitivity}, a \code{\link{PigMarketInput}} or \code{\link{PigMarketAnalysis}} object. For \code{plot_sensitivity}, a \code{\link{PigSensitivityAnalysis}} or \code{PigDualSensitivityAnalysis} object.}
  \item{...}{Additional arguments:
    \itemize{
      \item \code{system}: \code{"carcass"}, \code{"live"}, or \code{"both"}.
      \item \code{feed_prices}: Numeric vector of late-finishing feed prices (THB/kg).
      \item \code{carcass_base_prices}: Numeric vector of Carcass Base Prices (THB/kg carcass).
      \item \code{base_live_prices}: Numeric vector of Farm Base Live Prices within target weight range (THB/kg live weight).
      \item \code{pig_prices}: Optional alias for single-system price grid (backward compatibility).
      \item \code{base_family}: Font family for \code{ggplot2} labels (e.g., \code{"Sarabun"} or \code{"sans"}).
      \item \code{lang}: Output language: \code{"th"} or \code{"en"} (defaults to \code{x@lang}).
    }
  }
}
\value{
\code{run_sensitivity} returns a \code{\link{PigSensitivityAnalysis}} object (for \code{"carcass"} or \code{"live"})
or a \code{PigDualSensitivityAnalysis} object (for \code{"both"}).
\code{plot_sensitivity} returns a \code{ggplot} object (or combined \code{patchwork} / list of \code{ggplot} objects for \code{"both"}).
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")
res <- analyze_market(read_pig_input(sample_file))

sens_both <- run_sensitivity(
  res,
  system              = "both",
  feed_prices         = c(14.5, 15.5, 16.5, 17.5, 18.5),
  carcass_base_prices = c(86, 91, 96, 101, 106),
  base_live_prices    = c(62, 67, 72, 77, 82),
  lang                = "en"
)
print(sens_both)
plot_sensitivity(sens_both, lang = "en")
export_excel(sens_both, tempfile(fileext = ".xlsx"), lang = "en")
}
}
