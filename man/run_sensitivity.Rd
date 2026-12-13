\name{run_sensitivity}
\alias{run_sensitivity}
\alias{plot_sensitivity}
\title{Two-Dimensional Feed and Pig Price Sensitivity Analysis}
\description{
S7 generics to evaluate how optimal marketing weight and incremental MOFFC
change across grids of feed prices and pig prices (\code{run_sensitivity}), and
to visualize the results as a \code{ggplot2} heatmap (\code{plot_sensitivity}).
}
\usage{
run_sensitivity(x, ...)

plot_sensitivity(x, ...)
}
\arguments{
  \item{x}{For \code{run_sensitivity}, a \code{\link{PigMarketInput}} or \code{\link{PigMarketAnalysis}} object. For \code{plot_sensitivity}, a \code{\link{PigSensitivityAnalysis}} object.}
  \item{...}{Additional arguments: \code{system} (\code{"carcass"} or \code{"live"}), \code{feed_prices}, \code{pig_prices}, or \code{base_family} for plotting.}
}
\value{
\code{run_sensitivity} returns a \code{\link{PigSensitivityAnalysis}} object.
\code{plot_sensitivity} returns a \code{ggplot} object.
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
res <- analyze_market(read_pig_input(sample_file))
sens <- run_sensitivity(res, system = "carcass")
print(sens)
plot_sensitivity(sens)
}
}
