\name{analyze_market}
\alias{analyze_market}
\title{Run Swine Market Weight Optimization and Split Marketing Analysis}
\description{
An S7 generic function that performs carcass-based MOFFC, 75-pig sampling
statistics, normal-distribution weight forecasting, split marketing planning,
and live-weight MOFFC analysis on a \code{\link{PigMarketInput}} object.
}
\usage{
analyze_market(x, ...)
}
\arguments{
  \item{x}{A \code{\link{PigMarketInput}} object.}
  \item{...}{Additional arguments passed to S7 methods.}
}
\value{
A \code{\link{PigMarketAnalysis}} S7 object.
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
inp <- read_pig_input(sample_file)
res <- analyze_market(inp)
summary(res)
}
}
