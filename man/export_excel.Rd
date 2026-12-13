\name{export_excel}
\alias{export_excel}
\title{Export Analysis or Sensitivity Results to Excel}
\description{
An S7 generic function that exports either a \code{\link{PigMarketAnalysis}}
object (as a 5-sheet workbook with embedded \code{ggplot2} charts) or a
\code{\link{PigSensitivityAnalysis}} object (as a 2-sheet workbook with a
sensitivity heatmap) to an \code{.xlsx} file.
}
\usage{
export_excel(x, ...)
}
\arguments{
  \item{x}{A \code{\link{PigMarketAnalysis}} or \code{\link{PigSensitivityAnalysis}} object.}
  \item{...}{Additional arguments: \code{path} (output \code{.xlsx} file path) and \code{base_family} (font family for charts).}
}
\value{
Invisibly returns the output file path.
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
res <- analyze_market(read_pig_input(sample_file))
export_excel(res, tempfile(fileext = ".xlsx"))
}
}
