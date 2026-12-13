\name{export_excel}
\alias{export_excel}
\title{Export Analysis or Sensitivity Results to Excel}
\description{
An S7 generic function that exports a \code{\link{PigMarketAnalysis}}
object (as a 5-sheet workbook with embedded \code{ggplot2} charts), a
\code{\link{PigSensitivityAnalysis}} object (2-sheet workbook), or a
\code{\link{PigDualSensitivityAnalysis}} object (4-sheet workbook) to an
\code{.xlsx} file in Thai (\code{"th"}) or English (\code{"en"}).
}
\usage{
export_excel(x, ...)
}
\arguments{
  \item{x}{A \code{\link{PigMarketAnalysis}}, \code{\link{PigSensitivityAnalysis}}, or \code{\link{PigDualSensitivityAnalysis}} object.}
  \item{...}{Additional arguments: \code{path} (output \code{.xlsx} file path), \code{base_family} (font family for charts), and \code{lang} (\code{"th"} or \code{"en"}; defaults to \code{x@lang}).}
}
\value{
Invisibly returns the output file path.
}
\examples{
\dontrun{
sample_file <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")
res <- analyze_market(read_pig_input(sample_file))
export_excel(res, tempfile(fileext = ".xlsx"), lang = "en")
}
}
