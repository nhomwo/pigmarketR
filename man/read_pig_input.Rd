\name{read_pig_input}
\alias{read_pig_input}
\title{Read Swine Finishing Market Input Excel Workbook (Thai or English)}
\description{
Reads the five input worksheets (\code{live_weight}, \code{fcr}, \code{carcass},
\code{house}, and \code{finisher_farm}, or their Thai/English aliases) from an
Excel file and returns a validated \code{\link{PigMarketInput}} S7 object.
Automatically detects workbook language (\code{"th"} or \code{"en"}) when
\code{lang = "auto"}.
}
\usage{
read_pig_input(
  path,
  lang = c("auto", "th", "en"),
  premium_coef = c(a = -0.015, b = 3.6, c = -212.5),
  fcr_live = data.frame(
    live_wt = seq(90, 135, by = 5),
    fcr = c(NA_real_, 2.75, 2.90, 3.05, 3.25, 3.45, 3.70, 3.95, 4.25, 4.60)
  )
)
}
\arguments{
  \item{path}{Path to the input Excel (\code{.xlsx}) file.}
  \item{lang}{Language setting: \code{"auto"} (auto-detect from workbook text), \code{"th"} (Thai), or \code{"en"} (English).}
  \item{premium_coef}{Named numeric vector \code{c(a, b, c)} for the quadratic carcass premium model.}
  \item{fcr_live}{A \code{data.frame} with columns \code{live_wt} and \code{fcr} for the live-weight MOFFC calculation.}
}
\value{
A \code{\link{PigMarketInput}} S7 object.
}
\examples{
\dontrun{
# Thai sample workbook (auto-detected as "th")
th_file <- system.file("extdata", "sample_pig_input.xlsx", package = "pigmarketR")
inp_th  <- read_pig_input(th_file)

# English sample workbook (auto-detected as "en")
en_file <- system.file("extdata", "sample_pig_input_en.xlsx", package = "pigmarketR")
inp_en  <- read_pig_input(en_file)
}
}
