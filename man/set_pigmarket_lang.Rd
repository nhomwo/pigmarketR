\name{set_pigmarket_lang}
\alias{set_pigmarket_lang}
\alias{get_pigmarket_lang}
\title{Set or Get Global Output Language for pigmarketR}
\description{
Sets or retrieves the global output language option (\code{pigmarketR.lang})
used across \code{read_pig_input()}, \code{analyze_market()}, \code{print()},
\code{summary()}, \code{plot()}, all \code{plot_*()} functions,
\code{run_sensitivity()}, and \code{export_excel()}.
}
\usage{
set_pigmarket_lang(lang = c("auto", "th", "en"))

get_pigmarket_lang()
}
\arguments{
  \item{lang}{Character scalar: \code{"auto"} (detect from workbook), \code{"th"} (Thai), or \code{"en"} (English).}
}
\value{
\code{set_pigmarket_lang()} invisibly returns the selected language string;
\code{get_pigmarket_lang()} returns the current setting (\code{"auto"}, \code{"th"}, or \code{"en"}).
}
\examples{
\dontrun{
set_pigmarket_lang("en")
# All subsequent results, prints, plots, and Excel exports will be in English
set_pigmarket_lang("auto")
}
}
