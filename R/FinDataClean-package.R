#' FinDataClean: Cleaning Financial Time Series Data from Different Sources
#'
#' @description
#' Financial time series are often downloaded from different websites, each
#' with its own date format, number format and trading calendar. Cleaning
#' them so that only matching dates are kept usually takes a long time and
#' advanced spreadsheet skills. FinDataClean does it in one command,
#' \code{\link{DataClean}}():
#'
#' \itemize{
#'   \item \code{\link{DataClean}}: from a CSV file (or data frame) of
#'     side-by-side Date/price pairs, returns clean prices and log returns
#'     with identical dates, after removing zero and negative prices and
#'     returns outside (-0.999, 0.999).
#'   \item \code{\link{SaveClean}}: writes the two CSV files.
#'   \item \code{\link{parse_dates}}, \code{\link{parse_numbers}}: the date
#'     and number readers used by \code{DataClean()}, available on their own.
#' }
#'
#' Only base R is needed. The raw example data
#' \code{\link{SAIndices_ForeignIndices_Forex_Cryptos}} is included both as a
#' data set and as the original CSV file
#' (\code{system.file("extdata", "SAIndices_ForeignIndices_Forex_Cryptos.csv",
#' package = "FinDataClean")}). See \code{vignette("FinDataClean")} for a
#' step-by-step guide.
#'
#' @references
#' R Core Team (2026). \emph{R: A Language and Environment for Statistical
#' Computing}. R Foundation for Statistical Computing, Vienna, Austria.
#' \url{https://www.R-project.org/}
#'
#' @keywords internal
"_PACKAGE"
