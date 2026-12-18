#' Raw prices of South African and foreign indices, exchange rates and Bitcoin
#'
#' Daily prices of 32 assets, January 2013 to November 2026, exactly as
#' downloaded from different sources: every asset has its own \code{Date}
#' column followed by its price column, with a blank column between assets.
#' Dates and numbers are stored as text in their original, mixed formats
#' (e.g. \code{"02-Jan-13"}, \code{"2013-01-02"}, \code{"Jan 02, 2013"};
#' \code{"40061,75"}, \code{"1462.42"}, \code{"28,501.21"}), and the assets
#' have different trading calendars, which makes it a realistic example for
#' \code{\link{DataClean}}.
#'
#' @format A data frame with 5,053 rows and 95 character columns, in 32
#'   groups of \code{Date}, price and a blank column (the last asset has no
#'   blank column). The assets are:
#' \itemize{
#'   \item Johannesburg Stock Exchange indices: JSE, PREC, FINANC, INDUST,
#'     RESOUR, TECH, REIT, SMALL, MID, STAPLE, SHAR.
#'   \item Foreign stock indices: SPX (United States), DAX40 (Germany),
#'     CAC40 (France), FTSE100 (United Kingdom), AEX (Netherlands), ASX
#'     (Australia), HSENG (Hong Kong), N225 (Japan), SENSEX (India), IBOV
#'     (Brazil), NSE (Nigeria).
#'   \item South African rand exchange rates: ZARJPY, ZAREUR, ZARUSD, ZARGBP,
#'     ZARAUD, ZARCNY, ZARINR, ZARBRL, ZARNGN.
#'   \item BTC: Bitcoin price (traded every day, including weekends).
#' }
#' @details The same data is installed as a CSV file, found with
#'   \code{system.file("extdata", "SAIndices_ForeignIndices_Forex_Cryptos.csv",
#'   package = "FinDataClean")}.
#' @source \url{https://github.com/Ntare2013/SAIndices_ForeignIndices_Forex_Cryptos}
#' @seealso \code{\link{DataClean}}
#' @examples
#' dim(SAIndices_ForeignIndices_Forex_Cryptos)
#' SAIndices_ForeignIndices_Forex_Cryptos[1:3, 1:8]
"SAIndices_ForeignIndices_Forex_Cryptos"
