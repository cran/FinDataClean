#' Parse dates written in different formats
#'
#' @description
#' Converts a character vector of dates to class \code{Date}. Each element may
#' use any of the formats listed in \code{formats}; for every vector the
#' format that reads the most values is tried first, and the others are used
#' for the remaining values. Month names are read in English whatever the
#' computer's language settings. "Sept" is accepted for September, and Excel
#' serial day numbers (e.g. 41276 = 2013-01-02) are converted when
#' \code{excel = TRUE}.
#'
#' @param x A character (or factor, numeric, Date) vector of dates.
#' @param formats Character vector of date formats to try, written as in
#'   \code{\link[base]{strptime}}. Default \code{\link{default_date_formats}()}.
#' @param excel Logical; treat whole numbers between 20000 and 80000 as Excel
#'   serial dates (origin 1899-12-30). Default \code{TRUE}.
#' @param range Two dates; parsed dates outside this range are set to
#'   \code{NA} (default 1900-01-01 to one year after today).
#'
#' @return A vector of class \code{Date} the same length as \code{x}, with
#'   \code{NA} where no format applied.
#'
#' @seealso \code{\link{parse_numbers}}, \code{\link{DataClean}}
#'
#' @examples
#' parse_dates(c("02-Jan-13", "2013-01-02", "Jan 02, 2013", "19-Sept-13",
#'               "02/01/2013", "41276"))
#'
#' # US-style month/day/year
#' parse_dates(c("01/31/2013", "02/28/2013"), formats = "%m/%d/%Y")
#' @export
parse_dates <- function(x, formats = default_date_formats(), excel = TRUE,
                        range = c(as.Date("1900-01-01"), Sys.Date() + 366)) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x <- trimws(as.character(x))
  x <- gsub("\\s+", " ", x)
  x <- gsub("([^A-Za-z])Sept([^A-Za-z]|$)", "\\1Sep\\2", x, ignore.case = TRUE)
  x <- gsub("^Sept([^A-Za-z])", "Sep\\1", x, ignore.case = TRUE)
  out <- as.Date(rep(NA_character_, length(x)))
  todo <- !is.na(x) & x != ""
  if (!any(todo)) return(out)

  old <- Sys.getlocale("LC_TIME")
  on.exit(suppressWarnings(Sys.setlocale("LC_TIME", old)), add = TRUE)
  suppressWarnings(Sys.setlocale("LC_TIME", "C"))

  norm <- function(s) tolower(gsub("(^|[^0-9])0+([0-9])", "\\1\\2", s))
  try_fmt <- function(v, f) {
    d <- as.Date(v, format = f, optional = TRUE)
    # reject partial matches (e.g. "2013-01-02 junk") and impossible years
    ok <- !is.na(d)
    ok[ok] <- norm(format(d[ok], f)) == norm(v[ok]) &
      d[ok] >= range[1] & d[ok] <= range[2]
    d[!ok] <- NA
    d
  }
  # Work on distinct values only, then map back to x.
  vals <- unique(x[todo])
  res <- as.Date(rep(NA_character_, length(vals)))
  # The format that reads the most values goes first (decides dd/mm vs
  # mm/dd). It is chosen from an evenly spread sample of at most 200 values,
  # which keeps long series fast.
  smp <- if (length(vals) > 200) vals[unique(round(seq(1, length(vals),
                                                         length.out = 200)))]
         else vals
  hits <- vapply(formats, function(f) sum(!is.na(try_fmt(smp, f))), 0)
  formats <- formats[order(-hits)]
  for (f in formats) {
    need <- is.na(res)
    if (!any(need)) break
    res[need] <- try_fmt(vals[need], f)
  }
  out[todo] <- res[match(x[todo], vals)]
  if (excel) {
    need <- todo & is.na(out) & grepl("^[0-9]{5}$", x)
    if (any(need)) {
      n <- as.numeric(x[need])
      ok <- n > 20000 & n < 80000
      out[which(need)[ok]] <- as.Date(n[ok], origin = "1899-12-30")
    }
  }
  out[!is.na(out) & (out < range[1] | out > range[2])] <- NA
  out
}

#' Date formats tried by default
#'
#' @description Returns the date formats that \code{\link{parse_dates}} and
#'   \code{\link{DataClean}} try by default. Add your own with, e.g.,
#'   \code{c(default_date_formats(), "\%m/\%d/\%Y")}.
#' @return A character vector of \code{\link[base]{strptime}} formats.
#' @examples
#' default_date_formats()
#' @export
default_date_formats <- function() {
  c("%Y-%m-%d", "%d-%b-%y", "%d-%b-%Y", "%b %d, %Y", "%d %b %Y",
    "%d %B %Y", "%B %d, %Y", "%Y/%m/%d", "%d/%m/%Y", "%d.%m.%Y",
    "%d-%m-%Y", "%Y%m%d")
}

#' Parse numbers written with different decimal and thousands marks
#'
#' @description
#' Converts prices such as \code{"40061,75"}, \code{"1462.42"},
#' \code{"28,501.21"} or \code{"1.234,56"} to numbers. With
#' \code{decimal = "auto"} (default) the decimal mark is decided for the
#' whole vector: a value containing both marks shows which comes last
#' (the decimal mark); otherwise, if any value contains a point, the comma is
#' a thousands separator, and if no value contains a point the comma is the
#' decimal mark. Spaces, apostrophes and currency symbols are removed, and
#' codes such as \code{"#N/A"}, \code{"-"} or \code{"NULL"} become
#' \code{NA}.
#'
#' @param x A character (or numeric) vector.
#' @param decimal \code{"auto"} (default), \code{"."} or \code{","}.
#'
#' @return A numeric vector the same length as \code{x}.
#'
#' @seealso \code{\link{parse_dates}}, \code{\link{DataClean}}
#'
#' @examples
#' parse_numbers(c("40061,75", "753,44"))        # comma decimal
#' parse_numbers(c("28,501.21", "13.3"))         # comma thousands
#' parse_numbers(c("1.234,56", "998,10"))        # European style
#' parse_numbers(c("R 1 250.50", "#N/A", "-"))
#' @export
parse_numbers <- function(x, decimal = c("auto", ".", ",")) {
  decimal <- match.arg(decimal)
  if (is.numeric(x)) {
    x[!is.finite(x)] <- NA
    return(as.numeric(x))
  }
  x <- trimws(as.character(x))
  x <- gsub("[[:space:]\u00a0'$\u20ac\u00a3]", "", x)
  x <- gsub("^(R|ZAR|USD|EUR|GBP)", "", x)
  x[is.na(x) | toupper(x) %in% c("", "NA", "N/A", "NULL", "-", "#N/A",
                                 "NAN", "#VALUE!", "#DIV/0!", "#NUM!",
                                 "#REF!", "NONE", ".")] <- NA
  if (decimal == "auto") {
    both <- grepl("\\.", x) & grepl(",", x)
    if (any(both, na.rm = TRUE)) {
      last_comma <- regexpr(",[^,]*$", x[which(both)]) >
        regexpr("\\.[^.]*$", x[which(both)])
      decimal <- if (mean(last_comma) > 0.5) "," else "."
    } else if (any(grepl("\\.", x))) {
      decimal <- "."
    } else {
      decimal <- ","
    }
  }
  if (decimal == ".") {
    x <- gsub(",", "", x)
  } else {
    x <- gsub("\\.", "", x)
    x <- gsub(",", ".", x)
  }
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA
  out
}
