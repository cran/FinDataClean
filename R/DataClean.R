#' Clean financial prices and compute log returns with matching dates
#'
#' @description
#' Takes asset prices downloaded from different sources, laid out as
#' side-by-side \code{Date}/price pairs (each asset with its own
#' \code{Date} column, possibly with blank columns in between and with
#' different date and number formats), and returns two clean data sets with
#' identical dates: one of prices and one of log returns. The steps are:
#' \enumerate{
#'   \item read every \code{Date}/price pair, parsing dates and numbers in
#'     whatever format they are written (one price per date per asset);
#'   \item optionally keep only the period \code{start} to \code{end};
#'   \item keep only the dates common to all assets;
#'   \item delete dates on which any price is zero or negative;
#'   \item compute log returns \eqn{r_t = \ln P_t - \ln P_{t-1}};
#'   \item delete the first date (no return);
#'   \item delete dates on which any return is outside
#'     (\code{lower}, \code{upper}), by default (-0.999, 0.999);
#'   \item keep the same dates in the prices data.
#' }
#'
#' @param X Either the name of (or path to) a CSV file, or a data frame
#'   holding the raw data. Each asset needs a column named \code{Date}
#'   (any letter case) followed by its price column. If several assets share
#'   one \code{Date} column (a "wide" file), every column after it is treated
#'   as an asset. Files are looked for in the working directory
#'   (see \code{getwd()}) unless a full path is given.
#' @param lower,upper Returns at or below \code{lower}, or at or above
#'   \code{upper}, cause the whole date to be deleted. Defaults
#'   \code{-0.999} and \code{0.999}. Use \code{-Inf}/\code{Inf} to keep
#'   every return.
#' @param type \code{"log"} (default) for log returns, or \code{"simple"}
#'   for simple returns \eqn{P_t / P_{t-1} - 1}.
#' @param assets Optional character vector of asset names to keep (default:
#'   all assets found).
#' @param start,end Optional first and last dates to keep, as
#'   \code{"YYYY-MM-DD"}.
#' @param dateformats Date formats to try (see \code{\link{parse_dates}});
#'   default \code{\link{default_date_formats}()}. Supply, e.g.,
#'   \code{"\%m/\%d/\%Y"} for US-style dates.
#' @param decimal Decimal mark of the prices: \code{"auto"} (default,
#'   decided separately for each asset), \code{"."} or \code{","}. See
#'   \code{\link{parse_numbers}}.
#' @param save Logical. If \code{TRUE}, writes \code{<name>_prices.csv} and
#'   \code{<name>_returns.csv} (Date as YYYY-MM-DD in the first column) to
#'   \code{dir}. Default \code{FALSE}: nothing is written.
#' @param name Base name of the saved files. Default: the input file name
#'   without \code{.csv}, or \code{"DataClean"} for a data frame.
#' @param dir Folder for the saved files (default: the working directory).
#' @param verbose Logical; report progress (default \code{TRUE}).
#'
#' @return An object of class \code{"DataClean"}, a list with:
#' \describe{
#'   \item{prices}{data frame: \code{Date} (class \code{Date}) and one column
#'     of prices per asset.}
#'   \item{returns}{data frame of returns with exactly the same dates.}
#'   \item{assets}{per-asset report: raw entries, valid prices, unreadable
#'     dates, missing prices (blank, "NA", "#N/A", ...), unreadable numbers,
#'     duplicated dates, first and last date.}
#'   \item{steps}{rows removed and remaining at each cleaning step.}
#'   \item{removed}{the dates deleted in steps 4 and 7, with the reason and
#'     the assets responsible.}
#'   \item{settings}{the settings used.}
#' }
#' Print it for a summary; \code{x$prices} and \code{x$returns} are the
#' clean data, ready for analysis.
#'
#' @details
#' \strong{Numbers.} Within each asset, a value with both "," and "." shows
#' which is the decimal mark; otherwise a column containing "." anywhere uses
#' "," as a thousands separator (28,501.21), and a column without "." uses
#' "," as the decimal mark (40061,75).
#'
#' \strong{Dates.} English month names are read whatever the computer's
#' language settings; "Sept" is accepted; two-digit years 00-68 are read as
#' 2000-2068. For each asset the format that reads most dates is tried first,
#' which settles day/month order when it is ambiguous.
#'
#' \strong{Returns after deleted dates.} Returns are computed on the common
#' dates before step 7, so after a date deleted in step 7 the next return
#' spans two days (it is measured from the deleted date's price). Dates
#' deleted in step 4 (zero or negative prices) are removed before returns are
#' computed.
#'
#' @references
#' R Core Team (2026). \emph{R: A Language and Environment for Statistical
#' Computing}. R Foundation for Statistical Computing, Vienna, Austria.
#' \url{https://www.R-project.org/}
#'
#' @seealso \code{\link{SaveClean}}, \code{\link{parse_dates}},
#'   \code{\link{parse_numbers}},
#'   \code{\link{SAIndices_ForeignIndices_Forex_Cryptos}}
#'
#' @examples
#' # Six assets from the bundled raw data (side-by-side Date/price pairs)
#' res <- DataClean(SAIndices_ForeignIndices_Forex_Cryptos,
#'                  assets = c("JSE", "FINANC", "SPX", "N225", "ZARUSD", "BTC"))
#' res
#' head(res$prices)
#' head(res$returns)
#'
#' # The same file as a CSV, for 2020 onwards
#' f <- system.file("extdata", "SAIndices_ForeignIndices_Forex_Cryptos.csv",
#'                  package = "FinDataClean")
#' res2 <- DataClean(f, assets = c("JSE", "SPX"), start = "2020-01-01",
#'                   verbose = FALSE)
#' dim(res2$returns)
#'
#' # Write the two CSV files (here to a temporary folder)
#' SaveClean(res2, dir = tempdir())
#'
#' # All 32 assets: see vignette("FinDataClean").
#'
#' \dontrun{
#' # Your own file in the working directory
#' getwd()
#' res <- DataClean("MyPrices.csv", save = TRUE)
#' }
#' @export
DataClean <- function(X,
                      lower = -0.999, upper = 0.999,
                      type = c("log", "simple"),
                      assets = NULL,
                      start = NULL, end = NULL,
                      dateformats = default_date_formats(),
                      decimal = c("auto", ".", ","),
                      save = FALSE, name = NULL, dir = ".",
                      verbose = TRUE) {

  type <- match.arg(type)
  decimal <- match.arg(decimal)
  if (!is.numeric(lower) || !is.numeric(upper) || length(lower) != 1 ||
      length(upper) != 1 || lower >= upper) {
    stop("'lower' and 'upper' must be single numbers with lower < upper.",
         call. = FALSE)
  }
  say <- function(...) if (verbose) message(...)

  # ---- STEP 0: input ----------------------------------------------------------
  if (is.character(X) && length(X) == 1) {
    file <- X
    if (!grepl("\\.csv$", file, ignore.case = TRUE) && !file.exists(file)) {
      file <- paste0(file, ".csv")
    }
    if (!file.exists(file)) {
      csvs <- list.files(pattern = "\\.csv$", ignore.case = TRUE)
      stop("File '", X, "' not found in the working directory: ", getwd(),
           if (length(csvs)) paste0("\nCSV files found there: ",
                                    paste(csvs, collapse = ", ")),
           "\nPut the file there, change the folder with setwd() ",
           "(RStudio: Session > Set Working Directory), or give the full path.",
           call. = FALSE)
    }
    if (is.null(name)) name <- sub("\\.csv$", "", basename(file),
                                   ignore.case = TRUE)
    raw <- utils::read.csv(file, header = FALSE, colClasses = "character",
                           na.strings = character(0), check.names = FALSE,
                           strip.white = TRUE, encoding = "UTF-8")
    header <- trimws(unlist(raw[1, ], use.names = FALSE))
    body <- raw[-1, , drop = FALSE]
    say("Reading ", file)
  } else if (is.data.frame(X) || is.matrix(X)) {
    X <- as.data.frame(X, stringsAsFactors = FALSE)
    if (is.null(name)) name <- "DataClean"
    header <- trimws(names(X))
    body <- X
  } else {
    stop("'X' must be a CSV file name or a data frame.", call. = FALSE)
  }
  header[is.na(header)] <- ""

  # ---- STEP 1: find Date/price pairs ------------------------------------------------
  is_date <- grepl("^date([._ ]?[0-9]+)?$", header, ignore.case = TRUE)
  date_cols <- which(is_date)
  if (!length(date_cols)) {
    stop("No column named 'Date' was found. Each asset needs a 'Date' column ",
         "followed by its prices.", call. = FALSE)
  }
  has_data <- vapply(body, function(v) any(!is.na(v) & trimws(as.character(v)) != ""),
                     logical(1))
  blank_name <- header == "" | grepl("^(V|X|\\.\\.\\.)[0-9]*([.][0-9]+)?$", header)
  pairs <- list()
  bounds <- c(date_cols, ncol(body) + 1)
  for (k in seq_along(date_cols)) {
    cand <- seq_len(ncol(body))
    cand <- cand[cand > bounds[k] & cand < bounds[k + 1]]
    cand <- cand[has_data[cand]]
    for (j in cand) {
      nm <- if (blank_name[j] && header[j] == "") paste0("Asset", j) else header[j]
      pairs[[length(pairs) + 1]] <- c(date = date_cols[k], price = j, name = nm)
    }
  }
  if (!length(pairs)) stop("No price columns with data were found.", call. = FALSE)
  asset_names <- make.unique(vapply(pairs, `[[`, "", "name"))
  if (!is.null(assets)) {
    miss <- setdiff(assets, asset_names)
    if (length(miss)) {
      stop("Asset(s) not found: ", paste(miss, collapse = ", "),
           ". Available: ", paste(asset_names, collapse = ", "), call. = FALSE)
    }
    keep <- asset_names %in% assets
    pairs <- pairs[keep]
    asset_names <- asset_names[keep]
  }
  say("Assets detected (", length(asset_names), "): ",
      paste(asset_names, collapse = ", "))

  # ---- STEP 1b: parse each pair ------------------------------------------------------
  start_d <- if (!is.null(start)) parse_dates(start) else NULL
  end_d <- if (!is.null(end)) parse_dates(end) else NULL
  if ((!is.null(start) && is.na(start_d)) || (!is.null(end) && is.na(end_d))) {
    stop("'start' and 'end' must be dates such as \"2015-01-31\".", call. = FALSE)
  }
  series <- vector("list", length(pairs))
  rep_rows <- vector("list", length(pairs))
  for (k in seq_along(pairs)) {
    dv <- body[[as.integer(pairs[[k]][["date"]])]]
    pv <- body[[as.integer(pairs[[k]][["price"]])]]
    d_txt <- trimws(as.character(dv))
    p_txt <- trimws(as.character(pv))
    entered <- (!is.na(d_txt) & d_txt != "") | (!is.na(p_txt) & p_txt != "")
    is_missing <- is.na(p_txt) | toupper(p_txt) %in%
      c("", "NA", "N/A", "NULL", "-", "#N/A", "NAN", "NONE", ".")
    d <- parse_dates(dv, formats = dateformats)
    p <- parse_numbers(pv, decimal = decimal)
    ok <- !is.na(d) & !is.na(p)
    s <- data.frame(Date = d[ok], Price = p[ok])
    dup <- duplicated(s$Date, fromLast = TRUE)
    s <- s[!dup, , drop = FALSE]
    if (!is.null(start_d)) s <- s[s$Date >= start_d, , drop = FALSE]
    if (!is.null(end_d)) s <- s[s$Date <= end_d, , drop = FALSE]
    s <- s[order(s$Date), , drop = FALSE]
    names(s)[2] <- asset_names[k]
    series[[k]] <- s
    rep_rows[[k]] <- data.frame(
      Asset = asset_names[k],
      Entries = sum(entered),
      Prices = nrow(s),
      BadDates = sum(entered & is.na(d) & !is.na(d_txt) & d_txt != ""),
      Missing = sum(entered & is_missing),
      BadNumbers = sum(entered & is.na(p) & !is_missing),
      Duplicates = sum(dup),
      First = if (nrow(s)) min(s$Date) else as.Date(NA),
      Last = if (nrow(s)) max(s$Date) else as.Date(NA),
      stringsAsFactors = FALSE)
  }
  report <- do.call(rbind, rep_rows)
  empty <- report$Prices == 0
  if (any(empty)) {
    stop("No valid date/price pairs for: ",
         paste(report$Asset[empty], collapse = ", "),
         ". Check its date format (argument 'dateformats').", call. = FALSE)
  }
  if (verbose) {
    for (i in seq_len(nrow(report))) {
      message(sprintf("  %-10s %5d prices  %s to %s%s", report$Asset[i],
                      report$Prices[i], format(report$First[i]),
                      format(report$Last[i]),
                      if (report$BadDates[i] > 0)
                        paste0("  (", report$BadDates[i], " unreadable dates)")
                      else ""))
    }
  }

  # ---- STEP 3: dates common to all assets ------------------------------------------
  common <- Reduce(intersect, lapply(series, function(s) as.numeric(s$Date)))
  common <- sort(common)
  if (length(common) < 2) {
    stop("Fewer than two dates are common to all assets. Check the date ",
         "formats or drop the asset with the shortest history.", call. = FALSE)
  }
  pm <- vapply(series, function(s) s[[2]][match(common, as.numeric(s$Date))],
               numeric(length(common)))
  pm <- matrix(pm, nrow = length(common), dimnames = list(NULL, asset_names))
  dates <- as.Date(common, origin = "1970-01-01")
  steps <- data.frame(
    Step = c("1", "3", "4", "5-6", "7", "8"),
    Action = c("Read all Date/price pairs (longest asset)",
               "Keep dates common to all assets",
               "Delete dates with a zero or negative price",
               paste0("Compute ", type, " returns; delete first date"),
               sprintf("Delete dates with a return <= %s or >= %s",
                       format(lower), format(upper)),
               "Drop the same dates from prices (first + step 7 dates)"),
    Removed = NA_integer_, Remaining = NA_integer_,
    stringsAsFactors = FALSE)
  steps$Remaining[1] <- max(report$Prices)
  steps$Remaining[2] <- length(dates)
  say("Step 3  common dates for all assets: ", length(dates))

  # ---- STEP 4: zero / negative prices ----------------------------------------------
  bad <- rowSums(is.na(pm) | pm <= 0) > 0
  removed <- data.frame(Date = dates[bad], Step = rep("4", sum(bad)),
                        Reason = rep("zero or negative price", sum(bad)),
                        Assets = apply(pm[bad, , drop = FALSE], 1, function(r)
                          paste(asset_names[is.na(r) | r <= 0], collapse = ", ")),
                        stringsAsFactors = FALSE)
  pm <- pm[!bad, , drop = FALSE]
  dates <- dates[!bad]
  steps$Removed[3] <- sum(bad)
  steps$Remaining[3] <- length(dates)
  say("Step 4  rows deleted (zero/negative price): ", sum(bad))

  # ---- STEP 5-6: returns ------------------------------------------------------------
  if (nrow(pm) < 2) stop("Fewer than two valid dates remain.", call. = FALSE)
  rm <- if (type == "log") diff(log(pm)) else pm[-1, , drop = FALSE] /
    pm[-nrow(pm), , drop = FALSE] - 1
  rm <- matrix(rm, ncol = ncol(pm), dimnames = list(NULL, asset_names))
  r_dates <- dates[-1]
  steps$Removed[4] <- 1L
  steps$Remaining[4] <- length(r_dates)
  say("Step 6  rows deleted (NA returns): 1")

  # ---- STEP 7: returns outside the band ----------------------------------------------
  out <- rowSums(rm <= lower | rm >= upper | !is.finite(rm)) > 0
  if (any(out)) {
    removed <- rbind(removed, data.frame(
      Date = r_dates[out], Step = "7",
      Reason = sprintf("return outside (%s, %s)", format(lower), format(upper)),
      Assets = apply(rm[out, , drop = FALSE], 1, function(r)
        paste(sprintf("%s (%.4f)", asset_names[!is.finite(r) | r <= lower |
                                                 r >= upper],
                      r[!is.finite(r) | r <= lower | r >= upper]),
              collapse = ", ")),
      stringsAsFactors = FALSE))
  }
  rm <- rm[!out, , drop = FALSE]
  r_dates <- r_dates[!out]
  steps$Removed[5] <- sum(out)
  steps$Remaining[5] <- length(r_dates)
  say("Step 7  rows deleted (return <= ", lower, " or >= ", upper, "): ",
      sum(out))

  # ---- STEP 8: same dates in both ------------------------------------------------------
  keep <- dates %in% r_dates
  steps$Removed[6] <- sum(!keep)
  pm <- pm[keep, , drop = FALSE]
  steps$Remaining[6] <- nrow(pm)
  prices <- data.frame(Date = dates[keep], pm, check.names = FALSE)
  returns <- data.frame(Date = r_dates, rm, check.names = FALSE)
  rownames(prices) <- rownames(returns) <- NULL
  rownames(removed) <- NULL
  stopifnot(identical(prices$Date, returns$Date), !anyNA(prices),
            !anyNA(returns))

  res <- structure(list(
    prices = prices, returns = returns, assets = report, steps = steps,
    removed = removed[order(removed$Date), , drop = FALSE],
    settings = list(lower = lower, upper = upper, type = type, start = start,
                    end = end, decimal = decimal, name = name)),
    class = "DataClean")

  if (isTRUE(save)) SaveClean(res, name = name, dir = dir, verbose = verbose)
  res
}

#' Save cleaned prices and returns as two CSV files
#'
#' @description Writes the \code{prices} and \code{returns} of a
#'   \code{\link{DataClean}} result to \code{<name>_prices.csv} and
#'   \code{<name>_returns.csv}, with \code{Date} as YYYY-MM-DD in the first
#'   column and identical dates in both files.
#'
#' @param x A result of \code{\link{DataClean}}.
#' @param name Base name of the files (default: the name stored in \code{x},
#'   i.e. the input file name).
#' @param dir Folder to write to (default: the working directory).
#' @param digits Optional number of significant digits to round to before
#'   writing (default \code{NULL}: full precision).
#' @param verbose Logical; report the file paths (default \code{TRUE}).
#'
#' @return Invisibly, the two file paths.
#'
#' @seealso \code{\link{DataClean}}
#'
#' @examples
#' res <- DataClean(SAIndices_ForeignIndices_Forex_Cryptos,
#'                  assets = c("JSE", "SPX"), verbose = FALSE)
#' SaveClean(res, name = "JSE_SPX", dir = tempdir())
#' @export
SaveClean <- function(x, name = NULL, dir = ".", digits = NULL,
                      verbose = TRUE) {
  if (!inherits(x, "DataClean")) {
    stop("'x' must be the result of DataClean().", call. = FALSE)
  }
  if (is.null(name)) name <- x$settings$name
  if (!dir.exists(dir)) stop("Folder '", dir, "' does not exist.", call. = FALSE)
  out <- file.path(dir, paste0(name, c("_prices.csv", "_returns.csv")))
  fmt <- function(d) {
    d$Date <- format(d$Date, "%Y-%m-%d")
    if (!is.null(digits)) d[-1] <- lapply(d[-1], signif, digits = digits)
    d
  }
  utils::write.csv(fmt(x$prices), out[1], row.names = FALSE)
  utils::write.csv(fmt(x$returns), out[2], row.names = FALSE)
  if (verbose) {
    message("Saved:\n  ", normalizePath(out[1]), "\n  ", normalizePath(out[2]))
  }
  invisible(out)
}

#' @export
print.DataClean <- function(x, ...) {
  p <- x$prices
  cat("DataClean result\n")
  cat("  Assets     :", ncol(p) - 1, "\n")
  cat("  Rows       :", nrow(p), "(identical dates in prices and returns)\n")
  cat("  Date range :", format(min(p$Date)), "to", format(max(p$Date)), "\n")
  cat("  Returns    :", x$settings$type, "returns, kept within (",
      x$settings$lower, ",", x$settings$upper, ")\n\n")
  cat("Cleaning steps:\n")
  print(x$steps, row.names = FALSE)
  if (nrow(x$removed)) {
    cat("\nDates deleted in steps 4 and 7:\n")
    rr <- x$removed
    rr$Date <- format(rr$Date)
    print(utils::head(rr, 10), row.names = FALSE)
    if (nrow(rr) > 10) cat("  ... and", nrow(rr) - 10, "more (see $removed)\n")
  }
  cat("\nUse $prices and $returns for the data, $assets for the per-asset",
      "report,\nand SaveClean() to write the two CSV files.\n")
  invisible(x)
}

#' @export
summary.DataClean <- function(object, ...) {
  r <- as.matrix(object$returns[-1])
  data.frame(Asset = colnames(r),
             FirstPrice = unlist(object$prices[1, -1]),
             LastPrice = unlist(object$prices[nrow(object$prices), -1]),
             MeanReturn = colMeans(r), SDReturn = apply(r, 2, stats::sd),
             MinReturn = apply(r, 2, min), MaxReturn = apply(r, 2, max),
             row.names = NULL)
}
