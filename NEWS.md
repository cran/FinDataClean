# FinDataClean 0.1.0

* First release.
* `DataClean()`: cleans side-by-side Date/price data from different sources
  and returns prices and log (or simple) returns with identical dates.
* `SaveClean()`: writes the `_prices.csv` and `_returns.csv` files.
* `parse_dates()`, `parse_numbers()`, `default_date_formats()`: robust
  readers for mixed date and number formats.
* Raw data set `SAIndices_ForeignIndices_Forex_Cryptos` (also as a CSV file
  in `inst/extdata`).
