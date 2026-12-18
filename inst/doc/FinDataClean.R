## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(FinDataClean)
SAIndices_ForeignIndices_Forex_Cryptos[1:3, 1:8]

## -----------------------------------------------------------------------------
res <- DataClean(SAIndices_ForeignIndices_Forex_Cryptos, verbose = FALSE)
res

## -----------------------------------------------------------------------------
head(res$prices[, 1:6], 3)
head(res$returns[, 1:6], 3)

## ----eval = FALSE-------------------------------------------------------------
#  DataClean("SAIndices_ForeignIndices_Forex_Cryptos.csv", save = TRUE)
#  # or, for a result already in R:
#  SaveClean(res)

## -----------------------------------------------------------------------------
f <- system.file("extdata", "SAIndices_ForeignIndices_Forex_Cryptos.csv",
                 package = "FinDataClean")
res2 <- DataClean(f, assets = c("JSE", "SPX", "ZARUSD", "BTC"),
                  start = "2020-01-01", end = "2024-12-31",
                  lower = -0.5, upper = 0.5, verbose = FALSE)
res2$steps

