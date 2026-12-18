toy <- data.frame(
  Date = c("02-Jan-13", "03-Jan-13", "04-Jan-13", "07-Jan-13", "08-Jan-13"),
  A = c("100,00", "101,50", "0,00", "103,20", "104,00"),
  blank = "",
  Date = c("2013-01-02", "2013-01-03", "2013-01-04", "2013-01-07", "2013-01-09"),
  B = c("1,000.5", "1,010.0", "1,020.0", "2,000.0", "1,040.0"),
  check.names = FALSE, stringsAsFactors = FALSE)
names(toy)[3] <- ""

test_that("toy data are cleaned step by step", {
  res <- DataClean(toy, verbose = FALSE)
  expect_s3_class(res, "DataClean")
  # common dates: 02, 03, 04, 07; 04 has a zero price; first date dropped;
  # 07 return of B = log(2000/1010) is inside the band; nothing outside the band
  expect_equal(format(res$prices$Date), c("2013-01-03", "2013-01-07"))
  expect_identical(res$prices$Date, res$returns$Date)
  expect_equal(res$returns$A[1], log(101.5 / 100))
  expect_equal(res$returns$B[2], log(2000 / 1010))
  expect_equal(res$removed$Assets, "A")
})

test_that("the band removes extreme returns", {
  res <- DataClean(toy, upper = 1, lower = -1, verbose = FALSE)
  expect_equal(nrow(res$returns), 2)
  res <- DataClean(toy, upper = 0.5, verbose = FALSE)
  expect_equal(format(res$returns$Date), "2013-01-03")
  expect_true(grepl("B", res$removed$Assets[res$removed$Step == "7"]))
})

test_that("bundled data give the documented result", {
  res <- DataClean(SAIndices_ForeignIndices_Forex_Cryptos, verbose = FALSE)
  expect_equal(dim(res$prices), c(2685L, 33L))
  expect_equal(format(range(res$returns$Date)), c("2013-01-07", "2026-10-30"))
  expect_true(all(res$returns[-1] > -0.999 & res$returns[-1] < 0.999))
  expect_true(all(res$prices[-1] > 0))
})

test_that("file input, asset selection, period and saving work", {
  f <- system.file("extdata", "SAIndices_ForeignIndices_Forex_Cryptos.csv",
                   package = "FinDataClean")
  d <- tempfile()
  dir.create(d)
  res <- DataClean(f, assets = c("JSE", "BTC"), start = "2020-01-01",
                   save = TRUE, dir = d, verbose = FALSE)
  expect_equal(names(res$prices), c("Date", "JSE", "BTC"))
  expect_true(min(res$prices$Date) >= as.Date("2020-01-01"))
  expect_true(file.exists(file.path(
    d, "SAIndices_ForeignIndices_Forex_Cryptos_returns.csv")))
  expect_error(DataClean(f, assets = "XYZ", verbose = FALSE), "not found")
  expect_error(DataClean("no_such_file.csv"), "not found")
})

test_that("parsers handle mixed formats", {
  expect_equal(format(parse_dates(c("02-Jan-13", "Jan 02, 2013",
                                    "19-Sept-13", "41276"))),
               c("2013-01-02", "2013-01-02", "2013-09-19", "2013-01-02"))
  expect_equal(parse_numbers(c("40061,75", "753,44")), c(40061.75, 753.44))
  expect_equal(parse_numbers(c("28,501.21", "13.3")), c(28501.21, 13.3))
  expect_equal(parse_numbers(c("1.234,56", "998,10")), c(1234.56, 998.10))
})
