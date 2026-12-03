#' Load daily stock prices from Yahoo Finance
#'
#' Downloads daily price data for a single ticker from Yahoo Finance's
#' (unofficial) chart API and cleans it into a tidy data frame.
#'
#' @param ticker A single ticker symbol, e.g. \code{"AAPL"} or \code{"^GSPC"}.
#' @param years Number of years of daily history to download. Must be at
#'   least 2 so that 400-day moving averages can be calculated.
#'
#' @return A list of class \code{"yahoo"} with elements \code{prices}
#'   (a data frame with columns \code{date}, \code{open}, \code{high},
#'   \code{low}, \code{close}, \code{adjusted} and \code{volume}),
#'   \code{ticker} and \code{currency}.
#' @export
#'
#' @examples
#' \donttest{
#' aapl <- load_yahoo("AAPL")
#' head(aapl$prices)
#' }
load_yahoo <- function(ticker = "AAPL", years = 5) {

  # check inputs
  if (!is.character(ticker) || length(ticker) != 1L) {
    stop("'ticker' must be a single character string", call. = FALSE)
  }
  if (!is.numeric(years) || length(years) != 1L || years < 0) {
    stop("'years' must be a single number of at least 2", call. = FALSE)
  }
  ticker <- toupper(ticker)

  # Yahoo silently switches to monthly data when a long 'range' is requested,
  # so ask for an explicit start (period1) and end (period2) instead,
  # both in seconds since 1970-01-01
  period2 <- floor(as.numeric(Sys.time()))
  period1 <- floor(period2 - years * 365.25 * 24 * 60 * 60)

  url <- sprintf(paste0("https://query1.finance.yahoo.com/v8/finance/chart/%s",
                        "?period1=%.0f&period2=%.0f&interval=1d"),
                 utils::URLencode(ticker, reserved = TRUE), period1, period2)

  # Yahoo rejects requests with no browser-like user agent
  handle <- curl::new_handle(useragent = "Mozilla/5.0")

  res <- tryCatch(curl::curl_fetch_memory(url, handle = handle),
                  error = function(e) {
                    stop("Could not connect to Yahoo Finance: ",
                         conditionMessage(e), call. = FALSE)
                  })

  # turn HTTP status codes into readable errors
  if (res$status_code == 404L) {
    stop("Ticker '", ticker, "' was not found on Yahoo Finance", call. = FALSE)
  }
  if (res$status_code == 429L) {
    stop("Yahoo Finance is limiting requests; wait a few minutes and try again",
         call. = FALSE)
  }
  if (res$status_code != 200L) {
    stop("Yahoo Finance returned HTTP status ", res$status_code, call. = FALSE)
  }

  json <- jsonlite::fromJSON(rawToChar(res$content))
  clean_yahoo(json, ticker)
}

# Internal helper: turn Yahoo's nested JSON into a clean data frame.
# Kept separate so it can be unit-tested without an internet connection.
clean_yahoo <- function(json, ticker) {

  result <- json$chart$result
  if (is.null(result) || length(result$timestamp[[1]]) == 0L) {
    stop("No price data returned for '", ticker, "'", call. = FALSE)
  }

  # make sure Yahoo really sent daily data
  granularity <- result$meta$dataGranularity
  if (!is.null(granularity) && granularity != "1d") {
    warning("Yahoo returned '", granularity, "' data instead of daily data",
            call. = FALSE)
  }

  # ---- 1. reshape: nested lists -> one data frame --------------------------
  # prices are stored as one list per variable, e.g. quote$close
  quote <- unlist(result$indicators$quote[[1]], recursive = FALSE)
  adjusted <- unlist(result$indicators$adjclose)
  if (is.null(adjusted)) adjusted <- quote$close

  # timestamps are seconds since 1970-01-01; convert in the exchange's time
  # zone so each bar gets the correct trading date
  tz <- result$meta$exchangeTimezoneName
  dates <- as.Date(as.POSIXct(result$timestamp[[1]], origin = "1970-01-01", tz = tz),
                   tz = tz)

  prices <- data.frame(date     = dates,
                       open     = quote$open,
                       high     = quote$high,
                       low      = quote$low,
                       close    = quote$close,
                       adjusted = adjusted,
                       volume   = as.numeric(quote$volume))
  n_raw <- nrow(prices)

  # ---- 2. clean ------------------------------------------------------------
  price_cols <- c("open", "high", "low", "close", "adjusted")

  # (a) Yahoo sends null (NA) prices on some days, e.g. trading halts
  missing <- !stats::complete.cases(prices[, price_cols])

  # (b) impossible rows: zero/negative prices, or a high below the low
  impossible <- !missing &
    (apply(prices[, price_cols] <= 0, 1, any) | prices$high < prices$low)

  prices <- prices[!missing & !impossible, ]

  # (c) the latest day can appear twice while the market is open; keep the last
  dup <- duplicated(prices$date, fromLast = TRUE)
  prices <- prices[!dup, ]

  # (d) sort by date and reset the row numbers
  prices <- prices[order(prices$date), ]
  rownames(prices) <- NULL

  # (e) JSON gives floating-point noise, e.g. 189.97999572753906
  prices[price_cols] <- round(prices[price_cols], 4)

  # ---- 3. report what was removed ------------------------------------------
  if (n_raw > nrow(prices)) {
    message(sprintf(paste("Cleaned %d rows down to %d: removed %d with missing",
                          "prices, %d with impossible prices, %d duplicate dates"),
                    n_raw, nrow(prices), sum(missing), sum(impossible), sum(dup)))
  }

  structure(list(prices   = prices,
                 ticker   = ticker,
                 date     = date,
                 currency = result$meta$currency),
            class = "yahoo")
}

ttwo <- load_yahoo(ticker = "ttwo", year = 2)

library(ggplot2)
library(ggplot2)

apple <- load_yahoo(ticker = "aapl", years = 1)


ggplot(ttwo$prices, aes(x = date, y = adjusted)) +
  geom_line(colour = "steelblue") +
  labs(title = paste(ttwo$ticker, "daily adjusted close"),
       x = NULL,
       y = paste0("Price (", ttwo$currency, ")")) +
  theme_minimal()

meta

lm(prices ~ date, data = ttwo)
as.data.frame(ttwo)


ggplot(data = ttwo, aes(x = volume, y = date))+
  geom_histogram()
