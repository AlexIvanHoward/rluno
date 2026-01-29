
# ------------------------------ ACCOUNTS ------------------------------------ #
#'@title createAccount
#'@description Create an account for a specific currency.
#'@param currency Character. The symbol of the currency for which a new account
#'  must be created.
#'@param name Character. The name for the new account.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Character. The ID of the newly created account, if successful; throws
#'  an error otherwise.
#'@examples
#' \dontrun{
#' accountId <- createAccount(currency = "XRP", name = "XRP5",
#'                            un = "xxx", pw = "xxx")
#'}
#'@export
#'
createAccount <- function(currency, name, un, pw) {

  res <- httr::POST(
    url = httr::modify_url(
      url = "https://api.luno.com/api/1/accounts",
      query = list(
        currency = currency,
        name = name)),
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(
      sprintf(
        "Failed to create account. Status code: %s",
        res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  return(res$id)
}



#'@title renameAccount
#'@description Change the name of an account.
#'@param accountId Character. The ID of the account to rename.
#'@param name Character. The new name for the account.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Logical. TRUE, if successful; throws an error otherwise.
#'@examples
#'\dontrun{
#'  renameAccount(accountId = "1217718640771374350", name = "ZAR1",
#'                un = "xxx", pw = "xxx")
#'}
#'@export
#'
renameAccount <- function(accountId, name, un, pw) {

  res <- httr::PUT(
    url = sprintf(
      "https://api.luno.com/api/1/accounts/%s/name?name=%s",
      accountId, name),
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to rename account. Status code: %s",
                 res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  return(res$success)

}



#'@title getAccountBalances
#'@description Get the details of all accounts for one or more assets.
#'@param assets Character. A character vector giving the symbols for the
#'  currencies of which the balances must be fetched.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return A data frame with the following columns:
#'  account_id - The ID of the account.
#'  asset - The asset in the account.
#'  balance - The available balance of the asset in the account.
#'  reserved - The reserved (unavailable) balance of the asset in the account.
#'  unconfirmed - Unconfirmed balance amounts.
#'  name - The name of the account, if any (NA if nameless).
#'@examples
#'\dontrun{
#'  dfAccounts <- getAccountBalances(assets = c("XRP", "ZAR"), un = "xxx", pw = "xxx")
#'  dfAccounts <- getAccountBalances(assets = c("XRP"), un = "xxx", pw = "xxx")
#'  dfAccounts <- getAccountBalances(assets = c("ZAR"), un = "xxx", pw = "xxx")
#'}
#'@export
#'
getAccountBalances <- function(assets = NULL, un, pw) {

  q <- "https://api.luno.com/api/1/balance"
  if (length(assets) > 0) {
    q <- sprintf("%s?%s", q,
                 paste(sprintf("assets=%s", assets),
                       collapse = "&"))
  }

  res <- httr::GET(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get accounts. Status code: %s",
                 res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  res <- res$balance

  lsDf <- lapply(X = res, FUN = data.frame, stringsAsFactors = FALSE)
  df <- as.data.frame(
    data.table::rbindlist(
      l = lsDf,
      use.names = TRUE,
      fill = TRUE)); rm(res, lsDf)

  df$balance <- as.numeric(df$balance)
  df$reserved <- as.numeric(df$reserved)
  df$unconfirmed <- as.numeric(df$unconfirmed)

  if (!("name" %in% names(df))) {
    df$name <- NA_character_
  }

  return(df)
}



#'@title getPendingTxs
#'@description Get a list of our open ("pending") trades for a specific account.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@param accountId Character. (id) The account ID.
#'@examples
#'\dontrun{
#'  getPendingTxs(accountId = "8732530234228432372", un = "xxx", pw = "xxx")
#'  getPendingTxs(accountId = "1217718640771374350", un = "xxx", pw = "xxx")
#'}
#'@export
#'
getPendingTxs <- function(accountId, un, pw) {

  res <- httr::GET(
    url = sprintf("https://api.luno.com/api/1/accounts/%s/pending",
                  accountId),
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get pending trades for account %s. Status code: %s",
                 accountId, res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  res <- res$pending

  lsDf <- lapply(X = res, FUN = function(x) {
    x[c("details", "detail_fields")] <- NULL
    return(data.frame(x, stringsAsFactors = FALSE))
  })

  df <- as.data.frame(
    data.table::rbindlist(
      l = lsDf,
      use.names = TRUE,
      fill = TRUE)); rm(res, lsDf)
  return(df)
}



#'@title getCompletedTxs
#'@description Get a list of our completed trades for a specific account.
#'@param accountId Character. (id) The account ID.
#'@param minRow Integer. (min_row) "Minimum of the row range to return (inclusive)."
#'@param maxRow Integer. (max_row) "Maximum of the row range to return (exclusive)."
#'  "If min_row or max_row is non-positive, the range wraps around the most recent row."
#'@param types Integer:
#'  1 = TRANSFER: Withdrawal sent to bank account.
#'  2 = TRANSFER: Funds reserved for withdrawal.
#'  3 = ?
#'  4 = Reserved funds for BID order (bid amount + transaction fees).
#'  5 = Reserved funds for ASK order (mostly just transaction fees).
#'  6 = EXCHANGE: Bought cryptocurrency.
#'  7 = EXCHANGE: Sold cryptocurrency.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@examples
#'\dontrun{
#'  getCompletedTxs(accountId = "8732530234228432372", un = "xxx", pw = "xxx")
#'}
#'@export
#'
getCompletedTxs <- function(
    accountId,
    minRow = -100,
    maxRow = 0,
    types = c(6,7),
    un,
    pw) {

  if (minRow > 1000 | maxRow > 1000 | minRow < -1000 | maxRow < -1000) {
    stop("Invalid row range. Allowed range: [-1000 .. 1000]")
  }

  q <- sprintf(
    "https://api.luno.com/api/1/accounts/%s/transactions?min_row=%s&max_row=%s",
    accountId, minRow, maxRow)

  res <- httr::GET(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf(
      "Failed to get pending trades for account %s. Status code: %s",
      accountId, res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  res <- res$transactions
  if (length(res) == 0) {
    return(NULL)
  }

  lsdfTx <- lapply(X = res, FUN = function(x) {

    dfDets <- NULL
    if (length(x$detail_fields) > 0) {
      lsdf <- lapply(X = x$detail_fields, FUN = function(y) {
        return(data.frame(y))
      })
      dfDets <- as.data.frame(
        data.table::rbindlist(
          l = lsdf,
          use.names = TRUE,
          fill = TRUE)); rm(lsdf)
    }

    x[c("details", "detail_fields")] <- NULL
    dfGen <- data.frame(x)

    if (length(dfDets) > 0) {
      df <- cbind(dfGen, dfDets)
    } else {
      df <- dfGen
    }

    return(df)
  })

  df <- as.data.frame(
    data.table::rbindlist(
      l = lsdfTx,
      use.names = TRUE,
      fill = TRUE)); rm(lsdfTx)

  df$timestamp <- lubridate::as_datetime(
    x = df$timestamp/1000,
    origin = "1970-01-01 00:00:00",
    tz = "UTC")

  df$foreign_id <- format(x = df$foreign_id, scientific = FALSE)

  df <- df[which(df$type %in% types),]
  return(df)

}


# ------------------------------ BENEFICIARIES-------------------------------- #
# TODO.

# ------------------------------ MARKET -------------------------------------- #

#'@title getTicker
#'@description Get the latest ticker indicators for a specific trading pair.
#'@param pair Character. The trading pair.
#'@return A data frame of nrow = 1 with the following columns:
#'  pair - The character symbol for the trading pair (e.g., 'XRPUSDT').
#'  timestamp - The timestamp of the ticker.
#'  bid - Character. The highest bid in the order book at the given timestamp.
#'  ask - Character. The lowest ask in the order book at the given timestamp.
#'  last_trade - Character. The price at which the last trade for the pair was
#'    executed.
#'  rolling_24_hour_volume - Character. The volume traded for this pair over the
#'    last 24 hours preceding the ticker query.
#'  status - Character. The current trading status (e.g., 'ACTIVE') of the pair.
#'@examples
#'\dontrun{
#'  getTicker(pair = "XRPZAR")
#'}
#'@export
#'
getTicker <- function(pair) {

  res <- httr::GET(
    url = sprintf(
      "https://api.luno.com/api/1/ticker?pair=%s",
      pair),
    config = httr::config(
      ssl_verifypeer = TRUE,
      ssl_verifyhost = 2))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get ticker. Status code: %s",
                 res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  res <- data.frame(res)

  res$timestamp <- lubridate::as_datetime(
    x = res$timestamp/1000,
    origin = "1970-01-01 00:00:00",
    tz = "UTC")

  return(res)
}



#'@title getRecentTxs
#'@description Get the details of the transactions in the market for a specific
#'   trading pair since a specific point in time.
#'@param pair Character. The trading pair.
#'@param afterTs POSIXct. The timestamp since when the market transactions must
#'    be returned. Must be within the last 24 hours.
#'@return A data frame with one row per transaction and the following columns:
#'  sequence - Integer. The sequence number for the transaction.
#'  timestamp - POSIXct. The POSIXct timestamp of the transaction (UTC).
#'  price - Numeric. The price at which the transaction was executed.
#'  volume - Numeric. The volume traded during the transaction.
#'  is_buy - Logical. TRUE if the transaction was a buy transaction, FALSE if it
#'    was a SELL transaction.
#'@examples
#'\dontrun{
#'  getRecentTxs(pair = "XRPUSDT", afterTs = NULL)
#'  getRecentTxs(
#'     pair = "XRPUSDT",
#'     afterTs = lubridate::now(tzone = "UTC") - lubridate::hours(4))
#'}
#'@export
#'
getRecentTxs <- function(pair, afterTs = NULL) {

  tsFrom <- tsFromPrev <- afterTs
  if (length(tsFrom) == 0) {
    tsFrom <- lubridate::now(tzone = "UTC") - lubridate::hours(23) - lubridate::minutes(59)
  }

  seqNoFrom <- 0

  lsdfTxs <- list()
  while (TRUE) {

    q <- sprintf(
      "https://api.luno.com/api/1/trades?pair=%s&since=%s",
      pair,
      as.character(round(as.numeric(tsFrom) * 1000, digits = 0)))
    res <- httr::GET(
      url = q,
      config = httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2))

    if (res$status_code > 299) {
      stop(sprintf("Failed to get completed trades for pair %s. Status code: %s",
                   pair, res$status_code))
    }

    res <- httr::content(res, as = "parsed")
    res <- res$trades

    if (length(res) == 0) { break }

    lsDf <- lapply(X = res, FUN = data.frame, stringsAsFactors = FALSE)
    df <- as.data.frame(
      data.table::rbindlist(
        l = lsDf,
        use.names = TRUE,
        fill = TRUE))

    df$timestamp <- lubridate::as_datetime(
      x = df$timestamp/1000,
      origin = "1970-01-01 00:00:00",
      tz = "UTC")

    lsdfTxs[[length(lsdfTxs) + 1]] <- df

    seqNoFromPrev <- seqNoFrom
    seqNoFrom <- min(df$sequence)
    if (seqNoFrom == seqNoFromPrev) { break }

    tsFromPrev <- tsFrom
    tsFrom <- max(df$timestamp)
    if (tsFrom == tsFromPrev) {
      # This can theoretically happen when there were more than 100 transactions
      # that occurred all in a single second.
      message("Asjusting tsFrom by 1 second...")
      tsFrom <- tsFrom + lubridate::seconds(1)
    }
  }

  dfTxs <- as.data.frame(
    data.table::rbindlist(
      l = lsdfTxs,
      use.names = TRUE,
      fill = TRUE)); rm(lsdfTxs)

  if (length(dfTxs) == 0) { return(NULL) }
  if (nrow(dfTxs) == 0) { return(NULL) }

  dfTxs$price <- as.numeric(dfTxs$price)
  dfTxs$volume <- as.numeric(dfTxs$volume)

  dfTxs <- dfTxs[order(dfTxs$sequence, decreasing = TRUE),]
  rownames(dfTxs) <- 1:nrow(dfTxs)

  return(dfTxs)

}



#'@title getTopOrderBook
#'@description https://api.luno.com/api/1/orderbook_top
#'@param pair Character. The trading pair (e.g., 'XBTZAR').
#'@return A named list with the following items:
#'  asks - A data frame containing (at most) the 100 lowest asks.
#'  bids - A data frame containing (at most) the 100 highest bids.
#'  timestamp - The POSIXct timestamp at which this order book snapshot was taken.
#'@export
#'
getTopOrderBook <- function(pair) {

  ts <- lubridate::now(tzone = "UTC")

  q <- sprintf("https://api.luno.com/api/1/orderbook_top?pair=%s",
               pair)
  res <- httr::GET(
    url = q,
    config = httr::config(
      ssl_verifypeer = TRUE,
      ssl_verifyhost = 2))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get top 100 orders for pair %s. Status code: %s",
                 pair, res$status_code))
  }

  res <- httr::content(res, as = "parsed")

  res$asks <- lapply(X = res$asks, FUN = as.data.frame)
  dfAsks <- as.data.frame(
    data.table::rbindlist(
      l = res$asks,
      use.names = TRUE,
      fill = TRUE))
  dfAsks$price <- as.numeric(dfAsks$price)
  dfAsks$volume <- as.numeric(dfAsks$volume)
  dfAsks <- dfAsks[order(dfAsks$price, decreasing = FALSE),]
  dfAsks$idx <- 1:nrow(dfAsks)
  dfAsks <- dfAsks[,c("idx", "price", "volume")]

  res$bids <- lapply(X = res$bids, FUN = as.data.frame)
  dfBids <- as.data.frame(
    data.table::rbindlist(
      l = res$bids,
      use.names = TRUE,
      fill = TRUE))
  dfBids$price <- as.numeric(dfBids$price)
  dfBids$volume <- as.numeric(dfBids$volume)
  dfBids <- dfBids[order(dfBids$price, decreasing = TRUE),]
  dfBids$idx <- 1:nrow(dfBids)
  dfBids <- dfBids[,c("idx", "price", "volume")]

  return(list(asks = dfAsks, bids = dfBids, timestamp = ts))
}



#'@title getCandles
#'@description Get candlestick market data from the specified time until now,
#'  from the oldest to the most recent.
#'@param pair Character. The trading pair (e.g., 'XBTZAR').
#'@param since Either an integer providing a timestamp as Unix milliseconds, or
#'  a POSIXct date-time value. This parameter identifies the start of the period
#'  for which candles should be returned. The candles are returned in the order
#'  of oldest to newest. Note that only up to 1000 of the earliest candles are
#'  returned, so the function output will not necessarily include all candles
#'  between 'since'  and the time of the request.
#'@param duration Candle duration in seconds. Currently supported durations are:
#'  60 (1m), 300 (5m), 900 (15m), 1800 (30m), 3600 (1h), 10800 (3h), 14400 (4h),
#'  28800 (8h), 86400 (24h), 259200 (3d), 604800 (7d).
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return A data frame with one row per candle and the following columns:
#'  timestamp - The POSIXct timestamp of the candle.
#'  open - Numeric. The price for the pair at the start of the candle's period.
#'  close - Numeric. The price for the pair at the end of the candle's period.
#'  high - Numeric. The highest trading price recorded for the pair during the
#'    candle's period.
#'  low - Numeric. The lowest trading price recorded for the pair during the
#'    candle's period.
#'  volume - Numeric. The total volume traded for the pair during the candle's
#'    period.
#'@export
#'
getCandles <- function(pair, since, duration, un, pw) {

  durOpts <- c(60, 300, 900, 1800, 3600, 10800, 14400, 28800, 86400, 259200, 604800)
  if (!any((duration / durOpts) == 1)) {
    stop(sprintf("Duration must be one of the following integer values: %s",
                 paste(durOpts, sep = "", collapse = ", ")))
  }

  if (!is.numeric(since)) {
    since <- format(round(as.numeric(since) * 1000), scientific = FALSE)
  }

  q <- sprintf(
    "https://api.luno.com/api/exchange/1/candles?pair=%s&since=%s&duration=%s",
    pair, since, duration)

  res <- httr::GET(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get candles. Status code: %s", res$status_code))
  }

  res <- httr::content(res, as = "parsed")

  df <- as.data.frame(
    data.table::rbindlist(
      l = lapply(X = res$candles, FUN = as.data.frame),
      use.names = TRUE,
      fill = FALSE))
  for (vnm in setdiff(names(df), "timestamp")) {
    df[[vnm]] <- as.numeric(df[[vnm]])
  }

  df$timestamp <- lubridate::as_datetime(
    x = df$timestamp/1000,
    origin = "1970-01-01 00:00:00")

  return(df)
}



#'@title getMarketInfo
#'@description Get all supported market parameter information like price scale,
#'  min and max order volumes and market ID.
#'@param pair Character. A trading pair (e.g., 'XBTZAR'). Optional.
#'@export
#'
getMarketInfo <- function(pair = NULL) {

  q <- "https://api.luno.com/api/exchange/1/markets"

  if (length(pair) > 0) {
    q <- sprintf("%s?pair=%s", q, pair)
  }

  res <- httr::GET(
    url = q,
    config = httr::config(
      ssl_verifypeer = TRUE,
      ssl_verifyhost = 2))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get fee information. Status code: %s", res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  res <- res$markets
  res <- as.data.frame(
    data.table::rbindlist(
      l = lapply(X = res, FUN = as.data.frame),
      use.names = TRUE,
      fill = TRUE))

  vnmsNum <- c("min_volume", "max_volume", "min_price", "max_price")
  res[vnmsNum] <- sapply(X = res[vnmsNum], FUN = as.numeric)

  return(res)
}


# ------------------------------ ORDERS -------------------------------------- #

#'@title buyNow
#'@description Execute an immediate BUY order.
#'@param pair Character. The trading pair.
#'@param totalFiat Numeric. The total amount of fiat currency to use for this
#' order. (counter_volume)
#'@param cryptoAccId Character. The ID of the cryptocurrency account to use for
#' this order. (base_account_id)
#'@param fiatAccId Character. The ID of the fiat currency account to use for this
#'  order. (counter_account_id)
#'@param ttl Integer. "Specifies the number of milliseconds after timestamp the
#'  request is valid for. If timestamp is not specified, ttl will not be used."
#'  Allowed range, if specified:  1 to 10000.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Character. The ID of the executed order, if successful. Will throw an
#'  error otherwise.
#'@examples
#'\dontrun{
#'  buyNow(pair = "XRPZAR",
#'         totalFiat = 10.40,
#'         cryptoAccId = '8732530234228432372',
#'         fiatAccId = '1217718640771374350',
#'         un = "xxx", pw = "xxx")
#'
#'  buyNow(pair = "XRPZAR",
#'         totalFiat = 10.50,
#'         cryptoAccId = '8732530234228432372',
#'         fiatAccId = '1217718640771374350',
#'         ttl = 9000,
#'         un = "xxx", pw = "xxx")
#'}
#'@export
#'
buyNow <- function(
    pair,
    totalFiat,
    cryptoAccId = NA_character_,
    fiatAccId = NA_character_,
    ttl = NA_integer_,
    un, pw) {

  q <- sprintf(
    "https://api.luno.com/api/1/marketorder?pair=%s&type=BUY&counter_volume=%s",
    pair,
    totalFiat)
  if (!is.na(cryptoAccId)) {
    q <- paste0(q, "&base_account_id=", cryptoAccId)
  }
  if (!is.na(fiatAccId)) {
    q <- paste0(q, "&counter_account_id=", fiatAccId)
  }

  if (!is.na(ttl)) {

    if (ttl < 1 | ttl > 10000) {
      stop("Invalid ttl. Allowed range: [1 .. 10000]")
    }

    ttl <- as.integer(ttl)
    ts <- as.character(round(as.numeric(lubridate::now(tzone = "UTC")) * 1000, digits = 0))
    q <- sprintf("%s&timestamp=%s", q, ts)
    q <- sprintf("%s&ttl=%s", q, ttl)

  }

  res <- httr::POST(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stCode <- res$status_code
    res <- httr::content(res, as = "parsed")
    stop(
      sprintf(
        "Failed to execute immediate BUY order. Status code: %s. Message: %s",
        stCode, res$error))
  }

  res <- httr::content(res, as = "parsed")
  return(res$order_id)
}



#'@title sellNow
#'@description Execute an immediate SELL order.
#'@param pair Character. The trading pair.
#'@param totalCrypto Numeric. The total amount of cryptocurrency to sell. (base_volume)
#'@param cryptoAccId Character. The ID of the cryptocurrency account to use for this order. (base_account_id)
#'@param fiatAccId Character. The ID of the fiat currency account to use for this order. (counter_account_id)
#'@param ttl Integer. "Specifies the number of milliseconds after timestamp the
#'  request is valid for. If timestamp is not specified, ttl will not be used."
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Character. The ID of the executed order, if successful. Will throw an
#'  error otherwise.
#'@export
#'
sellNow <- function(
    pair,
    totalCrypto,
    cryptoAccId = NA_character_,
    fiatAccId = NA_character_,
    ttl = NA_integer_,
    un, pw) {

  q <- sprintf(
    "https://api.luno.com/api/1/marketorder?pair=%s&type=SELL&base_volume=%s",
    pair,
    totalCrypto)
  if (!is.na(cryptoAccId)) {
    q <- paste0(q, "&base_account_id=", cryptoAccId)
  }
  if (!is.na(fiatAccId)) {
    q <- paste0(q, "&counter_account_id=", fiatAccId)
  }

  if (!is.na(ttl)) {

    if (ttl < 1 | ttl > 10000) {
      stop("Invalid ttl. Allowed range: [1 .. 10000]")
    }

    ttl <- as.integer(ttl)
    ts <- as.character(round(as.numeric(lubridate::now(tzone = "UTC")) * 1000, digits = 0))
    q <- sprintf("%s&timestamp=%s", q, ts)
    q <- sprintf("%s&ttl=%s", q, ttl)

  }

  res <- httr::POST(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stCode <- res$status_code
    res <- httr::content(res, as = "parsed")
    stop(
      sprintf(
        "Failed to execute immediate SELL order. Status code: %s. Message: %s",
        stCode, res$error))
  }

  res <- httr::content(res, as = "parsed")
  return(res$order_id)
}



#'@title placeBuyOrder
#'@description Place a BUY order in the order book.
#'@param pair Character. The trading pair.
#'@param timeInForce Character. (time_in_force) For how long the order should
#'  remain in the order book. One of "GTC" (good until cancelled),
#'  "IOC" (immediate or cancel) or "FOK" (fill or kill).
#'@param postOnly Logical. (post_only) "Post-only Orders will be cancelled if
#' they would otherwise have traded immediately."
#'@param volume Character. "Amount of cryptocurrency to buy as a decimal string in
#'  units of the currency."
#'@param price Character. The amount of fiat currency to spend on one unit of
#'  cryptocurrency.
#'@param stopPrice Character. (stop_price) "Trigger trade price to activate this
#'  order as a decimal string. If this is set then this is treated as a Stop
#'    Limit Order and stop_direction is expected to be set too."
#'@param stopDir Character. (stop_direction) "Side of the trigger price to
#'  activate the order. This should be set if stop_price is also set." One of
#'  "BELOW", "ABOVE" or "RELATIVE_LAST_TRADE".
#'@param cryptoAccId Character. (base_account_id) The ID of the cryptocurrency
#'  account to use for this order.
#'@param fiatAccId Character. (counter_account_id) The ID of the fiat currency
#'  account to use for this order.
#'@param ttl Integer. "Specifies the number of milliseconds after timestamp the
#'  request is valid for. If timestamp is not specified, ttl will not be used."
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Character. The ID of the newly created order, if successful. Will
#'  throw an error otherwise.
#'@examples
#'\dontrun{
#'  orderId <- placeBuyOrder(pair = 'XRPZAR', volume = 1, price = 10.36,
#'                           cryptoAccId = '8732530234228432372',
#'                           fiatAccId = '1217718640771374350',
#'                           un = "xxx", pw = "xxx")
#'}
#'@export
#'
placeBuyOrder <- function(
    pair,
    timeInForce = c("GTC", "IOC", "FOK")[1],
    postOnly = FALSE,
    volume,
    price,
    stopPrice = NA_real_,
    stopDir = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE")[3],
    cryptoAccId = NA_character_,
    fiatAccId = NA_character_,
    ttl = NA_integer_,
    un, pw) {

  timeInForce <- match.arg(
    arg = timeInForce,
    choices =  c("GTC", "IOC", "FOK"),
    several.ok = FALSE)

  if (timeInForce %in% c("IOC", "FOK")) {
    postOnly <- FALSE
  }

  stopDir <- match.arg(
    arg = stopDir,
    choices = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE"),
    several.ok = FALSE)

  q <- sprintf(
    "https://api.luno.com/api/1/postorder?pair=%s&type=BID&time_in_force=%s&post_only=%s&volume=%s&price=%s",
    pair,
    timeInForce,
    ifelse(postOnly, "true", "false"),
    volume,
    price)

  if (!is.na(cryptoAccId)) {
    q <- paste0(q, "&base_account_id=", cryptoAccId)
  }
  if (!is.na(fiatAccId)) {
    q <- paste0(q, "&counter_account_id=", fiatAccId)
  }

  if (!is.na(stopPrice)) {
    q <- sprintf("%s&stop_price=%s", q, stopPrice)
    q <- sprintf("%s&stop_direction=%s", q, stopDir)
  }

  if (!is.na(ttl)) {

    if (ttl < 1 | ttl > 10000) {
      stop("Invalid ttl. Allowed range: [1 .. 10000]")
    }

    ttl <- as.integer(ttl)
    ts <- as.character(round(as.numeric(lubridate::now(tzone = "UTC")) * 1000, digits = 0))
    q <- sprintf("%s&timestamp=%s", q, ts)
    q <- sprintf("%s&ttl=%s", q, ttl)

  }

  res <- httr::POST(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to place BUY order. Status code: %s",
                 res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  return(res$order_id)
}



#'@title placeSellOrder
#'@description Place a SELL order in the order book.
#'@param pair Character. The trading pair.
#'@param timeInForce Character. (time_in_force) For how long the order should
#'  remain in the order book. One of "GTC" (good until cancelled),
#'  "IOC" (immediate or cancel) or "FOK" (fill or kill).
#'@param postOnly Logical. (post_only) "Post-only Orders will be cancelled if
#'they would otherwise have traded immediately."
#'@param volume Character. "Amount of cryptocurrency to sell as a decimal string in
#'  units of the currency."
#'@param price Character. The amount of fiat currency wanted per unit of cryptocurrency.
#'@param stopPrice Character. (stop_price) "Trigger trade price to activate this
#'  order as a decimal string. If this is set then this is treated as a Stop
#'  Limit Order and stop_direction is expected to be set too."
#'@param stopDir Character. (stop_direction) "Side of the trigger price to
#'  activate the order. This should be set if stop_price is also set." One of
#'  "BELOW", "ABOVE" or "RELATIVE_LAST_TRADE".
#'@param cryptoAccId Character. (base_account_id) The ID of the cryptocurrency
#'  account to use for this order.
#'@param fiatAccId Character. (counter_account_id) The ID of the fiat currency
#'  account to use for this order.
#'@param ttl Integer. "Specifies the number of milliseconds after timestamp the
#'  request is valid for. If timestamp is not specified, ttl will not be used."
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Character. The ID of the newly created order, if successful. Will
#'  throw an error otherwise.
#'@examples
#'\dontrun{
#'  orderId <- placeSellOrder(pair = 'XRPZAR', volume = 1, price = 10.52,
#'                            cryptoAccId = '8732530234228432372',
#'                            fiatAccId = '1217718640771374350',
#'                            un = "xxx", pw = "xxx")
#'}
#'@export
#'
placeSellOrder <- function(
    pair,
    timeInForce = c("GTC", "IOC", "FOK")[1],
    postOnly = FALSE,
    volume,
    price,
    stopPrice = NA_real_,
    stopDir = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE")[3],
    cryptoAccId = NA_character_,
    fiatAccId = NA_character_,
    ttl = NA_integer_,
    un, pw) {

  timeInForce <- match.arg(
    arg = timeInForce,
    choices =  c("GTC", "IOC", "FOK"),
    several.ok = FALSE)

  if (timeInForce %in% c("IOC", "FOK")) {
    postOnly <- FALSE
  }

  stopDir <- match.arg(
    arg = stopDir,
    choices = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE"),
    several.ok = FALSE)

  q <- sprintf(
    "https://api.luno.com/api/1/postorder?pair=%s&type=ASK&time_in_force=%s&post_only=%s&volume=%s&price=%s",
    pair,
    timeInForce,
    ifelse(postOnly, "true", "false"),
    volume,
    price)

  if (!is.na(cryptoAccId)) {
    q <- paste0(q, "&base_account_id=", cryptoAccId)
  }
  if (!is.na(fiatAccId)) {
    q <- paste0(q, "&counter_account_id=", fiatAccId)
  }

  if (!is.na(stopPrice)) {
    q <- sprintf("%s&stop_price=%s", q, stopPrice)
    q <- sprintf("%s&stop_direction=%s", q, stopDir)
  }

  if (!is.na(ttl)) {

    if (ttl < 1 | ttl > 10000) {
      stop("Invalid ttl. Allowed range: [1 .. 10000]")
    }

    ttl <- as.integer(ttl)
    ts <- as.character(round(as.numeric(lubridate::now(tzone = "UTC")) * 1000, digits = 0))
    q <- sprintf("%s&timestamp=%s", q, ts)
    q <- sprintf("%s&ttl=%s", q, ttl)

  }

  res <- httr::POST(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to place SELL order. Status code: %s",
                 res$status_code))
  }

  res <- httr::content(res, as = "parsed")
  return(res$order_id)

}



#'@title getOrderDetails
#'@description Get a specific order's details.
#'@param orderId Character. The order ID.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@examples
#'\dontrun{
#'  getOrderDetails('BXM45TBGCAJQQSC', un = "xxx", pw = "xxx")
#'}
#'@export
#'
getOrderDetails <- function(orderId, un, pw) {

  res <- httr::GET(
    url = sprintf("https://api.luno.com/api/1/orders/%s", orderId),
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get order details for order %s. Status code: %s",
                 orderId, res$status_code))
  }

  res <- httr::content(res, as = "parsed")

  dfDets <- NULL
  if (length(res$trades) > 0) {
    dfDets <- as.data.frame(
      data.table::rbindlist(
        l = lapply(X = res$trades, FUN = data.frame),
        use.names = TRUE,
        fill = TRUE))
  }

  res[c("trades")] <- NULL
  dfGen <- data.frame(res)
  if (length(dfDets) > 0) {
    df <- cbind(dfGen, dfDets)
  } else {
    df <- dfGen
  }

  vnmsNum <- intersect(
    c("limit_price", "limit_volume", "base", "counter",
      "fee_base", "fee_counter", "price", "volume"),
    names(df))
  df[vnmsNum] <- lapply(X = df[vnmsNum], FUN = as.numeric)

  vnmsPosix <- c(
    "creation_timestamp",
    "expiration_timestamp",
    "completed_timestamp")
  df[vnmsPosix] <- lapply(X = df[vnmsPosix], FUN = function(x) {
    x <- lubridate::as_datetime(
      x = x/1000,
      origin = "1970-01-01 00:00:00")
    return(x)
  })

  return(df)
}



#'@title cancelOrder
#'@description Cancel an order.
#'@param orderId Character. The ID of the order to cancel.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return Logical. TRUE, if successful; throws an error otherwise.
#'@export
#'
cancelOrder <- function(orderId, un, pw) {

  res <- httr::POST(
    url = sprintf("https://api.luno.com/api/1/stoporder?order_id=%s",
                  orderId),
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to cancel order %s. Status code: %s",
                 orderId, res$status_code))
  }

  res <- httr::content(res, as = "parsed")

  return(res$success)
}



#'@title getFeeInfo
#'@description Returns the maker and taker fees currently applicable to the user,
#'  along with their 30-day trading volume - for a specific pair.
#'@param pair Character. The trading pair.
#'@param un Character. API key ID.
#'@param pw Character. API key secret.
#'@return A character vector with the following named items:
#'  30_day_vol - The user's 30-day trading volume for the pair.
#'  maker_fee - The maker fee applicable to the user for the trading pair.
#'  taker_fee - The taker fee applicable to the user for the trading pair.
#'@export
#'
getFeeInfo <- function(pair, un, pw) {

  q <- sprintf("https://api.luno.com/api/1/fee_info?pair=%s", pair)

  res <- httr::GET(
    url = q,
    config = c(
      httr::authenticate(
        user = un,
        password = pw,
        type = "basic"),
      httr::config(
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2)))

  if (res$status_code > 299) {
    stop(sprintf("Failed to get fee information. Status code: %s", res$status_code))
  }

  res <- httr::content(res, as = "parsed")

  return(
    c('30_day_vol' = res$thirty_day_volume,
      maker_fee = res$maker_fee,
      taker_fee = res$taker_fee))
}



