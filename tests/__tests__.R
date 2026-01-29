# un <- Sys.getenv("LUNO_API_KEY_ID")
# pw <- Sys.getenv("LUNO_API_KEY_SECRET")
# 
# # ------------------------------ ACCOUNTS ------------------------------------ #
# 
# res <- createAccount(
#   currency = "USDT",
#   name = "USDT2",
#   un = un,
#   pw = pw)
# 
# 
# res <- renameAccount(
#   id = "4228432372873253023",
#   name = "ETH1",
#   un = un,
#   pw = pw)
# 
# 
# res <- getAccountBalances(
#   assets = NULL,
#   un = un,
#   pw = pw)
# 
# 
# res <- getPendingTxs(
#   accountId = "4228432372873253023",
#   un = un,
#   pw = pw)
# 
# 
# res <- getCompletedTxs(
#   accountId = "4228432372873253023",
#   minRow = -100,
#   maxRow = 0,
#   types = c(6,7),
#   un, pw)
# 
# 
# # ------------------------------ BENEFICIARIES-------------------------------- #
# # TODO.
# 
# # ------------------------------ MARKET -------------------------------------- #
# 
# res <- getTicker(pair = "XRPUSDT")
# 
# 
# res <- getRecentTxs(
#   pair = "XRPUSDT",
#   afterTs = NULL)
# res <- getRecentTxs(
#   pair = "XRPUSDT",
#   afterTs = lubridate::now(tzone = "UTC") - lubridate::hours(4))
# 
# 
# res <- getTopOrderBook(pair = "XRPUSDT")
# 
# 
# res <- getMarketInfo(pair = NULL)
# res <- getMarketInfo(pair = "XRPUSDT")
# 
# 
# res <- getCandles(
#   pair = "XRPZAR",
#   since = lubridate::now(tzone = "UTC") - lubridate::hours(2),
#   duration = 900,
#   un = un,
#   pw = pw)
# 
# 
# # ------------------------------ ORDERS -------------------------------------- #
# 
# res <- getFeeInfo(pair = "XRPUSDT", un = un, pw = pw)
# 
# 
# res <- buyNow(
#   pair = "XRPUSDT",
#   totalFiat = 2.0,
#   cryptoAccId = "4228432372873253023",
#   fiatAccId = "5454730117133000732",
#   ttl = NA_integer_,
#   un = un,
#   pw = pw)
# 
# 
# res <- sellNow(
#   pair = "XRPUSDT",
#   totalCrypto = 1.11,
#   cryptoAccId = "4228432372873253023",
#   ttl = NA_integer_,
#   un = un,
#   pw = pw)
# 
# 
# res <- placeBuyOrder(
#   pair = "XRPUSDT",
#   timeInForce = c("GTC", "IOC", "FOK")[1],
#   postOnly = FALSE,
#   volume = 1,
#   price = 1.76,
#   stopPrice = NA_real_,
#   stopDir = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE")[3],
#   cryptoAccId = NA_character_,
#   fiatAccId = NA_character_,
#   ttl = NA_integer_,
#   un = un,
#   pw = pw)
# 
# 
# res <- placeSellOrder(
#   pair = "XRPUSDT",
#   timeInForce = c("GTC", "IOC", "FOK")[1],
#   postOnly = FALSE,
#   volume = 1.11,
#   price = 1.83,
#   stopPrice = NA_real_,
#   stopDir = c("BELOW", "ABOVE", "RELATIVE_LAST_TRADE")[3],
#   cryptoAccId = "4228432372873253023",
#   fiatAccId = NA_character_,
#   ttl = NA_integer_,
#   un, pw)
# 
# 
# res <- getOrderDetails(
#   orderId = "BMATBXJDF8U3Z39",
#   un = un,
#   pw = pw)
# 
# 
# cancelOrder(
#   orderId = "XVW2YXZ7B66BXNS",
#   un = un,
#   pw = pw)
# 
# 
