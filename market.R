# ==========================================
# QTS - Stock Market Simulator
# Responsible: Xinyi Li
# ==========================================

# Tasks:
# 1. Create five fictional stocks.
# 2. Assign starting prices and volatility levels.
# 3. Implement a game clock and start/reset/end functions.
# 4. Update stock prices every second.
# 5. Apply news effects to stock prices.
# 6. Process buy and sell orders.
# 7. Maintain player and bot accounts.
# 8. Calculate final rankings.


# Create five stocks with starting prices and volatility.
stocks <- data.frame(
  name = c("NovaCircuit", "HarborStone Bank", "EmberGrid Energy",
           "ClearBloom Pharma", "OrbitLedger"),
  ticker = c("NVCT", "HSBK", "EMGD", "CBPH", "ORLD"),
  sector = c("Technology", "Banking", "Energy", "Healthcare", "Crypto"),
  price = c(80, 45, 60, 55, 30),
  volatility = c(0.012, 0.005, 0.010, 0.008, 0.020)
)

# Simulate everyday normal price changes.
update_prices <- function(stocks) {
  for (i in seq_len(nrow(stocks))) {
    possibility <- sample(c(-1, 0, 1), size = 1)
    change <- possibility * stocks$volatility[i]
    new_price <- stocks$price[i] * (1 + change)
    stocks$price[i] <- round(new_price, digits=2)
  }
  
  return(stocks)
}

# Start a round with equal cash and zero holdings for everyone.
start_market <- function(duration = 60,
                         starting_cash = 1000,
                         players = c("Player", "Bot 1", "Bot 2")) {
  accounts <- data.frame(player = players, cash = starting_cash)
  
  holdings <- data.frame(
    player=rep(players, each = nrow(stocks)),
    ticker=rep(stocks$ticker, times = length(players)),
    shares=0,
    average_cost =0
  )
  
  trades <- data.frame(
    player = character(),
    ticker = character(),
    side = character(),
    shares = numeric(),
    price = numeric(),
    profit = numeric()
  )
  
  return(list(
    stocks = stocks,
    accounts = accounts,
    holdings = holdings,
    trades = trades,
    duration = duration,
    seconds_left = duration,
    starting_cash = starting_cash,
    active = duration > 0,
    message = "Round started."
  ))
}

# Reset prices, accounts, holdings, trades, and the clock.
reset_market <- function(market) {
  return(start_market(
    duration=market$duration, 
    starting_cash=market$starting_cash,
    players=market$accounts$player
    ))
}

# Rank players by cash + the current value of their shares.
rank_players <- function(market) {
  rankings <- market$accounts
  rankings$total_assets <- rankings$cash
  
  for (i in seq_len(nrow(rankings))) {
    player <- rankings$player[i]
    rows <- which(market$holdings$player == player)
    player_holdings <- market$holdings[rows, ]
    
    stock_value<-0
    
    for (n in seq_len(nrow(player_holdings))){
      ticker<- player_holdings$ticker[n]
      stock_row<- which(market$stocks$ticker==ticker)
      price<-market$stocks$price[stock_row]
      shares<-player_holdings$shares[n]
      stock_value <- stock_value +shares*price
    }
    
    rankings$total_assets[i]<- round(rankings$cash[i] +stock_value,digits=2)
  }
  
  row_order <- order(rankings$total_assets, decreasing=TRUE)
  rankings <- rankings[row_order, ]
  return(rankings)
}

# End and save the final rankings.
end_market <- function(market) {
  market$active <- FALSE
  market$seconds_left <- 0
  market$rankings <- rank_players(market)
  market$message <- "Round ended."
  return(market)
}

# Advance the market by one second.
market_tick <- function(market) {
  if (market$active==TRUE) {
    market$stocks <- update_prices(market$stocks)
    market$seconds_left <- market$seconds_left - 1
    
    if (market$seconds_left <= 0) {
      market <- end_market(market)
    }
  }
  return(market)
}

# Apply news as a factor affect stocks.
# Translate a news target to the fictional market tickers.
news_tickers <- function(stocks, target) {
  if (target == "Overall Market") {
    return(stocks$ticker)
  }
  
  return(intersect(stocks$ticker, target))
}
  
  news_to_stocks <- c(
    "NVIDIA (NVDA)" = "NVCT",
    "Tesla (TSLA)" = "NVCT",
    "Microsoft (MSFT)" = "NVCT",
    "Apple (AAPL)" = "NVCT",
    "Alphabet (GOOGL)" = "NVCT",
    "Banking Sector" = "HSBK",
    "Energy Sector" = "EMGD",
    "Bitcoin / Crypto" = "ORLD",
    "Pfizer (PFE)" = "CBPH"
  )
  
  intersect(stocks$ticker, unname(news_to_stocks[target]))
}

# Apply news to the affected stocks.
apply_news <- function(market, target, price_change) {
  if (market$active == FALSE) {
    market$message <- "The round has ended."
    return(market)
  }
  
  rows <- which(market$stocks$ticker %in% news_tickers(market$stocks, target))
  
  if (length(rows) == 0) {
    market$message <- "Unknown news target."
    return(market)
  }
  
  new_prices <- market$stocks$price[rows] * (1 + price_change)
  market$stocks$price[rows] <- round(new_prices, digits = 2)
  
  return(market)
}

# Process buy and sell orders for both players and bots.
place_order <- function(market, player, ticker, side, quantity) {
  if (market$active==FALSE) {
    market$message <- "The round has ended."
    return(market)
  }
  
  account_row <- which(market$accounts$player==player)
  stock_row <- which(market$stocks$ticker==ticker)
  
  if (length(account_row)!= 1 || length(stock_row)!=1) {
    market$message <- "Unknown player or stock."
    return(market)
  }
  
  if(quantity <= 0 || quantity!=floor(quantity)) {
    market$message <- "Enter a positive integers of shares."
    return(market)
  }
  
  holding_row <- which(market$holdings$player == player &market$holdings$ticker == ticker)
  shares <- market$holdings$shares[holding_row]
  average_cost <- market$holdings$average_cost[holding_row]
  price <- market$stocks$price[stock_row]
  order_value <- round(price * quantity, digits=2)
  cash <- market$accounts$cash[account_row]
  profit <- NA
  
  if (side == "buy") {
    if (cash < order_value) {
      market$message <- "Insufficient cash."
      return(market)
    }
    
    new_shares <- shares + quantity
    average_cost <- (shares * average_cost + order_value) / new_shares
    cash <- cash - order_value
    trade_change <- 0.001 # activity affects stocks
    
  } else if (side == "sell") {
    if (shares < quantity) {
      market$message <- "Insufficient shares."
      return(market)
    }
    
    new_shares <- shares - quantity
    profit <- round(order_value - quantity * average_cost, digits=2)
    cash <- cash + order_value
    trade_change <- -0.001
    
    if (new_shares == 0) {
      average_cost <- 0
    }
  } else {
    market$message <- "Choose buy or sell."
    return(market)
  }
  
  market$accounts$cash[account_row] <- round(cash, digits=2)
  market$holdings$shares[holding_row] <- new_shares
  market$holdings$average_cost[holding_row] <- average_cost
  market$trades[nrow(market$trades) + 1,  ] <-
  list(player, ticker, side, quantity, price, profit)
  
  # Apply price after the order fills at the quoted price.
  new_price <- price * (1 + trade_change)
  market$stocks$price[stock_row] <- round(new_price,digits=2)
  market$message <- paste("Order is successfully finished:", side, quantity, ticker)
  return(market)
}

