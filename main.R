# ==========================================
# QTS - Main Game
# Group 2 - STATS 20
# ==========================================

# Purpose:
# Integrate all six project modules into one game.

# Modules:
# news.R          - Siying Qiu
# bots.R          - Da-Yi Wu
# market.R        - Xinyi Li
# stock_panel.R   - Sijiu Xie
# player_panel.R  - Zican Huang
# achievements.R  - Jiayi Teng

# Integration Tasks:
# 1. Load the required R packages.
# 2. Connect all six modules.
# 3. Initialize the game.
# 4. Coordinate game updates and user interactions.
# 5. Test the complete application.


run_game <- function(duration = 180, starting_cash = 1000,
                     show_news_viewer = FALSE) {
  if (!interactive()) {
    stop("Run run_game() in the R or RStudio console.")
  }
  stopifnot(is.numeric(duration), length(duration) == 1L,
            is.finite(duration), duration > 0, duration == floor(duration))
  
  source("market.R", local = TRUE)
  source("news.R", local = TRUE)
  source("bots.R", local = TRUE)
  source("stock_panel.R", local = TRUE)
  source("achievements.R", local = TRUE)
  source("player_panel.R", local = TRUE)
  
  market <- start_market(duration = duration, starting_cash = starting_cash)
  starting_prices <- setNames(market$stocks$price, market$stocks$ticker)
  bots <- init_bots(market$starting_cash, market$stocks$ticker)
  bots$accounts$random$player <- "Bot 1"
  bots$accounts$news$player <- "Bot 2"
  
  elapsed <- 0L
  news_times <- cumsum(sample(3:10, 5, replace = TRUE))
  latest_news <- NULL
  price_history <- list()
  
  record_prices <- function() {
    price_history[[elapsed + 1L]] <<- data.frame(
      time = elapsed,
      ticker = market$stocks$ticker,
      price = market$stocks$price
    )
  }
  
  bot_trade <- function(account, ticker, side, quantity) {
    market <<- place_order(market, account$player, ticker, side, quantity)
    account$cash <- market$accounts$cash[market$accounts$player == account$player]
    holdings <- market$holdings[market$holdings$player == account$player, ]
    account$holdings <- setNames(holdings$shares, holdings$ticker)
    account
  }
  
  get_market <- function() {
    target_time <- min(duration, floor(proc.time()[["elapsed"]] - start_time))
    
    while (market$active && elapsed < target_time) {
      elapsed <<- elapsed + 1L
      market <<- market_tick(market)
      
      if (market$active && elapsed %in% news_times) {
        event <- random_news(show_viewer = show_news_viewer)
        market <<- apply_news(market, event$target, event$price_change)
        latest_news <<- list(
          event_id = nrow(news_history),
          tickers = news_tickers(market$stocks, event$target),
          price_change = event$price_change
        )
        cat("\nBreaking news:", event$topics, "\n")
      }
      
      prices <- setNames(market$stocks$price, market$stocks$ticker)
      bots <<- run_bots(bots, elapsed, market$active, prices, bot_trade,
                        news = latest_news)
      record_prices()
    }
    
    market
  }
  
  submit_order <- function(ticker, side, quantity) {
    market <<- place_order(market, "Player", ticker, side, quantity)
    record_prices()
    market
  }
  
  show_stocks <- function() {
    panel_stocks <- market$stocks
    panel_stocks$current_price <- panel_stocks$price
    panel_stocks$start_price <- unname(starting_prices[panel_stocks$ticker])
    update_panel(panel_stocks, do.call(rbind, price_history),
                 news_history, market$seconds_left)
  }
  
  record_prices()
  start_time <- proc.time()[["elapsed"]]
  player_panel(get_market, submit_order, show_stocks)
  
  if (market$active) {
    market <- end_market(market)
  }
  cat("\nFinal rankings\n")
  print(market$rankings, row.names = FALSE)
  display_achievements(market)
  invisible(market)
}