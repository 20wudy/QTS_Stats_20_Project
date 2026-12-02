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
                    show_news_viewer = FALSE,
                    mode = c("turns", "timed"), turns = 20) {
  if (!interactive()) {
    stop("Run run_game() in the R or RStudio console.")
  }
  mode <- match.arg(mode)
  round_length <- if (mode == "turns") turns else duration
  stopifnot(is.numeric(round_length), length(round_length) == 1L,
            is.finite(round_length), round_length > 0,
            round_length == floor(round_length),
            is.numeric(starting_cash), length(starting_cash) == 1L,
            is.finite(starting_cash), starting_cash > 0)
  
  source("market.R", local = TRUE)
  source("news.R", local = TRUE)
  source("bots.R", local = TRUE)
  source("stock_panel.R", local = TRUE)
  source("achievements.R", local = TRUE)
  source("player_panel.R", local = TRUE)
  
  market <- start_market(duration = round_length, starting_cash = starting_cash,
                        players = c("Player", "Random Bot", "News Bot"))
  market$latest_headline <- "No news yet."
  starting_prices <- setNames(market$stocks$price, market$stocks$ticker)
  bots <- init_bots(market$starting_cash, market$stocks$ticker)
  bots$accounts$random$player <- "Random Bot"
  bots$accounts$news$player <- "News Bot"
  
  elapsed <- 0L
  news_intervals <- if (mode == "turns") 1:2 else 5:10
  news_times <- c(0,cumsum(sample(news_intervals, 14, replace = TRUE)))
  news_times <- news_times[news_times < round_length]
  
  latest_news <- NULL
  price_history <- list()
  # Store ongoing news effects
  pending_news <- list()
  
  # Publish news according to game progress
  
  publish_news <- function() {
    
    progress <- elapsed / round_length
    
    if (progress < 0.30) {
      phase <- "opening"
    } else if (progress < 0.70) {
      phase <- "middle"
    } else {
      phase <- "final"
    }
    
    event <- random_news(
      show_viewer = show_news_viewer,
      phase = phase
    )
    
    # No remaining news
    
    if (is.null(event)) {
      return(invisible(NULL))
    }
    
    # Apply news gradually over the next three steps
    
    pending_news[[length(pending_news) + 1L]] <<- list(
      target = event$target,
      price_change = (1 + event$price_change)^(1 / 3) - 1,
      remaining = 3L
    )
    
    # Update the latest headline
    
    market$latest_headline <<- event$topics
    
    latest_news <<- list(
      event_id = nrow(news_history),
      tickers = news_tickers(
        market$stocks, event$target
      ),
      price_change = event$price_change
    )
    
    # Display news information
    
    cat("\nBreaking news:", event$topics, "\n")
    
    cat(
      "Affected stocks:",
      paste(latest_news$tickers, collapse = ", "),
      "\n"
    )
  }
  
  record_prices <- function() {
    price_history[[elapsed + 1L]] <<- data.frame(
      time = elapsed,
      ticker = market$stocks$ticker,
      price = market$stocks$price
    )
  }
  
  bot_trade <- function(account, ticker, side, quantity) {
    previous_count <- nrow(market$trades)
    market <<- place_order(market, account$player, ticker, side, quantity)
    if (nrow(market$trades) > previous_count) {
      trade <- market$trades[previous_count + 1L, ]
      cat(sprintf("%s: %s %d %s at $%.2f\n", trade$player, trade$side,
                  trade$shares, trade$ticker, trade$price))
      }
    account$cash <- market$accounts$cash[market$accounts$player == account$player]
    holdings <- market$holdings[market$holdings$player == account$player, ]
    account$holdings <- setNames(holdings$shares, holdings$ticker)
    account
  }
  
  advance_market <- function(target_time) {
    while (market$active && elapsed < target_time) {
      elapsed <<- elapsed + 1L
      market <<- market_tick(market)
      
      # Apply ongoing news effects
      if (market$active && length(pending_news) > 0) {
        
        for (i in seq_along(pending_news)) {
          
          effect <- pending_news[[i]]
          
          market <<- apply_news(
            market,
            effect$target,
            effect$price_change
          )
          
          pending_news[[i]]$remaining <<-
            effect$remaining - 1L
        }
        
        # Remove completed news effects
        pending_news <<- Filter(
          function(x) x$remaining > 0,
          pending_news
        )
      }
      
      if (market$active && elapsed %in% news_times) {
        publish_news()
      }
      
      prices <- setNames(market$stocks$price, market$stocks$ticker)
      bots <<- run_bots(bots, elapsed, market$active, prices, bot_trade,
        news = latest_news,
        check_interval = if (mode == "turns") 1 else 5
      )
      
      record_prices()
    }
    
    market
  }
  
  get_market <- function() {
    if (mode == "timed") {
      target_time <- min(round_length, floor(proc.time()[["elapsed"]] - start_time))
      return(advance_market(target_time))
      }
    market
  }

  wait_turn <- function() {
    advance_market(elapsed + 1L)
  }
  
  submit_order <- function(ticker, side, quantity) {
    previous_count <- nrow(market$trades)
    market <<- place_order(market, "Player", ticker, side, quantity)
    cat(market$message, "\n")
    if (nrow(market$trades) > previous_count) {
      record_prices()
      if (mode == "turns") {
        return(wait_turn())
      }
    }
    market
  }
  
  show_stocks <- function() {
    panel_stocks <- market$stocks
    panel_stocks$current_price <- panel_stocks$price
    panel_stocks$start_price <- unname(starting_prices[panel_stocks$ticker])
    update_panel(panel_stocks, do.call(rbind, price_history),
                 news_history, market$seconds_left,
                 time_unit = if (mode == "turns") "turns" else "seconds")
  }
 
  publish_news()
  record_prices()
  start_time <- proc.time()[["elapsed"]]
  player_panel(get_market, submit_order, show_stocks, starting_prices,
               wait_turn = if (mode == "turns") wait_turn else NULL)
  
  if (market$active) {
    market <- end_market(market)
  }
  cat("\nFinal rankings\n")
  print(market$rankings, row.names = FALSE)
  display_achievements(market)
  invisible(market)
}
