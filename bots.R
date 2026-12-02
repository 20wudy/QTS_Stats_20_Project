# ==========================================
# QTS - Trading Bot Simulator
# Responsible: Da-Yi Wu
# ==========================================

# Tasks:
# 1. Initialize bots with the same cash as the player.
# 2. Create bots with different trading strategies.
# 3. Make trading decisions every few seconds.
# 4. Use prices, news, and holdings to make decisions.
# 5. Submit buy and sell orders through the trading function.
# 6. Stop trading when the round ends.
# 7. Include one random trading bot.


# Call once at the start of each round using the player's starting cash amount.
init_bots <- function(starting_cash, tickers) {
  account <- list(
    cash = starting_cash,
    holdings = setNames(integer(length(tickers)), tickers)
  )
  
  list(
    accounts = list(random = account, news = account),
    last_check = 0,
    last_news_id = 0,
    previous_prices = numeric()
  )
}

# Call from the game clock and keep the returned state for the next tick.
# prices is a named numeric vector keyed by ticker.
# news is NULL or a list with event_id (increasing for each publication),
# tickers (affected market tickers), and price_change (signed decimal).
# trade(account, ticker, side, quantity) returns the updated account, or the
# original account if the order is rejected. Use the same function for players.

run_bots <- function(bots, elapsed, round_active, prices, trade, news = NULL,
                     check_interval = 5) {
  
  if (!round_active || elapsed - bots$last_check < check_interval) {
    return(bots)
  }
  
  bots$last_check <- elapsed
  prices <- prices[is.finite(prices) & prices > 0]
  previous_prices <- bots$previous_prices
  bots$previous_prices <- prices
  
  random_account <- bots$accounts$random
  random_tickers <- intersect(names(prices), names(random_account$holdings))
  if (length(random_tickers) > 0) {
    ticker <- sample(random_tickers, 1L)
    side <- sample(
      c("buy", "sell", "hold"),
      1L,
      prob = c(0.5, 0.3, 0.2)
    )
    can_buy <- side == "buy" && random_account$cash >= prices[[ticker]]
    can_sell <- side == "sell" && random_account$holdings[[ticker]] > 0
    
    if (can_buy || can_sell) {
      
      if (can_buy) {
        max_quantity <- min(
          5,
          floor(random_account$cash / prices[[ticker]])
        )
      } else {
        max_quantity <- min(
          5,
          random_account$holdings[[ticker]]
        )
      }
      
      quantity <- sample(seq_len(max_quantity), 1L)
      
      bots$accounts$random <- trade(
        random_account, ticker, side, quantity
      )
    }
  }
  
  news_account <- bots$accounts$news
  tracked_tickers <- intersect(names(prices), names(news_account$holdings))
  dip_candidates <- tracked_tickers
  
  if (!is.null(news) && news$event_id > bots$last_news_id) {
    bots$last_news_id <- news$event_id
    affected <- intersect(news$tickers, tracked_tickers)
    
    if (news$price_change > 0) {
      affordable <- affected[prices[affected] <= news_account$cash]
      if (length(affordable) > 0) {
        ticker <- affordable[[1L]]
        
        quantity <- min(
          5,
          floor(news_account$cash / prices[[ticker]])
        )
        
        bots$accounts$news <- trade(
          news_account, ticker, "buy", quantity
        )
        return(bots)
      }
    } else if (news$price_change < 0) {
      dip_candidates <- setdiff(dip_candidates, affected)
      held <- affected[news_account$holdings[affected] > 0]
      if (length(held) > 0) {
        ticker <- held[[1L]]
        
        quantity <- min(
          5,
          news_account$holdings[[ticker]]
        )
        
        bots$accounts$news <- trade(
          news_account, ticker, "sell", quantity
        )
        return(bots)
      }
    }
  }
  
  # If no headline led to a trade, buy the largest affordable dip of 1% or more.
  comparable <- intersect(dip_candidates, names(previous_prices))
  affordable <- comparable[prices[comparable] <= news_account$cash]
  price_ratio <- prices[affordable] / previous_prices[affordable]
  if (length(price_ratio) > 0 && min(price_ratio) <= 0.99) {
    ticker <- affordable[[which.min(price_ratio)]]
    
    quantity <- min(
      5,
      floor(news_account$cash / prices[[ticker]])
    )
    
    bots$accounts$news <- trade(
      news_account, ticker, "buy", quantity
    )
  }
  
  bots
}