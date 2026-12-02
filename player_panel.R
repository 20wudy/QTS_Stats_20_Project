# ==========================================
# QTS - Player Panel
# Responsible: Zican Huang
# ==========================================

# Tasks:
# 1. Display available cash and portfolio value.
# 2. Calculate overall returns.
# 3. Display stock holdings and average purchase costs.
# 4. Calculate unrealized profit and loss.
# 5. Display recent transactions.
# 6. Display player and bot rankings.
# 7. Create stock selection and quantity inputs.
# 8. Display estimated order values.
# 9. Display Buy and Sell choices.
# 10. Show trade confirmations and error messages.

cash <- 1000

player_panel <- function(get_market, submit_order, show_stocks, starting_prices,
                         wait_turn = NULL) {

# 1. Display available cash and portfolio value.
display_info <- function(player)
{
  print(paste("Cash: $", player$money))
  
  total <- sum(player$amount * prices) + player$money
  print(paste("Portfolio value: $", total))
}

# 2. Calculate overall returns.
display_returns <- function(player)
{
  total <- sum(player$amount * prices) + player$money
  percent <- (total - cash) / cash * 100
  
  print(paste("Return:", round(percent, 2), "%"))
}

# 3. Display stock holdings and average purchase costs.
display_holdings <- function(player)
{
  data <- data.frame(Stock = stocks, Quantity = player$amount, AveCost = player$cost)
  
  data <- data[data$Quantity > 0, ]
  print(data)
}

# 4. Calculate unrealized profit and loss.
display_profit <- function(player)
{
  profit <- sum((prices - player$cost) * player$amount)
  
  print(paste("Profit and Loss: $", round(profit, 2)))
}

# 5. Display recent transactions.
display_trades <- function(player)
{
  print(tail(player$trades, 5))
}

# Display profitable sells.
display_profitable_sells <- function(player)
{
  print(paste("Profitable sells:", player$profitable_sells))
}

# 6. Display player and bot rankings.
display_rankings <- function(market) {
  print(rank_players(market))
}

# 7. Create stock selection and quantity inputs.
# 8. Display estimated order values.
display_order <- function(n, q)
{
  total <- prices[n] * q
  
  if(is.na(q) || q <= 0 || q != floor(q))
  {
    print("Enter a valid quantity.")
  }
  else
  {
    print(paste("Order value: $", total))
  }
}


# 9. Display Buy and Sell choices.
market <- get_market()
time_unit <- if (is.null(wait_turn)) "seconds" else "turns"
if (!is.null(wait_turn)) {
  cat("A completed trade or option 13 advances the market one turn.\n")
}
while (market$active) {
  cat("\n------ Player Panel ------\n")
  cat("Remaining:", market$seconds_left, time_unit, "\n")
  quotes <- market$stocks[c("ticker", "price")]
  changes <- 100 * (quotes$price / starting_prices[quotes$ticker] - 1)
  quotes$price <- sprintf("$%.2f", quotes$price)
  quotes$change <- sprintf("%+.2f%%", changes)
  print(quotes, row.names = FALSE)
  cat("Latest headline:", market$latest_headline, "\n")
  print("1. My Info")
  print("2. Returns")
  print("3. My holdings")
  print("4. Profit and Loss")
  print("5. Recent transactions")
  print("6. Profitable sells")
  print("7. Rankings")
  print("8. Buy")
  print("9. Sell")
  print("10. End game and view final rankings")
  print("11. Stock chart and news")
  print("12. Achievements")
  if (!is.null(wait_turn)) {
    print("13. Advance to next turn")
  }
  choice <- trimws(readline("Choose (Enter to refresh): "))
  market <- get_market()
  if (!market$active || choice == "10") {
    break
  }
  if (choice == "13" && !is.null(wait_turn)) {
    market <- wait_turn()
    next
  }
  
  stocks <- market$stocks$ticker
  prices <- market$stocks$price
  cash <- market$starting_cash
  holdings <- market$holdings[market$holdings$player == "Player", ]
  holdings <- holdings[match(stocks, holdings$ticker), ]
  trades <- market$trades[market$trades$player == "Player", ]
  
  player <- list(
    money = market$accounts$cash[market$accounts$player == "Player"],
    amount = holdings$shares,
    cost = holdings$average_cost,
    profitable_sells = sum(trades$side == "sell" & trades$profit > 0,
                           na.rm = TRUE),
    trades = data.frame(
      Action = trades$side,
      Stock = trades$ticker,
      Quantity = trades$shares,
      Price = trades$price,
      Total = round(trades$shares * trades$price, 2),
      Profit = trades$profit
    )
  )
  
  if (choice %in% c("8", "9")) {
    print(market$stocks[c("ticker", "price")])
    n <- match(trimws(readline("Choose stock by row number: ")),
               as.character(seq_along(stocks)))
    q <- suppressWarnings(as.numeric(readline("Enter quantity: ")))
    
    market <- get_market()
    if (!market$active) {
      break
    }
    
    if (is.na(n) || !is.finite(q) || q <= 0 || q != floor(q)) {
      print("Invalid stock or quantity.")
    } else {
      prices <- market$stocks$price
      display_order(n, q)
      side <- if (choice == "8") "buy" else "sell"
      market <- submit_order(stocks[n], side, q)
    }
  } else if (choice != "") {
    switch(choice,
           "1" = display_info(player),
           "2" = display_returns(player),
           "3" = display_holdings(player),
           "4" = display_profit(player),
           "5" = display_trades(player),
           "6" = display_profitable_sells(player),
           "7" = display_rankings(market),
           "11" = show_stocks(),
           "12" = display_achievements(market),
           print("Invalid choice.")
    )
  }
}
}
