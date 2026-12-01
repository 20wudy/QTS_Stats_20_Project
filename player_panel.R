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
# 9. Add Buy and Sell buttons.
# 10. Show trade confirmations and error messages.

cash <- 1000

### depend on Stock market simulator
stocks <- c("1", "2", "3", "4", "5")
prices <- c(1, 2, 3, 4, 5)

bots <- init_bots(cash, stocks)

# player's infor
player <- list(
  money = cash,
  cost = rep(0, 5),
  amount = rep(0, 5),
  msg = "",
  profitable_sells = 0,
  trades = data.frame(
    Action = character(),
    Stock = character(),
    Quantity = numeric(),
    Price = numeric(),
    Total = numeric(),
    Profit = numeric()
  )
)

# 1. Display available cash and portfolio value.
show_account <- function(player)
{
  print(paste("Cash: $", player$money))
  
  total <- sum(player$amount * prices) + player$money
  print(paste("Portfolio value: $", total))
}

# 2. Calculate overall returns.
show_returns <- function(player)
{
  total <- sum(player$amount * prices) + player$money
  percent <- (total - cash) / cash * 100
  
  print(paste("Return:", round(percent, 2), "%"))
}

# 3. Display stock holdings and average purchase costs.
show_holdings <- function(player)
{
  data <- data.frame(
    Stock = stocks,
    Quantity = player$amount,
    AveCost = player$cost
  )
  
  data <- data[data$Quantity > 0, ]
  print(data)
}

# 4. Calculate unrealized profit and loss.
show_profit <- function(player)
{
  profit <- sum((prices - player$cost) * player$amount)
  
  print(paste("Profit and Loss: $", round(profit, 2)))
}

# 5. Display recent transactions.
show_trades <- function(player)
{
  print(tail(player$trades, 5))
}

# Display profitable sells.
show_profitable_sells <- function(player)
{
  print(paste("Profitable sells:", player$profitable_sells))
}

# 6. Display player and bot rankings.
show_rankings <- function(player)
{
  my_value <- player$money + sum(player$amount * prices)
  
  bot1 <- bots$accounts$random$cash
  bot2 <- bots$accounts$news$cash
  
  ranking <- data.frame(
    Players = c("Me", "Bot 1", "Bot 2"),
    Values = c(my_value, bot1, bot2)
  )
  
  ranking <- ranking[order(-ranking$Values), ]
  print(ranking)
}

# 7. Create stock selection and quantity inputs.
# 8. Display estimated order values.
show_order <- function(n, q)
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

# 9. Buy function.
buy <- function(player, n, q)
{
  total <- prices[n] * q
  
  if(is.na(q) || q <= 0 || q != floor(q))
  {
    player$msg <- "Enter a valid quantity."
  }
  else if(total > player$money)
  {
    player$msg <- "Not enough cash."
  }
  else
  {
    player$money <- player$money - total
    
    player$cost[n] <- (player$cost[n] * player$amount[n] +
                         prices[n] * q) / (player$amount[n] + q)
    
    player$amount[n] <- player$amount[n] + q
    
    new_trade <- data.frame(
      Action = "Buy",
      Stock = stocks[n],
      Quantity = q,
      Price = prices[n],
      Total = total,
      Profit = 0
    )
    
    player$trades <- rbind(player$trades, new_trade)
    
    player$msg <- "Buy successful."
  }
  
  # 10. Show confirmations and error messages.
  print(player$msg)
  
  return(player)
}

# Sell function.
sell <- function(player, n, q)
{
  total <- prices[n] * q
  
  if(is.na(q) || q <= 0 || q != floor(q))
  {
    player$msg <- "Enter a valid quantity."
  }
  else if(q > player$amount[n])
  {
    player$msg <- "Not enough shares."
  }
  else
  {
    profit <- (prices[n] - player$cost[n]) * q
    
    if(profit > 0)
    {
      player$profitable_sells <- player$profitable_sells + 1
    }
    
    player$money <- player$money + total
    player$amount[n] <- player$amount[n] - q
    
    if(player$amount[n] == 0)
    {
      player$cost[n] <- 0
    }
    
    new_trade <- data.frame(
      Action = "Sell",
      Stock = stocks[n],
      Quantity = q,
      Price = prices[n],
      Total = total,
      Profit = profit
    )
    
    player$trades <- rbind(player$trades, new_trade)
    
    player$msg <- "Sell successful."
  }
  
  # 10. Show trade confirmations and error messages.
  print(player$msg)
  
  return(player)
}


while(TRUE)
{
  print("----- Player Panel -----")
  print("1. My account")
  print("2. Returns")
  print("3. My holdings")
  print("4. Profit and Loss")
  print("5. Recent transactions")
  print("6. Profitable sells")
  print("7. Rankings")
  print("8. Buy")
  print("9. Sell")
  print("10. Exit")
  
  choice <- as.numeric(readline("Choose: "))
  
  if(is.na(choice))
  {
    print("Invalid choice.")
  }
  else if(choice == 1)
  {
    show_account(player)
  }
  else if(choice == 2)
  {
    show_returns(player)
  }
  else if(choice == 3)
  {
    show_holdings(player)
  }
  else if(choice == 4)
  {
    show_profit(player)
  }
  else if(choice == 5)
  {
    show_trades(player)
  }
  else if(choice == 6)
  {
    show_profitable_sells(player)
  }
  else if(choice == 7)
  {
    show_rankings(player)
  }
  else if(choice == 8 || choice == 9)
  {
    print("Stocks:")
    print(stocks)
    
    n <- as.numeric(readline("Choose stock number (1-5): "))
    q <- as.numeric(readline("Enter quantity: "))
    
    if(!is.na(n) && n >= 1 && n <= 5 && n == floor(n))
    {
      show_order(n, q)
      
      if(choice == 8)
      {
        player <- buy(player, n, q)
      }
      else
      {
        player <- sell(player, n, q)
      }
    }
    else
    {
      print("Invalid stock.")
    }
  }
  else if(choice == 10)
  {
    break
  }
  else
  {
    print("Invalid choice.")
  }
}
