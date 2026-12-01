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

# player's info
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
display_rankings <- function(player)
{
  ###  Variable ranking should come from market panel.
  print(ranking)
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
while(TRUE)
{
  print("------ Player Panel ------")
  print("1. My Info")
  print("2. Returns")
  print("3. My holdings")
  print("4. Profit and Loss")
  print("5. Recent transactions")
  print("6. Profitable sells")
  print("7. Rankings")
  print("8. Buy")
  print("9. Sell")
  print("10. Exit")
  
  choice <- as.integer(readline("Choose: "))
  
  if(choice == 10)
  {
    break
  }
  else if(choice == 1)
  {
    display_info(player)
  }
  else if(choice == 2)
  {
    display_returns(player)
  }
  else if(choice == 3)
  {
    display_holdings(player)
  }
  else if(choice == 4)
  {
    display_profit(player)
  }
  else if(choice == 5)
  {
    display_trades(player)
  }
  else if(choice == 6)
  {
    display_profitable_sells(player)
  }
  else if(choice == 7)
  {
    display_rankings(player)
  }
  else if(choice == 8)
  {
    print(stocks)
    n <- as.integer(readline("Choose stock (1-5): "))
    q <- as.integer(readline("Enter quantity: "))
    
    if(n >= 1 && n <= 5 && q > 0)
    {
      display_order(n, q)
      # 10. Show trade confirmations and error messages.
      ###  trade() should come from market panel.
      result <- trade("player", n, q, "buy")
      print(result)
    }
    else
    {
      print("Invalid stock or quantity.")
    }
  }
  else if(choice == 9)
  {
    print(stocks)
    n <- as.integer(readline("Choose stock (1-5): "))
    q <- as.integer(readline("Enter quantity: "))
    
    if(n >= 1 && n <= 5 && q > 0)
    {
      display_order(n, q)
      # 10. Show trade confirmations and error messages.
      ###  trade() should come from market panel.
      result <- trade("player", n, q, "sell")
      print(result)
    }
    else
    {
      print("Invalid stock or quantity.")
    }
  }
  else
  {
    print("Invalid choice.")
  }
}
