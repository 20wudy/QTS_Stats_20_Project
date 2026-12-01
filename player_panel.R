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

#install.packages("shiny")
library(shiny)

cash <- 1000

### depend on Stock market simulator
stocks <- c("1", "2", "3", "4", "5")
prices <- c(1, 2, 3, 4, 5)

### depend on bot balances
bot1 <- 1000
bot2 <- 1000



ui <- fluidPage(
  # 1. Available cash and portfolio value.
  h1("Player Panel"),
  h3("My account"),
  textOutput("cash"),
  textOutput("portfolio"),
  
  # 2. Overall returns
  textOutput("returns"),
  
  # 3. stock holdings and average purchase costs.
  h3("My holdings"),
  tableOutput("holdings"),
  
  # 4. Unrealized profit and loss.
  textOutput("profit"),
  
  # 5. Recent transactions.
  h3("Recent transactions"),
  tableOutput("trades"),
  
  # 6. Player and bot rankings.
  h3("Rankings"),
  tableOutput("rankings"),
  
  # 7. Stock selection and quantity inputs.
  h3("Buy and sell stocks"),
  selectInput("stock", "Choose a stock: ", stocks),
  numericInput("quantity", "Quantity: ", 1, min=1, step=1),
  
  # 8. Estimated order values.
  textOutput("order"),
  
  # 9. Buy and Sell buttons.
  actionButton("buy", "Buy"),
  actionButton("sell", "Sell"),
  
  # 10. Trade confirmations and error messages.
  textOutput("message")
)



server <- function(input, output, session)
{
  money <- reactiveVal(cash)
  cost <- reactiveVal(rep(0,5))
  amount <- reactiveVal(rep(0,5))
  msg <- reactiveVal("")
  trades<- reactiveVal(data.frame(
    Action=character(),
    Stock=character(),
    Quantity=numeric(),
    Price=numeric(),
    Total=numeric()
  ))
  
  # 1. Display available cash and portfolio value.
  output$cash<-renderText
  ({
    paste("Cash: $", money())
  })
  
  output$portfolio<-renderText
  ({
    total <- sum(amount()*prices)
    total<-total+money()
    paste("Portfolio value: $", total)
  })
  
  # 2. Calculate overall returns.
  output$returns <- renderText
  ({
    total<-sum(amount()*prices)
    total<-total+money()
    percent <- (total - cash) / cash*100
    paste("Return: ", round(percent,2), "%")
  })
  
  # 3. Display stock holdings and average purchase costs.
  output$holdings<-renderTable
  ({
    data <- data.frame(Stock = stocks, Quantity = amount(), AveCost = cost())
    data <- data[data$Quantity > 0, ]
    data
  })
  
  # 4. Calculate unrealized profit and loss.
  output$profit<-renderText
  ({
    profit<-sum((prices-cost())*amount())
    paste("Profit and Loss: $", round(profit,2))
  })
  
  # 5. Display recent transactions.
  output$trades<-renderTable
  ({
    tail(trades(), 5)
  })
  
  # 6. Display player and bot rankings.
  output$rankings<-renderTable
  ({
    my_value <- sum(amount()*prices) + money()
    
    ranking <- data.frame(Players=c("me", "bot1", "bot2"), 
                          Values = c(my_value, bot1, bot2))
    ranking <- ranking[order(-ranking$Values), ]
    ranking
  })
  
  # 8. Display estimated order values.
  output$order<-renderText
  ({
    n <- match(input$stock, stocks)
    total <- prices[n]*input$quantity
    if(input$quantity <= 0)
    {
      paste("Enter a valid quantity.")
    }
    else
    {
      paste("Order value: $", total)
    }
  })
  
  # 9. Add Buy and Sell buttons.
  observeEvent(input$buy,{
    n <- match(input$stock, stocks)
    q <- input$quantity
    total <- prices[n] * q
    
    if(q <= 0 || q!=floor(q))
    {
      msg("Enter a valid quantity.")
    }
    else if (total > money())
    {
      msg("Not enough cash.")
    }
    else
    {
      money(money()-total)
      old_amount <- amount()
      old_cost <- cost()
      
      old_cost[n] <- (old_cost[n] * old_amount[n] + prices[n] * q) / 
        (old_amount[n] + q)
      old_amount[n] <- old_amount[n]+q
      
      amount(old_amount)
      cost(old_cost)
      
      new_trade <- data.frame(
        Action="Buy",
        Stock=stocks[n],
        Quantity=q,
        Price=prices[n],
        Total=total
      )
      
      trades(rbind(trades(), new_trade))
      
      msg("Buy successful.")
    }
  })
  
  observeEvent(input$sell,{
    n <- match(input$stock, stocks)
    q <- input$quantity
    total <- prices[n] * q
    
    if(q <= 0 || q!=floor(q))
    {
      msg("Enter a valid quantity.")
    }
    else if (q > amount()[n])
    {
      msg("Not enough shares")
    }
    else
    {
      money(money()+total)
      old_amount <- amount()
      old_amount[n] <- old_amount[n]-q
      amount(old_amount)
      
      if(old_amount[n] == 0)
      {
        old_cost<-cost()
        old_cost[n] <- 0
        cost(old_cost)
      }
      
      new_trade <- data.frame(
        Action="Sell",
        Stock=stocks[n],
        Quantity=q,
        Price=prices[n],
        Total=total
      )
      
      trades(rbind(trades(), new_trade))
      
      msg("Sell successful.")
    }
  })
  
  # 10. Show trade confirmations and error messages.
  output$message <- renderText
  ({
    msg()
  })
}

shinyApp(ui = ui, server = server)
