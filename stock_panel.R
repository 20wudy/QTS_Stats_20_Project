# ==========================================
# QTS - Stock Price Panel
# Responsible: Sijiu Xie
# ==========================================

# Tasks:
# 1. Stock names and tickers
# 2. Current stock prices
# 3. Percentage changes
# 4. Price history
# 5. Recent news
# 6. Remaining game time
# 7. Green/red price indicators


update_panel <- function(stocks, price_history,
                         news_history, remaining_time, time_unit = "seconds") {
  
  # 1. Calculate percentage changes.
  change <- (
    stocks$current_price / stocks$start_price - 1
  ) * 100
  
  
  # 2. Choose colors.
  # Green = up, red = down, black = no change.
  colors <- ifelse(
    change > 0, "green4",
    ifelse(change < 0, "red", "black")
  )
  
  
  # 3. Create the stock information panel.
  
  # Save the current plot settings.
  old_par <- par(no.readonly = TRUE)
  
  # Restore the settings when the function finishes.
  on.exit(par(old_par))
  
  # Put two plots side by side.
  par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  
  plot.new()
  
  text(
    0.02, 0.96,
    "STOCK PRICE PANEL",
    adj = 0,
    cex = 1
  )
  
  text(
    0.02, 0.86,
    paste("Remaining:", remaining_time, time_unit),
    adj = 0
  )
  
  
  # 4. Display stock names, prices and changes.
  for (i in seq_len(nrow(stocks))) {
    
    stock_line <- paste0(
      stocks$name[i], " (", stocks$ticker[i], "): $",
      round(stocks$current_price[i], 2), "  ",
      round(change[i], 2), "%"
    )
    
    text(
      0.02,
      0.76 - (i - 1) * 0.065,
      stock_line,
      adj = 0,
      col = colors[i],
      cex = 0.8
    )
  }
  
  
  # 5. Display recent news.
  text(
    0.02, 0.45,
    "RECENT NEWS",
    adj = 0,
    cex = 1.1
  )
  
  recent <- tail(news_history, 3)
  
  if (nrow(recent) == 0) {
    
    text(
      0.02, 0.36,
      "No news yet.",
      adj = 0
    )
    
  } else {
    
    for (i in seq_len(nrow(recent))) {
      
      headline <- paste(
        recent$timestamp[i],
        recent$headline[i]
      )
      
      text(
        0.02,
        0.36 - (i - 1) * 0.10,
        paste(strwrap(headline, width = 32), collapse = "\n"),
        adj = c(0, 1),
        cex = 0.65
      )
    }
  }
  
  
  # 6. Display a stock price history chart.
  if (nrow(price_history) == 0) {
    
    plot.new()
    title("Stock Price History")
    text(0.5, 0.5, "No price history yet.")
    
  } else {
    
    tickers <- unique(price_history$ticker)
    
    # Colors distinguish different stocks.
    line_colors <- rainbow(length(tickers))
    
    plot(
      range(price_history$time),
      range(price_history$price),
      type = "n",
      xlab = if (time_unit == "turns") "Turn" else "Time (seconds)",
      ylab = "Price (USD)",
      main = "Stock Price History"
    )
    
    for (i in seq_along(tickers)) {
      
      stock_history <- price_history[
        price_history$ticker == tickers[i],
      ]
      
      stock_history <- stock_history[
        order(stock_history$time),
      ]
      
      lines(
        stock_history$time,
        stock_history$price,
        type = "o",
        col = line_colors[i]
      )
    }
    
    legend(
      "topleft",
      legend = tickers,
      col = line_colors,
      lty = 1,
      cex = 0.8
    )
  }
}


# After the game updates its data, call:
# update_panel(stocks, price_history, news_history, remaining_time)
