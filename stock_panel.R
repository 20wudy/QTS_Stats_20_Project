
# ==========================================
# QTS - Stock Price Panel
# Responsible: Sijiu Xie
# ==========================================

update_panel <- function(stocks, price_history,
                         news_history, remaining_time,
                         time_unit = "seconds") {
  
  # 1. Calculate percentage changes
  
  change <- (stocks$current_price /
               stocks$start_price - 1) * 100
  
  
  # 2. Dashboard colors
  
  bg_color <- "#F4F6F9"
  card_color <- "#FFFFFF"
  border_color <- "#DEE4EC"
  text_color <- "#172B45"
  muted_color <- "#64748B"
  green_color <- "#16865E"
  red_color <- "#D14B57"
  gold_color <- "#C88D28"
  
  change_colors <- ifelse(
    change > 0, green_color,
    ifelse(change < 0, red_color, muted_color)
  )
  
  line_colors <- setNames(
    rep(c("#16865E", "#8B6AC7", "#3478C7",
          "#D14B57", "#C88D28"),
        length.out = nrow(stocks)),
    stocks$ticker
  )
  
  
  # 3. Set up the dashboard
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 1),
    mar = c(0, 0, 0, 0),
    oma = c(0, 0, 0, 0),
    bg = bg_color,
    xaxs = "i",
    yaxs = "i",
    family = "sans"
  )
  
  plot.new()
  
  plot.window(
    xlim = c(0, 100),
    ylim = c(0, 100)
  )
  
  rect(
    0, 0, 100, 100,
    col = bg_color,
    border = NA
  )
  
  # Adjust font size to the plot window
  
  font_scale <- min(
    1,
    par("pin")[1] / 8,
    par("pin")[2] / 6
  )
  
  
  # 4. Remaining time or turns
  
  rect(
    75, 89, 97, 97,
    col = card_color,
    border = border_color
  )
  
  if (time_unit == "turns") {
    
    remaining_label <- "TURNS REMAINING"
    time_label <- as.character(remaining_time)
    x_label <- "Turn"
    
  } else {
    
    remaining_label <- "TIME REMAINING"
    
    time_left <- max(0, ceiling(remaining_time))
    
    time_label <- sprintf(
      "%02d:%02d",
      as.integer(time_left %/% 60),
      as.integer(time_left %% 60)
    )
    
    x_label <- "Time (seconds)"
  }
  
  text(
    86, 95,
    remaining_label,
    col = muted_color,
    cex = 0.85 * font_scale
  )
  
  text(
    86, 91.5,
    time_label,
    col = gold_color,
    font = 2,
    cex = 1.7 * font_scale
  )
  
  segments(
    3, 87, 97, 87,
    col = border_color
  )
  
  
  # 5. Stock price cards
  
  n <- nrow(stocks)
  gap <- 1.5
  
  card_width <- (94 - (n - 1) * gap) / n
  
  for (i in seq_len(n)) {
    
    left <- 3 + (i - 1) * (card_width + gap)
    right <- left + card_width
    
    rect(
      left, 68, right, 84,
      col = card_color,
      border = border_color
    )
    
    # Stock ticker
    
    text(
      left + 1.5, 80.8,
      stocks$ticker[i],
      adj = 0,
      col = muted_color,
      font = 2,
      cex = 1.1 * font_scale
    )
    
    # Current stock price
    
    text(
      left + 1.5, 76,
      sprintf("$%.2f", stocks$current_price[i]),
      adj = 0,
      col = text_color,
      font = 2,
      cex = 1.45 * font_scale
    )
    
    # Percentage change
    
    text(
      left + 1.5, 71,
      sprintf("%+.2f%%", change[i]),
      adj = 0,
      col = change_colors[i],
      cex = 1.1 * font_scale
    )
  }
  
  
  # 6. Market performance chart
  
  rect(
    3, 27, 97, 65,
    col = card_color,
    border = border_color
  )
  
  text(
    6, 62,
    "MARKET PERFORMANCE",
    adj = 0,
    col = text_color,
    font = 2,
    cex = 1.3 * font_scale
  )
  
  text(
    94, 62,
    "Stock price (USD)",
    adj = 1,
    col = muted_color,
    cex = 0.9 * font_scale
  )
  
  # Chart boundaries
  
  chart_left <- 12
  chart_right <- 93
  chart_bottom <- 36
  chart_top <- 57
  
  if (nrow(price_history) > 0) {
    
    # Calculate price range
    
    price_min <- min(price_history$price)
    price_max <- max(price_history$price)
    
    # Avoid a zero price range
    
    if (price_min == price_max) {
      price_min <- price_min - 1
      price_max <- price_max + 1
    }
    
    price_ticks <- pretty(
      c(price_min, price_max),
      n = 5
    )
    
    y_min <- min(price_ticks)
    y_max <- max(price_ticks)
    
    # Calculate time or turn range
    
    time_min <- 0
    time_max <- max(1, price_history$time)
    
    # Convert time into chart coordinates
    
    scale_x <- function(x) {
      chart_left +
        (x - time_min) /
        (time_max - time_min) *
        (chart_right - chart_left)
    }
    
    # Convert prices into chart coordinates
    
    scale_y <- function(y) {
      chart_bottom +
        (y - y_min) /
        (y_max - y_min) *
        (chart_top - chart_bottom)
    }
    
    # Horizontal grid lines and price labels
    
    for (p in price_ticks) {
      
      y <- scale_y(p)
      
      segments(
        chart_left, y,
        chart_right, y,
        col = border_color,
        lty = 2
      )
      
      text(
        chart_left - 1.5, y,
        paste0("$", format(p, trim = TRUE)),
        adj = 1,
        col = muted_color,
        cex = 0.8 * font_scale
      )
    }
    
    # Horizontal axis
    
    time_ticks <- pretty(
      c(time_min, time_max),
      n = 5
    )
    
    time_ticks <- time_ticks[
      time_ticks >= time_min &
        time_ticks <= time_max
    ]
    
    # Only display whole seconds or turns
    
    time_ticks <- time_ticks[
      time_ticks == floor(time_ticks)
    ]
    
    for (t in time_ticks) {
      
      text(
        scale_x(t), chart_bottom - 2,
        t,
        col = muted_color,
        cex = 0.8 * font_scale
      )
    }
    
    text(
      52.5, 31.5,
      x_label,
      col = muted_color,
      cex = 0.8 * font_scale
    )
    
    # Draw stock price history
    
    for (tk in stocks$ticker) {
      
      history <- price_history[
        price_history$ticker == tk, ]
      
      history <- history[
        order(history$time), ]
      
      if (nrow(history) > 0) {
        
        lines(
          scale_x(history$time),
          scale_y(history$price),
          col = line_colors[tk],
          lwd = 2
        )
        
        # Highlight the latest stock price
        
        points(
          scale_x(tail(history$time, 1)),
          scale_y(tail(history$price, 1)),
          pch = 16,
          col = line_colors[tk],
          cex = 0.75 * font_scale
        )
      }
    }
    
  } else {
    
    text(
      50, 47,
      "No price history yet.",
      col = muted_color,
      cex = font_scale
    )
  }
  
  
  # 7. Stock legend
  
  legend_positions <- seq(
    17, 83,
    length.out = n
  )
  
  for (i in seq_len(n)) {
    
    points(
      legend_positions[i] - 3, 29,
      pch = 16,
      col = line_colors[i],
      cex = font_scale
    )
    
    text(
      legend_positions[i], 29,
      stocks$ticker[i],
      adj = 0,
      col = muted_color,
      cex = 0.85 * font_scale
    )
  }
  
  
  # 8. Latest market news
  
  rect(
    3, 3, 97, 24,
    col = card_color,
    border = border_color
  )
  
  text(
    6, 21,
    "LATEST MARKET NEWS",
    adj = 0,
    col = text_color,
    font = 2,
    cex = 1.2 * font_scale
  )
  
  # Select the three most recent news events
  
  recent <- tail(news_history, 3)
  
  # Display newest news first
  
  if (nrow(recent) > 0) {
    
    recent <- recent[
      rev(seq_len(nrow(recent))), ,
      drop = FALSE
    ]
  }
  
  if (nrow(recent) == 0) {
    
    text(
      6, 12,
      "No news yet.",
      adj = 0,
      col = muted_color,
      cex = font_scale
    )
    
  } else {
    
    for (i in seq_len(nrow(recent))) {
      
      y <- 16 - (i - 1) * 5.5
      
      headline <- recent$headline[i]
      
      # Adjust headline size to fit the panel
      
      headline_cex <- 0.9 * font_scale
      
      headline_width <- strwidth(
        headline,
        cex = headline_cex
      )
      
      if (headline_width > 83) {
        
        headline_cex <- headline_cex *
          83 / headline_width
      }
      
      # News bullet
      
      points(
        6, y,
        pch = 16,
        col = gold_color,
        cex = 0.8 * font_scale
      )
      
      # News headline
      
      text(
        9, y,
        headline,
        adj = 0,
        col = text_color,
        cex = headline_cex
      )
      
      # Separator between news events
      
      if (i < nrow(recent)) {
        
        segments(
          6, y - 2.75,
          94, y - 2.75,
          col = border_color
        )
      }
    }
  }
}

# After the game updates its data, call:
# update_panel(stocks, price_history, news_history, remaining_time)
