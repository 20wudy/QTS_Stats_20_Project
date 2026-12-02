# ==========================================
# QTS - News System
# Responsible: Siying Qiu
# ==========================================

# Tasks:
# 1. Create around 15 predefined news events.
# 2. Randomly release news at different intervals.
# 3. Record published headlines and timestamps.
# 4. Prevent the same headline from appearing twice in a row.
# 5. Connect news events to stock price changes.

# library(htmltools)

# 1. CREATE 15 NEWS EVENTS
news_events <- data.frame(
  id = 1:15,
  
  topics = c(
    "NovaCircuit Announces Breakthrough in AI Chip Technology",
    "NovaCircuit Faces Major Chip Production Delays",
    "HarborStone Bank Reports Record Quarterly Profits",
    "HarborStone Bank Faces Liquidity Crisis",
    "EmberGrid Energy Secures Major Energy Contract",
    "EmberGrid Energy Suffers Major Supply Disruptions",
    "ClearBloom Pharma Announces Successful Drug Trials",
    "ClearBloom Pharma Fails to Obtain Drug Approval",
    "OrbitLedger Reports Surge in Crypto Trading Volume",
    "OrbitLedger Suffers Major Security Breach",
    "Central Bank Raises Interest Rates",
    "Central Bank Cuts Interest Rates",
    "Inflation Exceeds Market Expectations",
    "Global Economic Growth Exceeds Expectations",
    "Global Recession Fears Trigger Market Sell-Off"
  ),
  
  time = rep("SIMULATED NEWS", 15),
  
  target = c(
    "NVCT",
    "NVCT",
    "HSBK",
    "HSBK",
    "EMGD",
    "EMGD",
    "CBPH",
    "CBPH",
    "ORLD",
    "ORLD",
    "Overall Market",
    "Overall Market",
    "Overall Market",
    "Overall Market",
    "Overall Market"
  ),
  
  price_change = c(
    0.12, -0.08,
    0.10, -0.10,
    0.08, -0.06,
    0.12, -0.10,
    0.12, -0.12,
    -0.03,  0.05,
    -0.04,  0.08,
    -0.06
  )
)


# 2. INITIAL SETTINGS

# Remember the previous news
last_news_id <- 0
used_news_ids <- integer(0)

# Store published news
news_history <- data.frame(
  headline = character(),
  timestamp = character()
)

# 3. RANDOM NEWS FUNCTION
random_news <- function(show_viewer = TRUE) {
  
  # Select news that has not been published
  available_news <- setdiff(
    seq_len(nrow(news_events)),
    used_news_ids
  )
  
  # Reset the pool when all news events have been used
  if (length(available_news) == 0) {
    used_news_ids <<- integer(0)
    
    available_news <- setdiff(
      seq_len(nrow(news_events)),
      last_news_id
    )
  }
  
  # Randomly select an available news event
  news_id <- available_news[
    sample.int(length(available_news), 1)
  ]
  
  # Record the selected news ID
  used_news_ids <<- c(used_news_ids, news_id)
  
  
  # Get selected news
  news <- news_events[news_id, ]
  
  # Remember the news ID
  last_news_id <<- news_id
  
  # Record headline and publication time
  news_history[nrow(news_history) + 1, ] <<- list(
    news$topics,
    as.character(Sys.time())
  )
  
  
  # 4. HTML NEWS DISPLAY
  if (!show_viewer ||
      !requireNamespace("htmltools", quietly = TRUE) ||
      !requireNamespace("rstudioapi", quietly = TRUE) ||
      !rstudioapi::isAvailable()) {
    return(invisible(news))
  }
  tags <- htmltools::tags
  
  color <- if (news$price_change > 0) {
    "green"
  } else {
    "red"
  }
  
  news_page <- tags$div(
    
    style = "font-family: Arial; padding: 20px;",
    
    tags$h1(
      style = "font-size: 30px;",
      "BREAKING NEWS"
    ),
    
    tags$h2(
      style = "font-size: 24px;",
      news$topics
    ),
    
    tags$p(
      style = "color: gray; font-size: 14px;",
      news$time
    ),
    
    tags$p(
      style = "font-size: 17px; line-height: 1.6;",
      news$contents
    ),
    
    tags$hr(),
    
    tags$p(
      paste("Affected Stock:", news$target)
    ),
    
    tags$p(
      style = paste0(
        "color:", color, "; font-size: 22px;"
      ),
      paste0(
        "Price Change: ",
        sprintf("%+.0f", news$price_change * 100),
        "%"
      )
    )
  )
  
  # Open news in RStudio Viewer
  html_file <- tempfile(fileext = ".html")
  htmltools::save_html(news_page, html_file)
  rstudioapi::viewer(html_file)
  
  return(invisible(news))
}


# 5. RANDOM NEWS RELEASE

release_news <- function() {
  
  for (i in 1:5) {
    
    # Random waiting time (3-10 seconds)
    wait_time <- sample(3:10, 1)
    
    Sys.sleep(wait_time)
    
    # Publish news
    random_news()
  }
}


# 6. STOCK PRICE TEST

test_stock_impact <- function() {
  
  stock_price <- 100
  
  # Generate a news event
  current_news <- random_news()
  
  # Apply simulated price change
  new_price <- stock_price *
    (1 + current_news$price_change)
  
  cat("Target:", current_news$target, "\n")
  cat("Original Price:", stock_price, "\n")
  cat("New Price:", round(new_price, 2), "\n")
}


# 7. TESTING (RUN MANUALLY)

# Generate one news event
# random_news()

# Release 5 news events at random intervals
# release_news()

# View news history
# print(news_history)

# Test stock price impact
# test_stock_impact()

