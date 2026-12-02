
# create 15 news events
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


# Remember the previous news
last_news_id <- 0
used_news_ids <- integer(0)

# Store published news
news_history <- data.frame(
  headline = character(),
  timestamp = character()
)

random_news <- function(show_viewer = TRUE, phase = "middle") {
  
  # Select unpublished news
  available_news <- setdiff(
    seq_len(nrow(news_events)),
    used_news_ids
  )
  
  # Prevent conflicting monetary policy news
  if (11L %in% used_news_ids) {
    available_news <- setdiff(available_news, 12L)
  }
  
  if (12L %in% used_news_ids) {
    available_news <- setdiff(available_news, 11L)
  }
  
  # Avoid releasing news about the same target too frequently
  recent_ids <- tail(used_news_ids, 2)
  
  recent_targets <- news_events$target[recent_ids]
  
  available_news <- available_news[
    !(news_events$target[available_news] %in% recent_targets)
  ]
  
  # Stop when all news events have been published
  if (length(available_news) == 0) {
    return(NULL)
  }
  
  # Start the game with positive company news
  if (length(used_news_ids) == 0) {
    preferred_news <- available_news[
      news_events$price_change[available_news] > 0 &
        news_events$target[available_news] != "Overall Market"
    ]
    
    if (length(preferred_news) > 0) {
      available_news <- preferred_news
    }
  }
  
  # Balance positive and negative news
  if (length(used_news_ids) >= 2) {
    
    recent_ids <- tail(used_news_ids, 2)
    
    recent_changes <- news_events$price_change[recent_ids]
    
    if (all(recent_changes > 0)) {
      
      preferred_news <- available_news[
        news_events$price_change[available_news] < 0
      ]
      
      if (length(preferred_news) > 0) {
        available_news <- preferred_news
      }
      
    } else if (all(recent_changes < 0)) {
      
      preferred_news <- available_news[
        news_events$price_change[available_news] > 0
      ]
      
      if (length(preferred_news) > 0) {
        available_news <- preferred_news
      }
    }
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
  return(invisible(news))
}


