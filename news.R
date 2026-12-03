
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
  
  target = c(
    rep(c("NVCT", "HSBK", "EMGD", "CBPH", "ORLD"), each = 2),
    rep("Overall Market", 5)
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

used_news_ids <- integer(0)

news_history <- data.frame(
  headline = character(),
  timestamp = character()
)

random_news <- function(show_viewer = TRUE, phase = "middle") {
  
  available <- setdiff(news_events$id, used_news_ids)
  
  if (11L %in% used_news_ids) {
    available <- setdiff(available, 12L)
  } else if (12L %in% used_news_ids) {
    available <- setdiff(available, 11L)
  }
  
  recent <- tail(used_news_ids, 2)
  
  available <- available[!news_events$target[available] %in% news_events$target[recent]]
  
  if (length(available) == 0) {
    return(NULL)
  }
  
  if (length(used_news_ids) == 0) 
    {
    
    available <- available[news_events$price_change[available] > 0 & news_events$target[available] != "Overall Market"]
    
  } else if (length(recent) == 2) {
    
    changes <- news_events$price_change[recent]
    preferred <- integer(0)
    
    if (all(changes > 0)) {
      preferred <- available[news_events$price_change[available] < 0]
    } else if (all(changes < 0)) {
      preferred <- available[news_events$price_change[available] > 0]
    }
    
    if (length(preferred) > 0) {
      available <- preferred
    }
  }
  
  news_id <- available[sample.int(length(available), 1L)]
  news <- news_events[news_id, ]
  
  used_news_ids <<- c(used_news_ids, news_id)
  
  news_history[nrow(news_history) + 1L, ] <<- list(
    news$topics,
    as.character(Sys.time())
  )
  
  invisible(news)
}


