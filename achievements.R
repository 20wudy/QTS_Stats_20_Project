# Achievements panel

# Responsible : Jiayi Teng


display_achievements <- function(market) {
  # Table of achievements at the beginning
  df_achievements <- data.frame(
    name_1 = c("first_win","ten_wins","three_sectors","beat_bots"),
    
    name = c("First Win","Ten Wins","Three Sectors","Beat the Bots"),
    
    unlocked = rep(FALSE, 4)
  )
  
  # The number of wins
  win_sales <- sum(
    market$trades$player == "Player"&
      market$trades$side == "sell"&
      market$trades$profit > 0, na.rm = TRUE
  )
  
  # First Win
  if (win_sales >= 1){
    df_achievements$unlocked[df_achievements$name_1 == "first_win"] <- TRUE
  }
  
  # Ten Wins
  if (win_sales >= 10){
    df_achievements$unlocked[df_achievements$name_1 == "ten_wins"] <- TRUE
  }
  
  # Three sectors
  trade_stocks <- market$trades$ticker[market$trades$player == "Player"]
  
  # Number of different stocks
  stock_number <- length(unique(trade_stocks))
  
  if (stock_number >= 3) {
    df_achievements$unlocked[df_achievements$name_1 == "three_sectors"] <- TRUE
  }
  
  # Beat the Bots
  
  if (market$active == FALSE) {
    
    # Get the final rankings
    rankings <- market$rankings
    
    # Player's total value
    player_value <- rankings$total_assets[rankings$player == "Player"]
    # Bots' total value
    bot_values <- rankings$total_assets[rankings$player != "Player"]
    
    if (player_value > max(bot_values)) {
      df_achievements$unlocked[df_achievements$name_1 == "beat_bots"] <- TRUE
    }
    
    
  }
  
  # panel
  cat("$$$$$$$$$$$$$$$$------  Achievements Panel  ------$$$$$$$$$$$$$$$$\n")
  
  # First win
  if (df_achievements$unlocked[1] == TRUE){
    cat("*Unlocked*   First Win\n")
  } else {
    cat("*Locked*   First Win\n")}
  
  # Ten wins
  if (df_achievements$unlocked[2]== TRUE){
    cat("*Unlocked*  Ten Wins\n")
  } else {
    cat("*Locked*   Ten Wins\n")}
  
  
  # Three sectors
  if (df_achievements$unlocked[3] == TRUE){
    cat("*Unlocked*  Three Sectors\n")
  } else {
    cat("*Locked*  Three Sectors\n")
  }
  
  # Beat the bots
  if (df_achievements$unlocked[4]== TRUE){
    cat("*Unlocked*  Beat the Bots\n")
  } else {
    cat("*Locked*   Beat the Bots\n")}

}
