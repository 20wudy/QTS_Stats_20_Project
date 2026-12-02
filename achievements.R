# Achievements panel

# Responsible : Jiayi Teng


display_achievements <- function(market) {
  wins_goal <- 3L
  sector_goal <- 3L
  
  # Table of achievements at the beginning
  df_achievements <- data.frame(
    name_1 = c("first_win","triple_win","three_sectors","beat_bots"),
    
    name = c("First Win","Triple Win","Three Sectors","Beat the Bots"),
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
  
  # Triple Win
  if (win_sales >= wins_goal){
    df_achievements$unlocked[df_achievements$name_1 == "triple_win"] <- TRUE
  }
  
  
  # Three sectors
  trade_stocks <- market$trades$ticker[market$trades$player == "Player"]
  
  # Count different sectors represented by the player's trades.
  traded_sectors <- market$stocks$sector[market$stocks$ticker %in% trade_stocks]
  sector_count <- length(unique(traded_sectors))
  
  if (sector_count >= sector_goal) {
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
  
  cat(sprintf("Profitable sells: %d / %d\n", win_sales, wins_goal))
  cat(sprintf("Sectors traded: %d / %d\n", sector_count, sector_goal))
  
  # First win
  if (df_achievements$unlocked[1] == TRUE){
    cat("*Unlocked*   First Win\n")
  } else {
    cat("*Locked*   First Win\n")}
  
  # Triple Win
  if (df_achievements$unlocked[2] == TRUE){
    cat("*Unlocked*  Triple Win\n")
  } else {
    cat("*Locked*   Triple Win\n")
  }
  
  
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
