
# Jiayi Teng

df_achievements <- data.frame(
  name_1 = c("first_win","ten_wins","three_sectors","beat_bots"),
  
  name = c("First Win","Ten Wins","Three Sectors","Beat the Bots"),
  
  unlocked = rep(FALSE, 4)
)

win_sales <- 10
# First Win
if (win_sales >= 1){
  df_achievements$unlocked[df_achievements$name_1 == "first_win"] <- TRUE
}

# Ten Wins
if (win_sales >= 10){
  df_achievements$unlocked[df_achievements$name_1 == "ten_wins"] <- TRUE
}

# player's stock
player_stock <- data.frame(
  sector = c("a","b","c")
)

sector_number <- length(unique(player_stock$sector))

# Three Sectors
if(sector_number >= 3){
  df_achievements$unlocked[df_achievements$name_1 == "three_sectors"]<- TRUE
}

# Beat the Bots


random_holdings <- bots$accounts$random$holdings
news_holdings <- bots$accounts$news$holdings

random_value <- bots$accounts$random$cash + 
  sum(random_holdings * prices[names(random_holdings)])

news_value <- bots$accounts$news$cash + 
  sum(news_holdings * prices[names(news_holdings)])

if (player_value > random_value & player_value > news_value) {
  df_achievements$unlocked[df_achievements$name_1 == "beat_bots"] <- TRUE
}

# panel
cat("$$$$$$$$$$$$$$$$------  Achievements Panel  ------$$$$$$$$$$$$$$$$\n")

# First Win
if (df_achievements$unlocked[1] == TRUE){
  cat("*Unlocked*   First Win\n")
} else {cat("*Locked*   First Win\n")}

# Ten Wins
if (df_achievements$unlocked[2]== TRUE){
  cat("*Unlocked*   Ten Wins\n")
} else {cat("*Locked*   Ten Wins\n")}


# Three Sectors
if (df_achievements$unlocked[3]== TRUE){
  cat("*Unlocked*   Three Sectors\n")
} else {cat("*Locked*   Three Sectors\n")}

# Beat the Bots
if (df_achievements$unlocked[4]== TRUE){
  cat("*Unlocked*   Beat the Bots\n")
} else {cat("*Locked*   Beat the Bots\n")}























