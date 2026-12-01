# Achievements panel

# Responsible : Jiayi Teng


# Table of achievements at the beginning
df_achievements <- data.frame(
  name_1 = c("first_win","ten_wins","beat_bots"),
  
  name = c("First Win","Ten Wins","Beat the Bots"),
  
  unlocked = rep(FALSE, 3)
)

# The number of wins
win_sales <- player$profitable_sells

# First Win
if (win_sales >= 1){
  df_achievements$unlocked[df_achievements$name_1 == "first_win"] <- TRUE
}

# Ten Wins
if (win_sales >= 10){
  df_achievements$unlocked[df_achievements$name_1 == "ten_wins"] <- TRUE
}


# Beat the Bots

# Get the current stock prices
prices <- setNames(stocks$current_price, stocks$ticker)

# Get the player's value
player_value <- player$money + sum(player$amount * prices)

random_holdings <- bots$accounts$random$holdings
news_holdings <- bots$accounts$news$holdings

# Get the total value of random bot
random_value <- bots$accounts$random$cash + 
  sum(random_holdings * prices[names(random_holdings)])

# Get the total value of news bot
news_value <- bots$accounts$news$cash + 
  sum(news_holdings * prices[names(news_holdings)])

# When the player's total value is higher than bots
if (player_value > random_value & player_value > news_value) {
  df_achievements$unlocked[df_achievements$name_1 == "beat_bots"] <- TRUE
}

# panel
cat("$$$$$$$$$$$$$$$$------  Achievements Panel  ------$$$$$$$$$$$$$$$$\n")

# First Win
if (df_achievements$unlocked[1] == TRUE){
  cat("*Unlocked*   First Win\n")
} else {
  cat("*Locked*   First Win\n")}

# Ten Wins
if (df_achievements$unlocked[2]== TRUE){
  cat("*Unlocked*   Ten Wins\n")
} else {
  cat("*Locked*   Ten Wins\n")}


# Beat the Bots
if (df_achievements$unlocked[3]== TRUE){
  cat("*Unlocked*   Beat the Bots\n")
} else {
  cat("*Locked*   Beat the Bots\n")}























