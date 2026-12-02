# QTS_Stats_20_Project

QTS is an R console game built by (Group member names). You start with $1,000 and trade five fictional stocks against the Random Bot and the News Bot. The goal is to finish with the highest total assets, calculated as your cash plus the current value of your shares.

## Run the game

Keep all seven `.R` files in one folder. Open `main.R` in RStudio and select **Session → Set Working Directory → To Source File Location**. Then run these commands in the Console:

```r
source("main.R")
run_game()
```

The default game runs for **30 turns** and uses base R.

## How to play

- Choose **8** to buy or **9** to sell. Enter the stock’s row number and a whole number of shares.
- A completed trade advances one turn. Choose **13** to wait one turn.
- Choose **7** for rankings, **11** for the price chart and recent news, or **12** for achievements. Viewing these panels does not use a turn.
- Prices can change each turn. News affects the overall market or specific stocks, and bots check for trades every five turns.
- The game shows final rankings and achievements when the round ends. Choose **10** to finish early.

## Timed mode

For a three-minute round, run:

```r
run_game(mode = "timed", duration = 180)
```

In timed mode, the market catches up when you submit an input. Press **Enter** at the main menu to refresh prices, or choose **11** to redraw the chart.

## Project files

| File | Purpose |
|---|---|
| `main.R` | Starts the game and coordinates turns, news, bots, and price history. |
| `market.R` | Updates prices, processes orders, tracks accounts, and calculates rankings. |
| `bots.R` | Defines the Random Bot and News Bot trading strategies. |
| `news.R` | Selects headlines and records published news. |
| `player_panel.R` | Displays the console menu and handles player input. |
| `stock_panel.R` | Plots stock price history and displays recent headlines. |
| `achievements.R` | Tracks profitable sales, sectors traded, and whether the player beat both bots. |
