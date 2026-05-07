###########################################################################
#				Quantitative strategies on High Frequency Data
#					          2024/2025
#				        Author: Sana Ahmed 
#		University of Warsaw, Faculty of Economic Sciences
###########################################################################
# 8. Evaluating performance of the strategy
###########################################################################

# Installing packages & loading libraries

library(quantmod)
library(xts)
install.packages("dplyr")
library(dplyr) 
install.packages("tseries") 
install.packages("PerformanceAnalytics")
library(tseries)
library(PerformanceAnalytics)
install.packages("chron") 
library(chron) 
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tibble")
install.packages("lubridate")
install.packages("scales")


setwd("...")

# importing data prepared on last sections
load("US.data2_after_sec07.RData")

# checking the structure of the data.frame
head(US.data2)
tail(US.data2)

#Information on strategies 
## mom = Momentum Strategy
## mr = mean reverting strategy 

# and position, gross pnl, ntrans and net pnl
# for three different entry techniques
# and two strategies (mom and mr) for each


# none of the tested strategies is profitable in net terms
# but the mean-reverting ones were doing better in case of MAs
# while the trend following one was better with volatility breakout

######################################################################
# Exercise: 8.0 
# Definition of Sterling Ratio
mySterlingRatio <- function(x, scale) {
  annualized_return <- scale * mean(coredata(x), na.rm = TRUE)
  max_dd <- maxdrawdown(cumsum(x))$maxdrawdown
  sterling_ratio <- annualized_return / max_dd
  return(sterling_ratio)
}

# Definition of Sortino Ratio
mySortinoRatio <- function(x, scale, threshold = 0) {
  annualized_return <- scale * mean(coredata(x), na.rm = TRUE)
  downside_deviation <- sqrt(mean(pmin(x - threshold, 0)^2, na.rm = TRUE)) * sqrt(scale)
  sortino_ratio <- annualized_return / downside_deviation
  return(sortino_ratio)
}

# Definition of Upside Potential Ratio
myUpsidePotentialRatio <- function(x, threshold = 0) {
  upside_potential <- mean(pmax(x - threshold, 0), na.rm = TRUE)
  downside_risk <- sqrt(mean(pmin(x - threshold, 0)^2, na.rm = TRUE))
  upr <- upside_potential / downside_risk
  return(upr)
}

# Calmar Ratio 
myCalmarRatio <- function(x, scale) {
  scale * mean(coredata(x), na.rm = TRUE) / 
    maxdrawdown(cumsum(x))$maxdrawdown
}

# Sterling Ratio for all strategies
sterling_ratios <- sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                          function(x) mySterlingRatio(x, scale = 252))
print("Sterling Ratios:")
print(sterling_ratios)

# Sortino Ratio for all strategies
sortino_ratios <- sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                         function(x) mySortinoRatio(x, scale = 252, threshold = 0))
print("Sortino Ratios:")
print(sortino_ratios)

# Upside Potential Ratio for all strategies
upr_ratios <- sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                     function(x) myUpsidePotentialRatio(x, threshold = 0))
print("Upside Potential Ratios:")
print(upr_ratios)

# Calmar Ratio for all strategies
calmar_ratios <- sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                        function(x) myCalmarRatio(x, scale = 252))
print("Calmar Ratios:")
print(calmar_ratios)

# Combining all ratios for easier comparison
all_ratios <- data.frame(Sterling = sterling_ratios, 
                         Sortino = sortino_ratios, 
                         UPR = upr_ratios, 
                         Calmar = calmar_ratios)
print("Combined Ratios:")
print(all_ratios)
#########################################################################
# Exercise: 8.1 
# Extract relevant performance metrics for all strategies
performance_metrics <- data.frame(
  Strategy = colnames(US.data2.daily[, grep("pnl", names(US.data2.daily))]),
  Sharpe = sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                  function(x) mySR(x, scale = 252)),
  Sterling = sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                    function(x) mySterlingRatio(x, scale = 252)),
  Sortino = sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                   function(x) mySortinoRatio(x, scale = 252, threshold = 0)),
  UPR = sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
               function(x) myUpsidePotentialRatio(x, threshold = 0)),
  Calmar = sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
                  function(x) myCalmarRatio(x, scale = 252))
)

# Add ranks for each metric (1 = best)
performance_metrics <- performance_metrics %>%
  mutate(
    Sharpe_Rank = rank(-Sharpe),
    Sterling_Rank = rank(-Sterling),
    Sortino_Rank = rank(-Sortino),
    UPR_Rank = rank(-UPR),
    Calmar_Rank = rank(-Calmar)
  )

# Check rankings consistency
performance_metrics$Total_Rank <- rowSums(performance_metrics[, grep("Rank", names(performance_metrics))])

# Order strategies based on total rank
performance_metrics <- performance_metrics[order(performance_metrics$Total_Rank), ]

# Print results
print("Performance Metrics and Rankings:")
print(performance_metrics)

# Plot rankings comparison
library(ggplot2)

ranking_data <- reshape2::melt(performance_metrics, 
                               id.vars = "Strategy", 
                               measure.vars = grep("Rank", names(performance_metrics)),
                               variable.name = "Metric", 
                               value.name = "Rank")

ggplot(ranking_data, aes(x = Metric, y = Rank, color = Strategy, group = Strategy)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  theme_minimal() +
  labs(title = "Rankings Across Different Metrics", 
       x = "Metric", 
       y = "Rank (Lower is Better)") +
  scale_y_reverse() +
  theme(legend.position = "bottom")
###########################################################################
# Exercise 8.2

colnames(US.data2.daily)

# Select strategy columns with gross pnl
strategy_names <- grep("pnl_gross", colnames(US.data2.daily), value = TRUE)

# Define custom function to plot max drawdown
plotMaxDD <- function(cum_returns, main_title = "Max Drawdown Plot") {
  max_dd_info <- maxdrawdown(cum_returns)
  plot(cum_returns, type = "l", col = "blue", main = main_title,
       ylab = "Cumulative Returns", xlab = "Time")
  abline(h = 0, col = "gray", lty = 2)
  segments(max_dd_info$from, cum_returns[max_dd_info$from],
           max_dd_info$to, cum_returns[max_dd_info$to],
           col = "red", lwd = 2)
  points(c(max_dd_info$from, max_dd_info$to),
         c(cum_returns[max_dd_info$from], cum_returns[max_dd_info$to]),
         col = "red", pch = 19)
  legend("topright", legend = paste("Max Drawdown:", round(max_dd_info$maxdrawdown, 2)),
         col = "red", lty = 1, lwd = 2, bty = "n")
}

# Loop through each strategy to plot max drawdown
par(mfrow = c(1, length(strategy_names))) # Layout for multiple plots
for (strategy in strategy_names) {
  cum_returns <- cumsum(US.data2.daily[[strategy]])
  plotMaxDD(cum_returns, main_title = paste("Max Drawdown for", strategy))
}
###############################################
# Exercises 8.3
# import data prepared during previous weeks
load("US.data2_after_sec07.RData")
head(US.data2)
tail(US.data2)
# Single moving average 
# entry technique - cross of MA and price


# lets remind a cumulative pnl for a mean-reverting strategy

# we set a color of the line to blue
myTheme <- chart_theme()
myTheme$col$line.col <- "darkblue"

chart_Series(cumsum(US.data2$pnl_gross1.mr),
             theme = myTheme,
             name = "Gross and net PnL for One MA entry - mean-reverting") 
add_TA(cumsum(US.data2$pnl_net1.mr), 
       col = "green",
       on = 1)

# lets see what are cumulative costs at the end of the period
sum(US.data2$ntrans1.mr * 1.5)

# calculating annualized SR

# lets create a basic function mySR
# with 2 parameters:

# definition of a new (user) function

mySR <- function(x, # x = series of returns
                 # scale parameter = Nt
                 scale) {
  sqrt(scale) * mean(coredata(x), na.rm = TRUE) / 
    sd(coredata(x), na.rm = TRUE)
  
  } # end of definition

# number of minutes within a day - 
# we assumed no trading in the first and last 10 minutes
# so trading can be done between 9:40 and 15:50

# lets create a numeric object to store it:
(TradingMinsInDay <- (6.5 * 60 - 2 * 10))

# gross SR for the momentum strategy 
# based on one MA

mySR(x = US.data2$pnl_gross1.mr,
     scale = 252 * TradingMinsInDay)

# quite positive

# if you prefer to use a function from tseries package
sharpe(cumsum(coredata(US.data2$pnl_gross1.mr)),
     scale = sqrt(252 * TradingMinsInDay))

# net SR for the same strategy
mySR(US.data2$pnl_net1.mr,
     scale = 252 * TradingMinsInDay)


# Calculating a maximum drawdown for the whole period.
# the function maxdrawdown() has to be applied 
# to CUMULATIVE returns!
# so we need to apply a cumsum() function to create them
# based on the returns for every minute
# (lets check gross as net is downward sloping all the time here)

maxdrawdown(cumsum(US.data2$pnl_gross1.mr))

# the maxdrawdown() function doesn't allow for missing values!

# $maxdrawdown is the value of the maxDD
# (however - calculated in absolute terms)
# $from and $to show the position (number of obs)
# of the "high watermark" and corresponding local minimum
# which define the start and end of the max drawdown


# lets load an additional function plotMaxDD()

source("plotMaxDD.R")

# the function should also be applied to CUMULATIVE returns
plotMaxDD(cumsum(US.data2$pnl_gross1.mr))

# we can check maxDD for any part of the period, e.g.

plotMaxDD(cumsum(US.data2$pnl_gross1.mr)[1:1560])

plotMaxDD(cumsum(US.data2$pnl_gross1.mr)[3000:5000])

# for net results in the whole sample...
plotMaxDD(cumsum(US.data2$pnl_net1.mr))


# sterling ratio - tseries package
# (uses maxDD as a risk measure)
# here the Sterling ratio is defined as a portfolio's
# overall return divided by the portfolio's maxdrawdown

# CAUTION!
# Converting our data to numeric vector

sterling(cumsum(coredata(US.data2$pnl_gross1.mr)))
sterling(cumsum(coredata(US.data2$pnl_net1.mr)))

# -1 is the lowest value of Sterling ratio
# here defined as a portfolio's overall return 
# divided by the portfolio's maxdrawdown

# SortinoRatio {PerformanceAnalytics}
# (uses sqrt(LPM2) as a risk measure)
# the function is applied to strategy returns
# it requires an appropriate time-based object
# (e.g. zoo, xts) as it checks the data frequency
# automatically

# based on monetary returns
SortinoRatio(US.data2$pnl_gross1.mr)

# based on percentage returns 
# (monetary return divided by the previous value of an asset)

pct_return1_gross <- US.data2$pnl_gross1.mr/lag.xts(US.data2$PG.close)
pct_return1_gross[is.na(pct_return1_gross)] <- 0

SortinoRatio(pct_return1_gross)

# the same for net returns
SortinoRatio(US.data2$pnl_net1.mr)

pct_return1_net <- US.data2$pnl_net1.mr/lag.xts(US.data2$PG.close)
pct_return1_net[is.na(pct_return1_net)] <- 0

SortinoRatio(pct_return1_net)

# results on monetary values and percentage values are very close

# by default the Minimum Acceptable Return 
# (i.e. threshold tau for LPM calculation) 
# is assumed to be 0


# UpsidePotentialRatio {PerformanceAnalytics}
# (= HPM1 / sqrt(LPM2))
# the function is applied to strategy returns
# it requires an appropriate time-based object (e.g. zoo,xts)

UpsidePotentialRatio(US.data2$pnl_gross1.mr)
UpsidePotentialRatio(pct_return1_gross)

UpsidePotentialRatio(US.data2$pnl_net1.mr)
UpsidePotentialRatio(pct_return1_net)

# by default the Minimum Acceptable Return is assumed to be 0

# lets aggregate the data with strategy returns to daily
# (we sum up gross pnl, net pnl and # of transactions)

names(US.data2)

# lets check which column names include a word "pnl"
grep("pnl", names(US.data2))

# lets check which column names include a word "ntrans"
grep("ntrans", names(US.data2))

# lets aggregate pnls and ntrans to daily
# as we did in lab nr 2

my.endpoints <- endpoints(US.data2, "days")

US.data2.daily <- period.apply(US.data2[,c(grep("pnl", names(US.data2)),
                                           grep("ntrans", names(US.data2)))],
                            INDEX = my.endpoints, 
                            FUN = function(x) colSums(x, na.rm = TRUE)) # and calculate a sum
                                                                        # of each column separately
                                                                        # colSums() function does it

head(US.data2.daily)
tail(US.data2.daily)

# plots of cumulative Pnls

plot(cumsum(US.data2.daily[,c(grep("pnl_gross", 
                                   names(US.data2.daily)))]),
     multi.panel = FALSE,
     main = "Cummulative GROSS PnLs of selected strategies", 
     legend.loc = "bottomleft")


plot(cumsum(US.data2.daily[,c(grep("pnl_net", 
                                   names(US.data2.daily)))]),
     multi.panel = FALSE,
     main = "Cummulative NET PnLs of selected strategies", 
     legend.loc = "bottomleft")



# trading frequency

plot(US.data2.daily[,c(grep("ntrans", names(US.data2.daily)))],
     multi.panel = TRUE,
     yaxis.same = FALSE,
     type = "h")



# lets recalculate gross and net SR on daily data

# !!! we can apply any summarizing function 
# to many columns in the same time!

# lets use sapply() function which allows to calculate mySR
# for each column separately

sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
       function(x) mySR(x, scale = 252) 
       ) 

# values might slightly differ from the ones calculated for 1-minute data


# average daily no of transactions for all strategies

sapply(US.data2.daily[, grep("ntrans", names(US.data2.daily))], 
       function(x) mean(x, na.rm = TRUE) 
     )

# cummulative pnl for all strategies

sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
      function(x) sum(x, na.rm = TRUE) 
      )

# maximum drawdown for all strategies

maxdrawdown(cumsum(US.data2.daily$pnl_gross1.mr))$maxdrawdown

sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
       function(x) maxdrawdown(cumsum(x))$maxdrawdown 
      )

# Calmar Ratio

# definition of a new (user) function

myCalmarRatio <- function(x, # x = series of returns
                 # scale parameter = Nt
                 scale) {
  scale * mean(coredata(x), na.rm = TRUE) / 
    maxdrawdown(cumsum(x))$maxdrawdown
  
} # end of definition

# sample column 
myCalmarRatio(US.data2.daily$pnl_net1.mr,
              scale = 252)

# all compared

sapply(US.data2.daily[, grep("pnl", names(US.data2.daily))], 
       function(x) myCalmarRatio(x, scale = 252) 
       )

####################################################################
# Exercise 8.4
# Single moving average 
# entry technique - cross of MA and price
# lets use 20 min MA for PG

# lets compare the MA on the plot with the original 
# close price (for 1st 5 days)

# lets create a theme with a function chart_theme()

myTheme <- chart_theme()
myTheme$col$line.col <- "gray"

# Color of the line on the plot will change to blue
chart_Series(US.data2$PG.close[1:1950],
             theme = myTheme, # use own theme
             name = "One MA entry") 
add_TA(US.data2$PG_SMA10[1:1950], 
       col = "blue", 
       lwd = 3,
       on = 1)
legend("bottomleft",
       legend = c("PG", "SMA10"), 
       col = c("gray", "blue"), lwd = c(2, 3),
       inset = 0.10)

# lets calculate a position for the MOMENTUM strategy
# if price(t-1) > SMA10(t-1) => pos(t) = 1 [long]
# if price(t-1) <= SMA10(t-1) => pos(t) = -1 [short]

# data for previous period are accessed with the 
# lag.xts() function - that relates to previous observation

#  caution! this strategy is always in the market !
US.data2$position1.mom <- ifelse(lag.xts(US.data2$PG.close) > 
                                   lag.xts(US.data2$PG_SMA10), 1, -1)

# lets calculate the position for the MEAN-REVERTING strategy
# if price(t-1) > SMA10(t-1) => pos(t) = -1 [short]
# if price(t-1) <= SMA10(t-1) => pos(t) = 1 [long]

#  caution! this strategy is always in the market !
US.data2$position1.mr <- ifelse(lag.xts(US.data2$PG.close) >
                                  lag.xts(US.data2$PG_SMA10), -1, 1)

# remember that we excluded observations for the first
# and last 5 minutes of the session

tail(US.data2)

# if price and MA at (t-1) is missing, 
# the position at (t) will be missing as well


# lets assume in addition that we
# - exit any position 10 minutes before the session ends (at 15:50) 
# - do not enter positions in the first 10 session minutes (until 9:40)

# we can control it for example by the times() function
# that can convert a character time into an easily comparable number
# in a range between 0 and 1

times(c("00:00:00","09:40:00", "15:50:00", "23:59:59"))

as.numeric(times(c("00:00:00","09:40:00", "15:50:00", "23:59:59")))

# easy comparisons
times("09:40:00") < times("15:50:00")

times("16:40:00") < times("9:50:00") 

# lets store a character vector of times from our data
# in a form (hh:mm:ss)

head(index(US.data2))

# to have just time we need to extract elements 
# between position 12 and 19

substr(head(index(US.data2)), 12, 19)

# lets do it for the whole vector
times_data <- substr(index(US.data2), 12, 19)


# Using this approach to put 0 in a column of positions

US.data2$position1.mom[times(times_data) <= times("9:40:00") | 
                         times(times_data) > times("15:50:00")] <- 0

US.data2$position1.mr[times(times_data) <= times("9:40:00") | 
                        times(times_data) > times("15:50:00")] <- 0

# Filling every missing position with the most recent one

US.data2$position1.mom <- na.locf(US.data2$position1.mom,
                                  na.rm = FALSE)

US.data2$position1.mr <- na.locf(US.data2$position1.mr,
                                 na.rm = FALSE)

# to check if positions were calculated correctly
# lets plot the strategy setup for a selected day
# we will use the function plotPositionsMA()
# written by the professor and loaded at the beginning
# from the github account

# positions for a momentum strategy

plotPositionsMA(data_plot = US.data2,      
                date_plot = "2016-08-16",  
                col_price = "PG.close",  
                col_ma = "PG_SMA10",     
                col_pos = "position1.mom",
                main = "Momentum strategy setup for a single MA cross-over")

# using this function one can also save the graph as a file

plotPositionsMA(data_plot = US.data2,      
                date_plot = "2016-08-16",  
                col_price = "PG.close",  
                col_ma = "PG_SMA10",     
                col_pos = "position1.mom", 
                main = "Momentum strategy setup for a single MA cross-over",
                save_graph = TRUE,
                file_name = "position1.mom_2016-08-16.png")


# positions for a mean-reverting strategy

plotPositionsMA(data_plot = US.data2,      
                date_plot = "2016-08-16",  
                col_price = "PG.close",  
                col_ma = "PG_SMA10",     
                col_pos = "position1.mr", 
                main = "Mean-reverting strategy setup for a single MA cross-over")


# lets see another day

plotPositionsMA(data_plot = US.data2,      
                date_plot = "2016-09-16",  
                col_price = "PG.close",
                col_pos = "position1.mom",
                col_ma = "PG_SMA10",
                main = "Momentum strategy setup for a single MA cross-over")

plotPositionsMA(data_plot = US.data2,    
                date_plot = "2016-09-16",  
                col_price = "PG.close",
                col_pos = "position1.mr",
                col_ma = "PG_SMA10",
                main = "Mean-reverting strategy setup for a single MA cross-over")


# our strategy pnl for every minute would be position * (a minute return)
# minute return in case of PG is just a change in its price
# which can be calculated with the use of the diff.xts() function
# (we also put 0 when calculation is not possible due to missings)

US.data2$pnl_gross1.mom <- 
  US.data2$position1.mom * diff.xts(US.data2$PG.close)

# fill missing values with 0
US.data2$pnl_gross1.mom[is.na(US.data2$pnl_gross1.mom)] <- 0                     

US.data2$pnl_gross1.mr <- 
  US.data2$position1.mr * diff.xts(US.data2$PG.close)

# fill missing values with 0
US.data2$pnl_gross1.mr[is.na(US.data2$pnl_gross1.mr)] <- 0                     


# lets plot cumulative pnl
myTheme$col$line.col = "blue"

# for momentum strategy
chart_Series(cumsum(US.data2$pnl_gross1.mom),
             theme = myTheme,
             name = "Gross PnL for One MA entry - momentum") 

# for mean-reverting strategy
chart_Series(cumsum(US.data2$pnl_gross1.mr),
             theme = myTheme, 
             name = "Gross PnL for One MA entry - mean-reverting") 

# Including transaction costs (1.5$ per trade for PG)

# lets identify transactions (every absolute change of position)
US.data2$ntrans1.mom <- abs(diff.xts(US.data2$position1.mom))
US.data2$ntrans1.mr <- abs(diff.xts(US.data2$position1.mr))

# we don't change position in the first minute, but above formula
# puts a missing value there - lets change it to 0
head(US.data2$ntrans1.mom)
tail(US.data2$ntrans1.mom)

US.data2$ntrans1.mom[1] <- 0
US.data2$ntrans1.mr[1] <- 0

# net PnL

US.data2$pnl_net1.mom <- US.data2$pnl_gross1.mom - 
  US.data2$ntrans1.mom * 1.5 # 1.5$ per transaction

US.data2$pnl_net1.mr <- US.data2$pnl_gross1.mr -
  US.data2$ntrans1.mr * 1.5 # 1.5$ per transaction

# lets plot cumulative pnl for a mean-reverting strategy
chart_Series(cumsum(US.data2$pnl_gross1.mr),
             theme = myTheme,
             name = "Gross and net PnL for One MA entry - mean-reverting") 
add_TA(cumsum(US.data2$pnl_net1.mr), 
       col = "green",
       on = 1)

# lets see what are cumulative costs at the end of the period

(sum(US.data2$ntrans1.mr) * 1.5)


# lets see number of transactions per day

ntrans1.mr_daily <- period.apply(US.data2$ntrans1.mr,
                                 endpoints(x = US.data2, "days"),
                                 FUN = function(x) sum(x, na.rm = TRUE) )

plot(ntrans1.mr_daily, type = "h")

# the strategy is trading much too often...
# calculating annualized SR

# lets create a basic function mySR
# with 2 parameters:

# definition of a new (user) function

mySR <- function(x, # x = series of returns
                 # scale parameter = Nt
                 scale) {
  sqrt(scale) * mean(coredata(x), na.rm = TRUE) / 
    sd(coredata(x), na.rm = TRUE)
  
} # end of definition

# number of minutes within a day - 
# we assumed no trading in the first and last 10 minutes
# so trading can be done between 9:40 and 15:50

# lets create a numeric object to store it:
(TradingMinsInDay <- (6.5 * 60 - 2 * 10))

# gross SR for the momentum strategy 
# based on one MA

mySR(x = US.data2$pnl_gross1.mr,
     scale = 252 * TradingMinsInDay)

# quite positive

# if you prefer to use a function from tseries package
sharpe(cumsum(coredata(US.data2$pnl_gross1.mr)),
       scale = sqrt(252 * TradingMinsInDay))

# net SR for the same strategy
mySR(US.data2$pnl_net1.mr,
     scale = 252 * TradingMinsInDay)



maxdrawdown(cumsum(US.data2$pnl_gross1.mr))


source("plotMaxDD.R")

# the function should also be applied to CUMULATIVE returns
plotMaxDD(cumsum(US.data2$pnl_gross1.mr))

# for net results in the whole sample...
plotMaxDD(cumsum(US.data2$pnl_net1.mr))


####################################################################
# Exercise 8.5 
# Two Median averages
# In previous exercise Slow and Fast SMA were calculated using Median instead of rolling_mean.
# Thus, no further adjustments required for double median strategy.
# entry technique - cross of fast SMA and slow SMA
# lets use 5 min for fast SMA and 50 min for slow SMA
# (now 5 min, 50 min is half-life of SMA) 

# lets compare the Median strategy on the plot with the original close price (for 1st five days)
myTheme$col$line.col = "gray"

chart_Series(US.data2$PG.close[1:1950],
             theme = myTheme, 
             name = "Double Median entry") 
add_TA(US.data2$PG_SMA5[1:1950], 
       col = "blue", 
       lwd = 3, 
       on = 1)
add_TA(US.data2$PG_SMA50[1:1950], 
       col = "green", lwd = 3, on = 1)
legend("bottomleft", 
       legend = c("price", "SMA5", "SMA50"),
       col = c("gray", "blue", "green"), 
       lwd = c(2, 3, 3),
       inset = 0.1)

# lets calculate the position for the MOMENTUM strategy
# if fast MA(t-1) > slow MA(t-1) => pos(t) = 1 [long]
# if fast MA(t-1) <= slow MA(t-1) => pos(t) = -1 [short]
#  caution! this strategy is always in the market !

US.data2$position2.mom <- ifelse(lag.xts(US.data2$PG_SMA5) >
                                   lag.xts(US.data2$PG_SMA50),
                                 1, -1)

# lets calculate the position for the MEAN-REVERTING strategy
# if fast MA(t-1) > slow MA(t-1) => pos(t)=-1 [short]
# if fast MA(t-1) <= slow MA(t-1) => pos(t)=1 [long]
#  caution! this strategy is always in the market !

US.data2$position2.mr <- ifelse(lag.xts(US.data2$PG_SMA5) > 
                                  lag.xts(US.data2$PG_SMA50),
                                -1, 1)

# lets again assume in addition that we
# - exit any position 10 minutes before session end (at 15:50) 
# - do not enter positions in the first 10 session minutes (until 9:40)

US.data2$position2.mom[times(times_data) <= times("9:40:00") | 
                         times(times_data) > times("15:50:00")] <- 0

US.data2$position2.mr[times(times_data) <= times("9:40:00") | 
                        times(times_data) > times("15:50:00")] <- 0

# lets also fill every missing position with the most recent one

US.data2$position2.mom <- na.locf(US.data2$position2.mom,
                                  na.rm = FALSE)

US.data2$position2.mr <- na.locf(US.data2$position2.mr,
                                 na.rm = FALSE)

# lets plot strategy setup for selected day(s)

plotPositions2MAs(data_plot = US.data2,      
                  date_plot = "2016-08-16",  
                  col_price = "PG.close",  
                  col_fma = "PG_SMA5",    
                  col_sma = "PG_SMA50",    
                  col_pos = "position2.mom", 
                  
                  main = "Momentum strategy setup for a 2MAs cross-over")

plotPositions2MAs(data_plot = US.data2,      
                  date_plot = "2016-08-16",  
                  col_price = "PG.close",  
                  col_fma = "PG_SMA5",    
                  col_sma = "PG_SMA50",    
                  col_pos = "position2.mr", 
                  
                  main = "Mean-reverting strategy setup for a 2MAs cross-over")


plotPositions2MAs(data_plot = US.data2,      
                  date_plot = "2016-09-16",  
                  col_price = "PG.close",  
                  col_fma = "PG_SMA5",    
                  col_sma = "PG_SMA50",    
                  col_pos = "position2.mom", 
                  
                  main = "Momentum strategy setup for a 2MAs cross-over")

plotPositions2MAs(data_plot = US.data2,      
                  date_plot = "2016-09-16",  
                  col_price = "PG.close",  
                  col_fma = "PG_SMA5",    
                  col_sma = "PG_SMA50",    
                  col_pos = "position2.mr", 
                  
                  main = "Mean reverting strategy setup for a 2MAs cross-over")




# our strategy pnl for every minute would be position*(minute return)
# minute return in case of PG is just a change in its price

US.data2$pnl_gross2.mom <- 
  US.data2$position2.mom * diff.xts(US.data2$PG.close)

# lets fill missing values with 0
US.data2$pnl_gross2.mom[is.na(US.data2$pnl_gross2.mom)] <- 0

# teh same for the mean revertinhg approach
US.data2$pnl_gross2.mr <- 
  US.data2$position2.mr * diff.xts(US.data2$PG.close)

# lets fill missing values with 0
US.data2$pnl_gross2.mr[is.na(US.data2$pnl_gross2.mr)] <- 0


# lets plot cumulative pnl

myTheme$col$line.col = "blue"

# momentum approach

chart_Series(cumsum(US.data2$pnl_gross2.mom),
             theme = myTheme, 
             name = "Gross PnL for two MAs entry - momentum") 

# mean-reverting approach

chart_Series(cumsum(US.data2$pnl_gross2.mr),
             theme = myTheme,
             name = "Gross PnL for two MAs entry - mean-reverting") 

# lets add transaction costs (1.5$ per trade for PG)

# first we identify transactions (every change of position)

US.data2$ntrans2.mom <- abs(diff.xts(US.data2$position2.mom))
US.data2$ntrans2.mr <- abs(diff.xts(US.data2$position2.mr))

# we don't change position in the first minute, but above formula
# puts a missing value there - lets change it to 0

US.data2$ntrans2.mom[1] <- 0
US.data2$ntrans2.mr[1] <- 0

# net pnl

US.data2$pnl_net2.mom <- US.data2$pnl_gross2.mom -
  US.data2$ntrans2.mom * 1.5 # 1.5$ per transaction

US.data2$pnl_net2.mr <- US.data2$pnl_gross2.mr - 
  US.data2$ntrans2.mr * 1.5 # 1.5$ per transaction

# lets plot cumulative pnl for a mean-reverting strategy

chart_Series(cumsum(US.data2$pnl_gross2.mr),
             theme = myTheme,
             name = "Gross and net PnL for two MAs entry - mean-reverting") 
add_TA(cumsum(US.data2$pnl_net2.mr), 
       col = "green",
       on = 1)

# lets see what are cumulative costs at the end of the period

(sum(US.data2$ntrans2.mr) * 1.5)


# lets see number of transactions per day

ntrans2.mr_daily <- period.apply(US.data2$ntrans2.mr, 
                                 endpoints(x = US.data2, "days"),
                                 FUN = function(x) sum(x, na.rm = TRUE) )

plot(ntrans2.mr_daily, type =  "h")

# the strategy is still trading too often...
# calculating annualized SR

# lets create a basic function mySR
# with 2 parameters:

# definition of a new (user) function

mySR <- function(x, # x = series of returns
                 # scale parameter = Nt
                 scale) {
  sqrt(scale) * mean(coredata(x), na.rm = TRUE) / 
    sd(coredata(x), na.rm = TRUE)
  
} # end of definition

# number of minutes within a day - 
# we assumed no trading in the first and last 10 minutes
# so trading can be done between 9:40 and 15:50

# lets create a numeric object to store it:
(TradingMinsInDay <- (6.5 * 60 - 2 * 10))

# gross SR for the momentum strategy 
# based on one MA

mySR(x = US.data2$pnl_gross2.mr,
     scale = 252 * TradingMinsInDay)

# quite positive

# if you prefer to use a function from tseries package
sharpe(cumsum(coredata(US.data2$pnl_gross2.mr)),
       scale = sqrt(252 * TradingMinsInDay))

# net SR for the same strategy
mySR(US.data2$pnl_net2.mr,
     scale = 252 * TradingMinsInDay)



maxdrawdown(cumsum(US.data2$pnl_gross2.mr))


source("plotMaxDD.R")

# the function should also be applied to CUMULATIVE returns
plotMaxDD(cumsum(US.data2$pnl_gross2.mr))

# for net results in the whole sample...
plotMaxDD(cumsum(US.data2$pnl_net2.mr))


#################################################################
# Exercise 8.6 
# entry technique - volatility based breakout 
# thresholds: MA +/- m * volatility
# lets use SMA50 and 30 min standard deviation
# as multiplier m we use the value of 2.0 from previous week 
# signal of our strategy is just the price of PG


myTheme$col$line.col = "gray"

chart_Series(US.data2$PG.close[1:1950],
             theme = myTheme, 
             name = "Volatility breakout entry") 
add_TA(US.data2$PG_SMA50[1:1950] +
         + 2.0 * US.data2$PG_rollsd30[1:1950], 
       col = "red", lwd = 3, on = 1)
add_TA(US.data2$PG_SMA50[1:1950] +
         - 2.0 * US.data2$PG_rollsd30[1:1950], 
       col = "red", lwd = 3, on = 1)

# lets calculate the position for the MOMENTUM strategy
# (more complicated formula than before)
# if pos(t-1) = 0 and
#   signal(t-1) > upper threshold(t-1) => pos(t) = 1 [long]
#   signal(t-1) < lower threshold(t-1) => pos(t) = -1 [short]
#   otherwise keep 0 [flat]
# if pos(t-1) = 1 and
#   signal(t-1) > lower threshold(t-1) => pos(t) = 1 [keep long]
#   signal(t-1) < lower threshold(t-1) => pos(t) = -1 [switch to short]
# if pos(t-1) = -1 and
#   signal(t-1) < upper threshold(t-1) => pos(t) = -1 [keep short]
#   signal(t-1) > upper threshold(t-1) => pos(t) = 1 [switch to long]

# caution! this strategy is always in the market if 
# entry and exit thresholds have the same multiplier!

# first we create column of zero's
US.data2$position3.mom <- 0

# lets do it within a for() loop 

# sample loop - to remind you how it works

for(i in 1:10) print(i)


# for simplicity of the code
# lets create auxiliary vectors 

signal <- US.data2$PG.close
upper <- US.data2$PG_SMA50 + 2.0 * US.data2$PG_rollsd30
lower <- US.data2$PG_SMA50 - 2.0 * US.data2$PG_rollsd30
position <- US.data2$position3.mom


# and calculate position for every minute

system.time({
  
  for (i in 2:nrow(US.data2)) { 
    # what if we are in the first or last 5 minutes of the session
    if ( times(times_data[i] ) <= times("9:40:00") | 
         times(times_data[i] ) > times("15:50:00")
    ) { position[i] <- 0 }
    else
    { # check if values are nonmissing 
      # (otherwise calculations not possible)
      if ( !is.na( signal[i-1] ) & 
           !is.na( upper[i-1] ) & 
           !is.na( lower[i-1] )
      )
      { # what if previous position was 0
        if ( position[i-1] == 0 )
        { if ( signal[i-1] > upper[i-1] ) { position[i] <- 1 }
          if ( signal[i-1] < lower[i-1] ) { position[i] <- -1 }
        } else if ( position[i-1] == 1 )
        { # what if previous position was 1
          if ( signal[i-1] > lower[i-1] ) { position[i] <- 1 }
          if ( signal[i-1] < lower[i-1] ) { position[i] <- -1 }
        } else if ( position[i-1] == -1 )
        { # what if previous position was -1
          if ( signal[i-1] < upper[i-1] ) { position[i] <- -1 }
          if ( signal[i-1] > upper[i-1] ) { position[i] <- 1 }
        }
      } else position[i] <- position[i-1]
      # if anything is missing, keep previous position
    } 
  } # end of loop for i
  
}) # end of system.time()


# the same with a function that operates on simple objects
# (converts signal, lower and upper into a numeric vectors
# with the coredata() function)

system.time(
  US.data2$position3.mom <- 
    positionVB(signal = US.data2$PG.close,
               upper = US.data2$PG_SMA50 + 2.0 * US.data2$PG_rollsd30,
               lower = US.data2$PG_SMA50 - 2.0 * US.data2$PG_rollsd30, 
               times_data = times_data,  
               time_lower = "09:40:00", 
               time_upper = "15:50:00",
               strategy = "mom")
)

# checking if the result is the same

identical(position, US.data2$position3.mom)


# to make it simple - the position for the mean-reverting strategy
# is just a reversed momentum strategy position

US.data2$position3.mr <- (-US.data2$position3.mom)


# lets plot positions for sample days

# we have to add upper and lower columns to the data

US.data2$upper <- US.data2$PG_SMA50 + 2.0 * US.data2$PG_rollsd30
US.data2$lower <- US.data2$PG_SMA50 - 2.0 * US.data2$PG_rollsd30

plotPositionsVB(data_plot = US.data2,      
                date_plot = "2016-08-16",  
                col_signal = "PG.close", 
                col_upper = "upper",       # column name with the upper volatility band (string)
                col_lower =  "lower",      # column name with the lower volatility band (string)
                col_pos = "position3.mom", 
                
                main = "Momentum strategy setup for a volatility breakout")

plotPositionsVB(data_plot = US.data2,      
                date_plot = "2016-08-16",  
                col_signal = "PG.close", 
                col_upper = "upper",       # column name with the upper volatility band (string)
                col_lower =  "lower",      # column name with the lower volatility band (string)
                col_pos = "position3.mr", 
                
                main = "Mean-reverting strategy setup for a volatility breakout")


plotPositionsVB(data_plot = US.data2,      
                date_plot = "2016-09-16",  
                col_signal = "PG.close", 
                col_upper = "upper",       # column name with the upper volatility band (string)
                col_lower =  "lower",      # column name with the lower volatility band (string)
                col_pos = "position3.mom", 
                
                main = "Momentum strategy setup for a volatility breakout")

plotPositionsVB(data_plot = US.data2,      
                date_plot = "2016-09-16",  
                col_signal = "PG.close", 
                col_upper = "upper",       # column name with the upper volatility band (string)
                col_lower =  "lower",      # column name with the lower volatility band (string)
                col_pos = "position3.mr", 
                
                main = "Mean-reverting strategy setup for a volatility breakout")



# our strategy pnl for every minute would be position*(minute return)
# minute return in case of PG is just a change in its price
US.data2$pnl_gross3.mom <- 
  US.data2$position3.mom * diff.xts(US.data2$PG.close)

# we fill missing values with 0
US.data2$pnl_gross3.mom[is.na(US.data2$pnl_gross3.mom)] <- 0

US.data2$pnl_gross3.mr <- 
  US.data2$position3.mr * diff.xts(US.data2$PG.close)

# we fill missing values with 0
US.data2$pnl_gross3.mr[is.na(US.data2$pnl_gross3.mr)] <- 0


# lets plot cumulative pnl
myTheme$col$line.col = "blue"

chart_Series(cumsum(US.data2$pnl_gross3.mom),
             theme = myTheme, 
             name = "Gross and net PnL for vol.break. entry - momentum") 

chart_Series(cumsum(US.data2$pnl_gross3.mr),
             theme = myTheme, 
             name = "Gross and net PnL for vol.break. entry - mean-reverting") 

# lets add transaction costs (1.5$ per trade for PG)

# first we identify transactions (every change of position)
US.data2$ntrans3.mom <- abs(diff.xts(US.data2$position3.mom))
US.data2$ntrans3.mr <- abs(diff.xts(US.data2$position3.mr))

# we don't change position in the first minute, but above formula
# puts a missing value there - lets change it to 0

US.data2$ntrans3.mom[1] <- 0
US.data2$ntrans3.mr[1] <- 0

# net pnls
US.data2$pnl_net3.mom <- US.data2$pnl_gross3.mom - 
  US.data2$ntrans3.mom * 1.5 # 1.5$ per transaction

US.data2$pnl_net3.mr <- US.data2$pnl_gross3.mr - 
  US.data2$ntrans3.mr * 1.5 # 1.5$ per transaction

# lets plot cumulative pnl for a mean-reverting strategy
chart_Series(cumsum(US.data2$pnl_gross3.mr),
             theme = myTheme,
             name = "Gross and net PnL for vol.break. entry - mean-reverting") 
add_TA(cumsum(US.data2$pnl_net3.mr), 
       col = "green",
       on = 1)

# lets see what are cumulative costs at the end of the period

(sum(US.data2$ntrans3.mr) * 1.5)

# 669$...

# lets see number of transactions per day

ntrans3.mr_daily <- period.apply(US.data2$ntrans3.mr,
                                 endpoints(x = US.data2, "days"),
                                 FUN = function(x) sum(x, na.rm = TRUE) )

plot(ntrans3.mr_daily, type =  "h")

# calculating annualized SR

# lets create a basic function mySR
# with 2 parameters:

# definition of a new (user) function

mySR <- function(x, # x = series of returns
                 # scale parameter = Nt
                 scale) {
  sqrt(scale) * mean(coredata(x), na.rm = TRUE) / 
    sd(coredata(x), na.rm = TRUE)
  
} # end of definition

# number of minutes within a day - 
# we assumed no trading in the first and last 10 minutes
# so trading can be done between 9:40 and 15:50

# lets create a numeric object to store it:
(TradingMinsInDay <- (6.5 * 60 - 2 * 10))

# gross SR for the momentum strategy 
# based on one MA

mySR(x = US.data2$pnl_gross3.mr,
     scale = 252 * TradingMinsInDay)

# quite positive

# if you prefer to use a function from tseries package
sharpe(cumsum(coredata(US.data2$pnl_gross3.mr)),
       scale = sqrt(252 * TradingMinsInDay))

# net SR for the same strategy
mySR(US.data2$pnl_net3.mr,
     scale = 252 * TradingMinsInDay)



maxdrawdown(cumsum(US.data2$pnl_gross3.mr))


source("plotMaxDD.R")

# the function should also be applied to CUMULATIVE returns
plotMaxDD(cumsum(US.data2$pnl_gross3.mr))

# for net results in the whole sample...
plotMaxDD(cumsum(US.data2$pnl_net3.mr))

