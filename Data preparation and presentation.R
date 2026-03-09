install.packages('ggplot2')
install.packages('reshape2')
install.packages('ggplot2')
library(quantmod)
library(ggplot2)
library(reshape2)
# Installing and loading necessary libraries for data handling and visualization


tickers=c("MSFT", "INTC", "CVX", "HD", "AAPL", "LLY", "JPM", "KMB", "UNH", "BA")
# define the list of stock tickers to analyze

getSymbols(tickers,src = "yahoo", from = "2022-01-01", to = "2025-01-01")
# download historical stock data from Yahoo Finance

Cl_prices=do.call(merge, lapply(tickers, function(x) Cl(get(x))))
# lapply takes the 'tickers' vector and applies the Cl(get(x)) function to each element
# This extracts the closing prices for every stock
# do.call(merge, ...) then combines the list of individual time series into a single matrix
# it aligns the observations by their dates and creates columns for each specific company

simple_returns=Cl_prices/lag(Cl_prices,1)-1
# simple returns: today's price divided by yesterday's price minus 1
# lag function shifts the matrix down by 1 to align today's price with yesterday's

simple_returns=na.omit(simple_returns)
simple_returns
# na.omit removes any rows containing NA values (missing data)

colnames(simple_returns)=tickers
# rename the matrix columns using the stock tickers.

plot(simple_returns$MSFT,main='Microsoft Corporation-simple returns')
plot(simple_returns$INTC, main='Intel Corporation-simple returns')
plot(simple_returns$CVX,main='Chevron Corporation-simple returns')
plot(simple_returns$HD, main ='The Home Depot-simple returns' )
plot(simple_returns$AAPL,main ='Apple-simple returns' )
plot(simple_returns$LLY,main ='Eli Lilly and Company-simple returns' )
plot(simple_returns$JPM,main = 'JPMorgan Chase-simple returns')
plot(simple_returns$KMB,main = 'Kimberly-Clark Corporation-simple returns')
plot(simple_returns$UNH,main = 'UnitedHealth Group Incorporated-simple returns')
plot(simple_returns$BA,main = 'Boeing Company-simple returns')
# this commands plots the simple returns of X (from tickers) with the title 
# X – simple returns

print(simple_returns)

stats_table=data.frame(
  Mean= colMeans(simple_returns,na.rm = TRUE),
  Sd = apply(simple_returns, 2, sd,na.rm = TRUE),
  Min = apply(simple_returns, 2, min,na.rm = TRUE),
  Max = apply(simple_returns, 2, max,na.rm = TRUE)
)
# we create a data frame. colMeans calculates the arithmetic mean for each column
# apply goes through the columns of the table ('2' means columns, '1' would mean rows)
# na.rm=TRUE removes missing values (ignores them)

print(stats_table)
max(stats_table$Mean)
min(stats_table$Mean)
max(stats_table$Max)
min(stats_table$Min)
cov_matrix= cov(simple_returns)
cor_matrix= cor(simple_returns)

print(cov_matrix)
print(cor_matrix)
# we extract the data needed for analysis and create the covariance and correlation matrices


# analyse of tail heaviness
data_to_analyze=simple_returns$BA
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "ticker_to_plot"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)
# qqnorm is the main function that sorts your data from smallest to largest
# and compares them with the values expected in a perfect normal distribution
# qqline draws a line passing through the 1st and 3rd quartiles

data_to_analyze=simple_returns$MSFT
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "MSFT"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$INTC
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "INTC"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$CVX
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "CVX"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$HD
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "HD"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$AAPL
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "AAPL"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$LLY
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "LLY"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$JPM
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "JPM"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$KMB
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "KMB"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)



data_to_analyze=simple_returns$UNH
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "UNH"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)


data_to_analyze=simple_returns$BA
qqnorm(data_to_analyze, main = paste("Normal Q-Q Plot for", "BA"), 
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles")
qqline(data_to_analyze, col = "red", lwd = 2)