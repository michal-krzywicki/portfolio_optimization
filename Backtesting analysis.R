w_opt=rep(0,length(tickers))
# we create a vector consisting of 0s with a length equal to length(tickers)

names(w_opt)=tickers
# we assign appropriate names

w_opt[top5_stocks]=best_weights
# we insert weights into the selected companies

w_equal_weight=rep(0.1,length((tickers)))
# versus a vector with equal weights

names(w_equal_weight)=tickers
# again we assign appropriate names

days_test=index(simple_returns["2023/2024"])
backtest_results=data.frame(
  Date=days_test,
  Realized_Opt=0.0,
  VaR_Opt=0.0,
  Realized_EW=0.0,
  VaR_EW=0.0
)
# empty table that we will fill with the actual results and the VaR of the optimized portfolio
# as well as the random (equal weight) portfolio

for(i in 1:length(days_test)){
  # start a loop to test our portfolios for every day in the test period
  today=days_test[i]
  # identify the specific date for the current test step
  
  history_window=tail(simple_returns[index(simple_returns) < today], 252)
  # select the last 252 days of historical returns before the current day (today)
  # to create a rolling history window
  # tail returns the last n elements of an object
  # index(simple_returns) returns the dates of the time series simple_returns
  # allowing us to select only the rows before today
  
  current_returns=as.numeric(simple_returns[today])
  # take the returns for the current day and convert them into a numeric vector
  opt_hist=as.matrix(history_window) %*% as.numeric(w_opt) * 2000
  # convert the history_window to a matrix and multiply it by the optimal weights (w_opt)
  # we multiply by 2000 because the total portfolio value is 2000$
  # The result represents the historical performance of the optimal portfolio
  
  backtest_results$VaR_Opt[i]=-VaR(opt_hist, a = 0.01)
  # calculate Value at Risk for the optimal portfolio at a 1% level (a = 0.01)
  # opt_hist represents the historical values of the portfolio
  # we use a minus sign because VaR expresses loss as a positive number
  # result is saved in the VaR_Opt column of the backtest_results table for the current day
  
  backtest_results$Realized_Opt[i]=sum(current_returns * w_opt) * 2000
  # calculate the actual return of the optimal portfolio for the current day
  # current_returns are today's stock returns and w_opt are the portfolio weights
  # result is saved in the Realized_Opt column of the backtest_results table for the current day
  
  ew_hist = as.matrix(history_window) %*% as.numeric(w_equal_weight) * 2000
  backtest_results$VaR_EW[i]=-VaR(ew_hist, a = 0.01)
  backtest_results$Realized_EW[i]=sum(current_returns * w_equal_weight) * 2000
  # the same for random portfolio
}
head(backtest_results)
backtest_results

overshoots_opt=sum(backtest_results$Realized_Opt < backtest_results$VaR_Opt)
# compare the actual returns of the optimal portfolio (Realized_Opt) with its VaR (VaR_Opt) for each day
# sum counts all cases, which is the total number of VaR overshoots and save in the variable overshoots_opt

overshoots_ew=sum(backtest_results$Realized_EW < backtest_results$VaR_EW)
# the same for random portfolio

print(overshoots_opt)
print(overshoots_ew)
#number of overshoots for the optimal portfolio and random portfolio

plot_opt = ggplot(backtest_results, aes(x = Date)) +
  geom_bar(aes(y = Realized_Opt), stat = "identity") +
  labs(title = "Backtesting of the Optimal Portfolio",
       x = "Date", y = "Realized Profit/Loss") 
# create a ggplot object using the data from backtest_results and set the X-axis to the Date column
# add a bar chart (geom_bar) showing the actual returns of the optimal portfolio (Realized_Opt)
# stat = "identity" means the height of the bars represents the actual values in the data
# not a count of observations

plot_opt=plot_opt +geom_line(aes(y = VaR_Opt), color = "red")
# add a line to the chart (geom_line) showing the VaR of the optimal portfolio (VaR_Opt)
print(plot_opt)


plot_ew=ggplot(backtest_results, aes(x = Date)) +
  geom_bar(aes(y = Realized_EW), stat = "identity") +
  labs(title = "Backtesting of the Equal Weight Portfolio",
       x = "Date", y = "Realized Profit/Loss") 

plot_ew=plot_ew+geom_line(aes(y = VaR_EW), color = "red")
print(plot_ew)
# the same for random portfolio

performance_compare=data.frame(
  Metric = c("Total Realized Return", "Mean Daily Return", "Volatility (SD)", 
             "Maximum Daily Loss", "Sharpe Ratio", "Entropic Utility"),
  Optimized_Portfolio = c(
    sum(backtest_results$Realized_Opt),
    mean(backtest_results$Realized_Opt),
    sd(backtest_results$Realized_Opt),
    min(backtest_results$Realized_Opt),
    mean(backtest_results$Realized_Opt) / sd(backtest_results$Realized_Opt),
    EntropicUtility(backtest_results$Realized_Opt)),
  Equal_Weight_Portfolio = c(
    sum(backtest_results$Realized_EW),
    mean(backtest_results$Realized_EW),
    sd(backtest_results$Realized_EW),
    min(backtest_results$Realized_EW),
    mean(backtest_results$Realized_EW) / sd(backtest_results$Realized_EW),
    EntropicUtility(backtest_results$Realized_EW)))

# we create a data frame called performance_compare containing metrics for both portfolios
#with columns for the metric name, optimized portfolio values and equal weight portfolio values

print(performance_compare)


portfolio_correlation=cor(backtest_results$Realized_Opt, backtest_results$Realized_EW)
portfolio_correlation

# computing the correlation between the stocks