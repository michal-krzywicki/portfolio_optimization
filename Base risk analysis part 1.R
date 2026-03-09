#Here we calculated simple returns from 2022. We only took coredata, because partcular
#dates don't matter to us
simple_returns_2022 <- coredata(na.omit(Cl_prices["2022"]/lag(Cl_prices["2022"],1)-1))
colnames(simple_returns_2022)=tickers

#Definition of VaR estimator with 1% confidence level, and ES estimator 
#with 2.5% confidence level
VaR <- function(A, a=0.01){
  return(-quantile(A, a))
}
ESA <- function(A, a=0.025){
  A=sort(A)
  return(-mean(A[1:floor(length(A)*a)]))
}

#Two performance measures will be the Sharpe Ratio and the Mean‑Variance Criterion,
#because both illustrate the relationship between expected growth (mean) and risk (variance).
#Moreover, they are among the most popular indicators used in the market.
SharpeRatio <- function(A){
  s <- sd(A)
  m <- mean(A)
  
  if(s == 0) {
    if(m > 0) {
      return(Inf) 
    } 
    else {
      return(0)
    }
  } 
  else if(m/s <= 0) {
    return(0)
   } 
  else {
    return(m/s)
   }
}

MVc <- function(A, gamma = -1){
  if(gamma > 0){
  gamma <- -gamma
  }
  return(mean(A)+(gamma/2)*var(A))
}

EntropicUtility <- function(A, gamma = 1) {
  if(gamma == 0) {
    return(mean(A))
  } else {
    m <- mean(A)
    exp_term <- mean(exp(gamma * A))
    return((1/gamma) * log(exp_term))
  }
}

#Function that creates data frame with simple returns and 7 risk and measure criterions
#for 10 stocks that we chose earlier, and than we run this function to make dataframe
#final_results
dataframeadd <- function(simple_returns_2022, tickers) {
  results <- data.frame(
    Stock = character(),
    Mean = numeric(),
    SD = numeric(),
    VaR1 = numeric(),
    ESA_25 = numeric(),
    Sharpe_Ratio = numeric(),
    Mean_Variance = numeric(),
    Entropic_Utility = numeric(),
    stringsAsFactors = FALSE
  )
  
  for(ticker in tickers) {
    returns <- simple_returns_2022[, ticker]
    
    mean_val <- mean(2000*returns)
    sd_val <- sd(2000*returns)
    var_val <- VaR(2000*returns)
    esa_val <- ESA(2000*returns)
    sharpe_val <- SharpeRatio(2000*returns)
    mv_val <- MVc(2000*returns)
    entropic_val <- EntropicUtility(2000*returns)
    
    new_row <- data.frame(
      Stock = ticker,
      Mean = mean_val,
      SD = sd_val,
      VaR1 = var_val,
      ESA_25 = esa_val,
      Sharpe_Ratio = sharpe_val,
      Mean_Variance = mv_val,
      Entropic_Utility = entropic_val
    )
    
    results <- rbind(results, new_row)
    
  }
  rownames(results) <- results$Stock
  results$Stock <- NULL
  
  return(results)
}
final_results <- dataframeadd(simple_returns_2022, tickers)

#creating ranking which takes ranking of each measure and than it takes the average of every single 
#criterion. Lower score equals better position in ranking
create_rankings <- function(results_df) {
  rankings_df <- results_df
  #Creating columns with rank functions
  rankings_df$Rank_Mean <- rank(-rankings_df$Mean, ties.method = "min")
  rankings_df$Rank_Sharpe <- rank(-rankings_df$Sharpe_Ratio, ties.method = "min")
  rankings_df$Rank_MV <- rank(-rankings_df$Mean_Variance, ties.method = "min")
  rankings_df$Rank_Entropic <- rank(-rankings_df$Entropic_Utility, ties.method = "min")
  rankings_df$Rank_SD <- rank(rankings_df$SD, ties.method = "min")
  rankings_df$Rank_VaR <- rank(rankings_df$VaR1, ties.method = "min")
  rankings_df$Rank_ESA <- rank(rankings_df$ESA_25, ties.method = "min")
  #Naming them
  ranking_columns <- c("Rank_Mean", "Rank_Sharpe", "Rank_MV", "Rank_Entropic",
                      "Rank_SD", "Rank_VaR", "Rank_ESA")
  #Defining overall rank
  rankings_df$Overall_Rank <- rowMeans(rankings_df[, ranking_columns], na.rm = TRUE)
  rankings_df$Overall_Rank <- rank(rankings_df$Overall_Rank, ties.method = "min")
  
  rankings_df <- rankings_df[order(rankings_df$Overall_Rank), ]
  
  rankings_df$Mean <- NULL
  rankings_df$SD <- NULL
  rankings_df$VaR1 <- NULL
  rankings_df$ESA_25 <- NULL
  rankings_df$Sharpe_Ratio <- NULL
  rankings_df$Mean_Variance <- NULL
  rankings_df$Entropic_Utility <- NULL
  
  return(rankings_df)
}

rankings_results <- create_rankings(final_results)

#We took 7 risk and performance measures and established rankings for each 
#stock and each measure separately, then we created a combined ranking from 
#all of this and obtained the result that the best investment is Eli Lilly and Company
