#defining 3 portfolios.
top3_stocks <- rownames(rankings_results)[1:3]
top5_stocks <- rownames(rankings_results)[1:5]
stocks4to10 <- rownames(rankings_results)[4:10]

#Function that calculates portfolio returns, when we have certain inwvstment size and
#particular weights which we assing to our stocks
calculate_portfolio_returns <- function(stock_list, weights, investment = 2000) {
  portfolio_data <- simple_returns[, stock_list, drop = FALSE]
  portfolio_return <- as.matrix(portfolio_data) %*% weights
  return(portfolio_return * investment)
}
#Portfolio 1 returns
weights_1 <- rep(1/3, 3)
portfolio1_returns <- calculate_portfolio_returns(top3_stocks, weights_1)

#Portfolio 2 returns
weights_2 <- rep(1/7, 7)
portfolio2_returns <- calculate_portfolio_returns(stocks4to10, weights_2)

#This is the function that makes random weights for Monte Carlo simulation
generate_weights3 <- function() {
  random_points <- sort(runif(4))
  
  weights_3 <- numeric(5)
  weights_3[1] <- random_points[1]            
  weights_3[2] <- random_points[2] - random_points[1] 
  weights_3[3] <- random_points[3] - random_points[2] 
  weights_3[4] <- random_points[4] - random_points[3] 
  weights_3[5] <- 1 - random_points[4]                
  
  return(weights_3)
}
#We take 4 random points from uniform distribution on [0, 1] and assign weights like this
#(a1), (a2-a1), (a3-a2), (a4-a3), (1-a4)

n_simulations <- 1000000
#1000000 Monte Carlo simulations, and for each we calculate those measures for
#further comparisons
all_results <- matrix(0, nrow = n_simulations, ncol = 12)
colnames(all_results) <- c(top5_stocks, 
                           "MV", "Mean", "SD", 
                           "SharpeRatio", "EntropicUtility", 
                           "VaR", "ESA")
#Monte Carlo simulation loop
for(i in 1:n_simulations) {
  weights <- generate_weights3()
  portfolio_returns <- as.matrix(simple_returns[, top5_stocks]) %*% weights
  
  mv_val <- MVc(portfolio_returns)
  mean_val <- mean(portfolio_returns)
  sd_val <- sd(portfolio_returns)
  sharpe_val <- SharpeRatio(portfolio_returns)
  entropic_val <- EntropicUtility(portfolio_returns)
  var_val <- VaR(portfolio_returns)
  esa_val <- ESA(portfolio_returns)
  
  all_results[i, 1:5] <- weights
  
  all_results[i, 6] <- mv_val      # MV
  all_results[i, 7] <- mean_val    # Mean
  all_results[i, 8] <- sd_val      # SD
  all_results[i, 9] <- sharpe_val  # SharpeRatio
  all_results[i, 10] <- entropic_val # EntropicUtility
  all_results[i, 11] <- var_val    # VaR
  all_results[i, 12] <- esa_val    # ESA
}

#Assinging weights with the results and the  
weights_3 <- all_results[best_idx, 1:5]
best_results <- all_results[best_idx, ]

all_results_df <- as.data.frame(all_results)

#Creation of the ranking of all results, same as before
create_rankings <- function(results_df) {
  rankings_df <- results_df
  
  rankings_df$Rank_Mean <- rank(-rankings_df$Mean, ties.method = "min")
  rankings_df$Rank_Sharpe <- rank(-rankings_df$SharpeRatio, ties.method = "min")
  rankings_df$Rank_MV <- rank(-rankings_df$MV, ties.method = "min")
  rankings_df$Rank_Entropic <- rank(-rankings_df$EntropicUtility, ties.method = "min")
  rankings_df$Rank_SD <- rank(rankings_df$SD, ties.method = "min")
  rankings_df$Rank_VaR <- rank(rankings_df$VaR, ties.method = "min")
  rankings_df$Rank_ESA <- rank(rankings_df$ESA, ties.method = "min")
  
  ranking_columns <- c("Rank_Mean", "Rank_Sharpe", "Rank_MV", "Rank_Entropic",
                       "Rank_SD", "Rank_VaR", "Rank_ESA")
  
  rankings_df$Overall_Rank <- rowMeans(rankings_df[, ranking_columns], na.rm = TRUE)
  rankings_df$Overall_Rank <- rank(rankings_df$Overall_Rank, ties.method = "min")
  
  rankings_df <- rankings_df[order(rankings_df$Overall_Rank), ]
  
  rankings_df$Mean <- NULL
  rankings_df$SD <- NULL
  rankings_df$VaR <- NULL
  rankings_df$ESA <- NULL
  rankings_df$SharpeRatio <- NULL
  rankings_df$MV <- NULL
  rankings_df$EntropicUtility <- NULL
  
  return(rankings_df)
}

rankings_results <- create_rankings(all_results_df)

best_idx <- which(rankings_results$Overall_Rank == 1)[1]
best_weights <- as.numeric(rankings_results[best_idx, top5_stocks])
portfolio3_returns <- calculate_portfolio_returns(top5_stocks, best_weights)

#Best score
rankings_results[1, 1:5]

#The function that compares 3 portfolios (thats when I realized i could do it easier)
#than before

comparison_table <- data.frame(
  Portfolio = c("Top3_equal", "Stocks4to10_equal", "Top5_optimized"),
  
  Mean = c(
    mean(portfolio1_returns),
    mean(portfolio2_returns),
    mean(portfolio3_returns)
  ),
  
  SD = c(
    sd(portfolio1_returns),
    sd(portfolio2_returns),
    sd(portfolio3_returns)
  ),
  
  VaR = c(
    VaR(portfolio1_returns),
    VaR(portfolio2_returns),
    VaR(portfolio3_returns)
  ),
  
  SharpeRatio = c(
    SharpeRatio(portfolio1_returns),
    SharpeRatio(portfolio2_returns),
    SharpeRatio(portfolio3_returns)
  ),
  
  EntropicUtility = c(
    EntropicUtility(portfolio1_returns),
    EntropicUtility(portfolio2_returns),
    EntropicUtility(portfolio3_returns)
  ),
  
  MV = c(
    MVc(portfolio1_returns),
    MVc(portfolio2_returns),
    MVc(portfolio3_returns)
  ),
  
  ESA = c(
    ESA(portfolio1_returns),
    ESA(portfolio2_returns),
    ESA(portfolio3_returns)
  )
)

print(comparison_table)

# We can see that the last one, appropriately diversified with weights, is the best. It has 
# the best results in every measure except entropic utility, and it is also appropriately 
# diversified. Therefore, I choose this investment.