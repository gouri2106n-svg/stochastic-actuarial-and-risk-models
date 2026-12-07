
#1. SIMULATING 1000 CREDIT RATING PATHS OVER 252 DAYS
# Here using the specified time period, no. of paths, the different states
# and the transition probabilities of moving from one state to the next
# I have simulated different credit rating paths over the course of a year
# I first created an empty matrix to store the different credit ratings and
# then simulated different paths using a for loop where it uses the
# Markov prperty to estimate the current state
t <- 1:252
n <- 1000
states <- c("AAA", "BBB", "CCC", "Default")
P <- matrix(c(0.995, 0.0045, 0.0004, 0.0001,
              0.003, 0.995, 0.0015, 0.0005,
              0.001, 0.007, 0.990, 0.002,
              0, 0, 0, 1), nrow = 4, byrow = T)

X <- matrix(NA, nrow =n, ncol = length(t))

X[,1] <- "BBB"

for(a in 2:length(t)){
  for(i in 1:n){
    X1 <- X[i, a-1]
    p <- P[which(states == X1),]
    X[i,a] <- sample(states, size = 1, prob = p)
  }
}

View(X)

#2. PROBABILITY THAT DEFAULT OCCURS WITHIN THE YEAR
# Once the company hits Default it doesnt recover. So we can estimate the
# probability that default occurs within the year by finding the mean of 
# the times X = "Default" on the last trading day
(prob_d <- sum(X[,252] == "Default")/n)

#3. IMPORT DAILY FTSE 100 CLOSING PRICES 
# Using the quantmode package (which is a package that helps with quantitative
# financial modelling), I import the FTSE 100 data and extract the 
# closing prices for the time period specified
library(quantmod)
start_date <- as.Date("2021-01-04")
end_date <- as.Date("2025-12-30")

getSymbols("^FTSE", from = start_date, to = end_date, src = "yahoo")
summary(FTSE)

ftse_cl <- FTSE[,"FTSE.Close"]

#4. ESTIMATION OF MEAN AND STANDARD DEVIATION OF DAILY LOG-RETURNS OF 
# FTSE 100
# Using the historical data of FTSE 100 and the 'mk_returns' function
# I first calculate the daily log returns and then estimate the mean and 
# sd using these returns
mk_returns <- function(series, type = "relative"){
  rets <- switch(type,
                 relative = diff(series)/lag(series),
                 percentage = 100*diff(series)/lag(series),
                 log = diff(log(series)))
  na.omit(rets)
}
ftse_log <- mk_returns(ftse_cl, "log")
ftse_log

Ereturn <- mean(ftse_log) 
vol <- sd(ftse_log) 

(result <- c("Return" = Ereturn, "Volatility" = vol))



#5. SIMULATING 1000 PATHS OF THE BIVARIATE RETURN VECTOR OVER A YEAR
# Since the bond's log returns prior to default are conditional on the 
# credit rating, I first specify the different values of mean & sd.
# The vector of daily log returns follows a bivariate normal distribution
# provided that there is no default. I created a for loop for the returns
# to be calculated based on that days credit rating and in the case of 
# default, the bond would have -100% returns on it sfirst day of default
# and then its returns would just remain 0 based on the 1st default


mean.b <- c("AAA" = 0.00015, "BBB" = 0.00025, "CCC" = 0.00040)
sd.b <- c("AAA" = 0.0020, "BBB" = 0.0035, "CCC" = 0.0070)

m_e <- Ereturn
sd_e <- vol

cor <- 0.3

B_lret <- matrix(0, nrow = n, ncol = length(t))
E_lret <- matrix(0, nrow = n, ncol = length(t))

for(p in 1:n){
  for(d in 2:length(t)){
    
    if(X[p,d] == "Default"){
      if(X[p,d-1] != "Default"){
        B_lret[p,d] <- -999
      }else{
        B_lret[p,d] <- 0
      }
      E_lret[p,d] <- rnorm(1, mean = m_e, sd = sd_e)
      
    }else{
      mb <- mean.b[X[p,d]]
      sdb <- sd.b[X[p,d]]
      
      B_lr <- rnorm(1, mean = mb, sd = sdb)
      B_lret[p,d] <- B_lr
      cov <- cor * sdb * sd_e
      
      cond.mean <- m_e + (cov/(sdb)^2)*(B_lr - mb)
      cond.var <- sd_e^2 - ((cov^2)/(sdb)^2)
      
      E_lr <- rnorm(1, mean = cond.mean, sd = sqrt(cond.var))
      E_lret[p,d] <- E_lr
    }
  } 
}

View(B_lret)
View(E_lret)

#6. PORTFOLIO STATISTICS AND RISK MEASURES
# alpha is the proportion of the portfolio invested in the corporate bond
# and the remaining proportion is invested in the equity index fund
# for varying values of alpha, I estimate different annual returns of the 
# portfolio and then estimate its mean, variance and sharpe ratio.
# I then calculate the 95% VaR and the probability of exceeding the risk 
# free rate
rf <- 0.03
alpha <- seq(0,1, by = 0.1)


portfolio_mean <- c()
portfolio_var <- c()
portfolio_VaR <- c()
Sharpe <- c()
prob_exceed <- c()


Brel_ret <- exp(rowSums(B_lret)) - 1
Erel_ret <- exp(rowSums(E_lret)) - 1
rel_ret <- list()
for(a in 1:length(alpha)){
  
  rel_ret[[a]] <- (alpha[a] * Brel_ret) + ((1-alpha[a]) * Erel_ret)
  
  portfolio_mean[a] <-  mean(rel_ret[[a]])
  portfolio_var[a] <- var(rel_ret[[a]])
  portfolio_VaR[a] <- quantile(-rel_ret[[a]], probs = 0.95)
  Sharpe[a] <-  (portfolio_mean[a] - rf)/sqrt(portfolio_var[a])
  prob_exceed[a] <- mean(rel_ret[[a]] > rf)
}

plot(alpha, portfolio_mean, type = "b", 
     main = "Portfolio returns",
     ylim = c(-0.1,0.15))

plot(alpha, portfolio_var, type = "b", 
     main = "Portfolio variance",
     ylim = c(-0.1,0.15))

plot(alpha, portfolio_VaR, type = "b", 
     main = "95% VaR")

plot(alpha, Sharpe, type = "b", 
     main = "Sharpe ratios")

plot(alpha, prob_exceed, type = "b", 
     main = "Probability of exceeding risk-free rate")



port_summary <- data.frame("Alpha" = alpha, 
                            "Mean" = portfolio_mean, 
                            "Variance" = portfolio_var, 
                            "Sharpe" = Sharpe, 
                            "VaR 95%" = portfolio_VaR,
                            "Probability of exceeding risk-free rate" = prob_exceed )
View(port_summary)

# Similarly, I select the paths where no default occurs within the year
# and calculate the portfolio mean, variance & sharpe ratio conditional on 
# no default
no_default <- X[,252] != "Default"

portfolio_mean2 <- c()
portfolio_var2 <- c()
rel_ret2 <- list()
Sharpe_nd <- c()

for(a in 1:length(alpha)){
  B_nd <- exp(rowSums(B_lret[no_default, ])) - 1
  E_nd <- exp(rowSums(E_lret[no_default, ])) - 1
  
  rel_ret2[[a]] <- (alpha[a] * B_nd) + ((1-alpha[a])*E_nd)
  
  portfolio_mean2[a] <- mean(rel_ret2[[a]])
  portfolio_var2[a] <- var(rel_ret2[[a]])
  Sharpe_nd[a] <- (portfolio_mean2[a] - rf)/sqrt(portfolio_var2[a])
}

(port.nd_summary <- data.frame("Alpha" = alpha, 
                               "Mean" = portfolio_mean2, 
                               "Variance" = portfolio_var2, 
                               "Sharpe" = Sharpe_nd) )

plot(alpha, portfolio_mean2, type = "b", 
     main = "Portfolio returns (no default risk)")

plot(alpha, portfolio_var2, type = "b", 
     main = "Portfolio variance (no default risk)")

plot(alpha, Sharpe_nd, type = "b",
     xlab = "Alpha (proportion invested in Bonds)",
     ylab = "Sharpe Ratio",
     main = "Sharpe Ratio given No Default")

View(port.nd_summary)

