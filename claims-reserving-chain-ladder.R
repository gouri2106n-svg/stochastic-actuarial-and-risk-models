#1. IMPORTING ALL DATA
# I have imported the package and the data needed to estimate the reserves
library(ChainLadder)
claim_amt <- read.csv("claim_amounts.csv")[ , 2:8]
inflation_rates <- read.csv("inflation_rates.csv")[ ,2]

#2. ESTIMATION OF RESERVES USING STANDARD CHAIN LADDER 
# I converted the incremental claim amounts to cumulative amounts and 
# used this data to estimate the reserves using the MackChainLadder function.
# Then, I converted the cumulative complete run-off triangle back to an
# incremental version and picked out the Total reserves from the 
# summary of the results
(cum.tri <- incr2cum(claim_amt))
fit <- MackChainLadder(cum.tri, est.sigma ="Mack")

(std_clm <- cum2incr(fit$FullTriangle))
fit$f
sum <- summary(fit)
tr <- round(sum$Totals[4,], 3)

paste("The Estimated Total Reserves is", tr , "(in thousands of pounds)")

#3&4. PERCENTAGE OF ESTIMATED ULTIMATE CLAIMS THAT HAVE EMERGED
# The percentage of estimated ultimate claims that have emerged in each 
# accident year can be calculated by dividing the latest claims (from that
# year) by the Ultimate claims. This can be found in the summary of our
# results under the column "Dev.To.Date"
sumt <- sum$ByOrigin
pp <- data.frame(col1 = c(2019:2025),
           col2 = c(sumt$Dev.To.Date*100))
colnames(pp) <- c("Accident Year", "Claims emerged (%)")
View(pp)
plot(pp, 
     ylim = c(0,100),
     type = "b", 
     main = "Percentage of claims emerged for different Accident Years")

#5. ESTIMATION OF RESERVES USING INFLATION ADJUSTED CHAIN LADDER METHOD
# Using the historical inflation rates provided, I created a vector of the
# product of the different rates that would then be multiplied by the
# claim amounts to adjust for inflation. Each diagonal of the data corresponds
# to claim payments made in different years. To help with adjusting for 
# inflation diagonally, I created a matrix where each element was the sum of its
# row and column numbers -1. This helped me to then apply the appropriate 
# inflation rates for different years. Using the inflation adjusted data,
# I used the same function as above to estimate the reserves

ir1 <- c(inflation_rates, 0)
ir2 <- c()
for(i in 1:7){
  ir2[i] <- 1+ ir1[i]
}

ir <- c()
for(i in 1:7){
  ir[i] <- prod(ir2[i:7])
}

index <- matrix(0, nrow = 7, ncol = 7)
for(i in 1:7){
  index[row(cum.tri) + col(cum.tri) == i] <- i-1
  index[row(cum.tri) + col(cum.tri) > i] <- 7
}
index
ir[index]

(inf_adj <- claim_amt * ir[index])

(inf_adj.tri <- incr2cum(inf_adj))
fit2 <- MackChainLadder(inf_adj.tri, est.sigma ="Mack")

(inf_clm <- cum2incr(fit2$FullTriangle))
(sum2 <- summary(fit2))
(tr2 <- sum2$Totals[4,])

# With the complete incremental run-off triangle, I also adjusted the future 
# amounts for inflation (which was estimated to be the mean of historical 
# inflation rates)
future_ir <- mean(inflation_rates)
for(i in 9:14){
  inf_clm[row(cum.tri) + col(cum.tri) == i] <- inf_clm[row(cum.tri) + col(cum.tri) == i] * (1+future_ir)^(i-8)
}
inf_clm

inf_totalreserve <- (sum(inf_clm[row(inf_clm) + col(inf_clm) > 8]))

paste("The Estimated Inflation adjusted Total Reserves is", round(inf_totalreserve, 3))

#7. RECALCULATION OF INFLATION ADJUSTED RESERVES AFTER ADJUSTING FUTURE
# INFLATION RATES BY +/- 2%
# The run-off triangles are recalculated by adjusting for +/- 2% in a 
# similar way as seen above
(future_ir1 <- 1+(future_ir - 0.02))

(inf_clm1 <- cum2incr(fit2$FullTriangle))
for(i in 9:14){
  inf_clm1[row(cum.tri) + col(cum.tri) == i] <- inf_clm1[row(cum.tri) + col(cum.tri) == i] * (future_ir1)^(i-8)
}
View(inf_clm1)

inf_totalreserve1 <- (sum(inf_clm1[row(inf_clm1) + col(inf_clm1) > 8]))

(future_ir2 <- 1+(future_ir + 0.02))

(inf_clm2 <- cum2incr(fit2$FullTriangle))
for(i in 9:14){
  inf_clm2[row(cum.tri) + col(cum.tri) == i] <- inf_clm2[row(cum.tri) + col(cum.tri) == i] * (future_ir2)^(i-8)
}
View(inf_clm2)

inf_totalreserve2 <- (sum(inf_clm2[row(inf_clm1) + col(inf_clm1) > 8]))

inf_tr <- data.frame(col1 = round(inf_totalreserve1,3),
                 col2 = round(inf_totalreserve2,3))
colnames(inf_tr) <- c("Future Inflation - 2%", "Future Inflation + 2%")
View(inf_tr)
paste("The Recalculated values of the Inflation adjusted Total Reserves accounting for +/- 2%  is", inf_tr[1], "&", inf_tr[2])

