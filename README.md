# General Insurance Pricing, Reserving & Stochastic Risk Models (R)

End-to-end actuarial and quantitative risk modelling suite in R covering general insurance frequency pricing, claims reserving, and stochastic credit/market simulation.

## Repository Contents
1. **`01_claims_pricing_glm_knn.R` — Insurance Pricing & Classification**
   - Poisson Generalized Linear Models (GLMs) with log-exposure offsets (`PolicyMonths`) for commercial property water damage frequency, evaluated via AIC/BIC, Chi-square ANOVA, overdispersion diagnostics, and incidence rate ratios.
   - Binary classification of home insurance claims comparing Logistic Regression (odds ratios) and tuned k-Nearest Neighbors (`k`-NN) using ROC curves, AUC, and threshold sensitivity analysis.
2. **`02_claims_reserving_chain_ladder.R` — Stochastic Claims Reserving**
   - Standard and inflation-adjusted Mack Chain Ladder run-off triangle reserving (`ChainLadder`), development-to-date emergence profiling, and ±2% future inflation stress testing.
3. **`03_monte_carlo_credit_market_risk.R` — Monte Carlo Credit & Portfolio Simulation**
   - 1,000-path discrete-time Markov chain credit rating migration model coupled with conditional bivariate bond and FTSE 100 equity log-returns (`quantmod`), evaluating 95% Value-at-Risk (VaR) and Sharpe ratios across portfolio allocations.
