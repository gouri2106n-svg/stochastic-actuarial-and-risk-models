install.packages("kableExtra")

# HELPER FUNCTION : CHARACTER-TO-FACTOR CONVERSION
chr2fac <- function(data){
  for(col in names(data)){
    if(is.character(data[[col]])){
      data[[col]] <- as.factor(data[[col]])
    }
    
  }
  return(data)
}

# ==============================================================================
# PART I - GLM for Water Damage Claims In Commercial Properties
# ==============================================================================

# --- 1. IMPORTING & PREPARING DATA ---
#loading the required packages to run the code
library(ggplot2)
library(dplyr)
library(readr)

pwd <- read_csv("property_water_damage.csv")

#Changing the structure of the characters to a factor for easier evaluation
pwd <- chr2fac(pwd)
pwd$ConstructionEra <- factor(pwd$ConstructionEra, 
                              levels = c("Pre1990", "1990-1999", "2000-2009", "2010+"))

str(pwd)

#defining the rate of claims for each property
pwd$ClaimRate <- pwd$WaterDamageClaims/pwd$PolicyMonths

summary(pwd)

ggplot(pwd, aes(x = PropertyType, y = ClaimRate, color = ConstructionEra)) +
  geom_point() +
  labs(title = "Scatter plot of Property Type vs. Claim Rate by Construction Era",
       x = "Property Type", y = "Claim Rate") +
  theme_minimal()

# --- 2. EXPLORATORY DATA ANALYSIS & SUMMARY TABLES ---
# Created a function to help with summarising total policy months, total claims, 
# and claim rates for each category (property type, construction era, and 
# observation period)
summary_type <- function(data, col_name, label_name = col_name){
  type <- levels(data[[col_name]])
  
  total_pol <- numeric(length(type))
  total_claims <- numeric(length(type))
  
  for(i in 1:length(type)){
    total_pol[i] <- sum(data$PolicyMonths[data[[col_name]] == type[i]])
    total_claims[i] <- sum(data$WaterDamageClaims[data[[col_name]] == type[i]])
  }
  
  summ <- data.frame(
    Category = type,
    "Total Policy Months" = total_pol,
    "Total Claims" = total_claims,
    "Claim Rate" = total_claims/total_pol,
    check.names = FALSE
  )
  
  names(summ)[1] <- label_name
  summ <- summ[order(summ$'Claim Rate', decreasing = TRUE), ]
  rownames(summ) <- NULL
  return(summ)
} 

prop_sum <- summary_type(pwd, "PropertyType", "Property Type")
const_sum <- summary_type(pwd, "ConstructionEra", "Construction Era")
obs_sum <- summary_type(pwd, "ObservationPeriod", "Observation Period")


# Box Plot
ggplot(pwd, aes(x = PropertyType, y = ClaimRate)) +
  geom_boxplot(color = "purple") +
  labs(title = "Box plot of Claim Rates by Property Type",
       x = "Property Type", y = "Claim Rates") +
  theme_minimal()

# --- 3. FITTING & COMPARING POISSON GLMS ---
# Fitting a poisson glm model to the data. I tried 6 different varieties 
# ranging from a full model to other models that looked more closely at 
# certain explanatory variables. Since expected no. of claims is proportional to 
# exposure, log(PolicyMonths) is added as an offset
model1 <- glm(WaterDamageClaims ~ PropertyType + ConstructionEra + 
                ObservationPeriod + offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model1)
anova(model1, test = "Chisq")

model2 <- glm(WaterDamageClaims ~ PropertyType + ConstructionEra + 
                offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model2)
anova(model2, test = "Chisq")

model3 <- glm(WaterDamageClaims ~ PropertyType + ObservationPeriod*ConstructionEra 
              + offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model3)
anova(model3, test = "Chisq")

model4 <- glm(WaterDamageClaims ~ PropertyType*ObservationPeriod + 
                ConstructionEra + offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model4)
anova(model4, test = "Chisq")


model5 <- glm(WaterDamageClaims ~ PropertyType*ConstructionEra + 
                ObservationPeriod + offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model5)
anova(model5, test = "Chisq")

model6 <- glm(WaterDamageClaims ~ PropertyType*ObservationPeriod*ConstructionEra 
              + offset(log(PolicyMonths)), 
              data = pwd, family = poisson(link = "log"))
summary(model6)
anova(model6, test = "Chisq")

# --- 4. MODEL DIAGNOSTICS, SELECTION & INCIDENCE RATE RATIOS ---

aic <- AIC(model1, model2, model3)
bic <- BIC(model1, model2, model3)

# Comparison of model diagnostic metrics
CompTable <- data.frame(
  Model = c("Model 1", "Model 2", "Model 3"),
  Resid_df = c(model1$df.residual, model2$df.residual, model3$df.residual),
  Resid_dev = c(model1$deviance, model2$deviance, model3$deviance),
  Aic = aic$AIC,
  Bic = bic$BIC
)

# Log claim rates exponentiated for easier analysis and comparison
exp(cbind(RateRatio = coef(model1), confint(model1)))

# Overdispersion check
model1$deviance / model1$df.residual

par(mfrow = c(2,2))
plot(model1)

# ==============================================================================
# PART II - HOME INSURANCE CLAIMS CLASSIFICATION (LOGISTIC REGRESSION VS. K-NN)
# ==============================================================================

# --- 1. IMPORTING DATA & TRAIN/TEST SPLIT ---
#loading the packages required 
library(ROCR)
library(DMwR2)

home_claim_data <- read_csv("home_claim_data.csv")

# Conversion of data
hc_data <- chr2fac(home_claim_data) 
hc_data$SecurityAlarm <- as.factor(hc_data$SecurityAlarm)
hc_data$y <- as.factor(hc_data$y)
summary(hc_data) #remove

# Dividing the data set into training and test data
set.seed(15) #used for the purpose of replicating the same output
indexes = sample(1:nrow(hc_data), size = 0.7 * nrow(hc_data)) 
train_data <- hc_data[indexes, ] 
test_data <- hc_data[-indexes, ]

# --- 2. LOGISTIC REGRESSION MODELLING & ODDS RATIOS ---
# Building a model using logistic regression. Tried 4 different model 
# specifications ranging from a full model to reduced models (created based on
# significance of different variables).
hmodel1 <- glm(y ~ ., family = binomial, data = train_data)
summary(hmodel1) 

hmodel2 <- glm(y ~ PropertyAge + PropertyType + SecurityAlarm 
               + ClaimFreeYears + PriorClaims + SumInsured, family = binomial,
               data = train_data)
summary(hmodel2)

hmodel3 <- glm(y ~ PropertyAge + Region + PropertyType + SecurityAlarm 
               + ClaimFreeYears + PriorClaims + SumInsured, family = binomial, 
               data = train_data)
summary(hmodel3)

hmodel4 <- glm(y ~ PropertyAge + Region + SecurityAlarm 
               + ClaimFreeYears + PriorClaims + SumInsured, family = binomial, 
               data = train_data)
summary(hmodel4)

AIC(hmodel1, hmodel2, hmodel3, hmodel4)
BIC(hmodel1, hmodel2, hmodel3, hmodel4)

anova(hmodel4, hmodel1, test = "Chisq")
# Odds Ratios and 95% Confidence Intervals
exp(cbind(OR = coef(hmodel4), confint(hmodel4)))

# --- 3. LOGISTIC REGRESSION OUT-OF-SAMPLE EVALUATION ---
# Predictions of the claim probabilities under Logistic Regression
pvalues <- predict(hmodel4, test_data, type = "response")
summary(pvalues)

# Function created to help with evaluating forecast performance for different
# models
forecast_eval <- function(testdata, pval, modelname, threshold = c(0.5, 0.2, 0.1)){
  et <- data.frame(
    Model = modelname,
    Threshold = threshold,
    TPR = numeric(length(threshold)),
    FPR = numeric(length(threshold)),
    Specificity = numeric(length(threshold))
  )
  
  for(i in 1:length(threshold)){
    thresh <- ifelse(pval > threshold[i], 1, 0)
    
    et$TPR[i] <- sum(thresh==1 & testdata$y==1)/ sum(testdata$y==1)
    et$FPR[i] <- sum(thresh==1 & testdata$y==0)/ sum(testdata$y==0)
    et$Specificity[i] <- 1 - (sum(thresh==1 & testdata$y==0)/ sum(testdata$y==0))
  }
  return(et)
}

# Evaluation of forecast performance under Logistic Regression
glm_forecast <- forecast_eval(test_data, pvalues, "Logistic Regression") 
fpr_glm <- glm_forecast$FPR[2:3]
tpr_glm <- glm_forecast$TPR[2:3]

# --- 4. K-NEAREST NEIGHBORS (K-NN) TUNING & PREDICTION ---
# Dummy variables created for k-NN evaluation. Certain variables have been 
# converted into binary data to help with measuring Euclidean distances
hc_data2 <- as.data.frame(model.matrix(y ~ PropertyAge + Region + SecurityAlarm 
                                       + ClaimFreeYears + PriorClaims + 
                         SumInsured, data = hc_data)[, -1])

train2 <- hc_data2[indexes, ]
test2 <- hc_data2[-indexes, ]

# Add y back to the train and tests datasets created for knn
train2$y <- train_data$y
test2$y <- test_data$y

# Running a loop to estimate most appropriate value of "k"
kval <- c(5,11,21,31,51,71)
auc_val <- numeric(length(kval))

for(i in 1:length(kval)){
  result_chk <- kNN(y ~ ., train2, test2,
                    stand = TRUE, k = kval[i],
                    prob = TRUE)
  p_chk <- attr(result_chk, "prob")
  p_chk[result_chk == 0] <- 1 - p_chk[result_chk == 0]
  auc_val[i] <- performance(prediction(p_chk, test2$y), "auc")@y.values[[1]]
}
data.frame(k = kval, AUC = auc_val)
best_k <- kval[which.max(auc_val)]

results <- kNN(y ~ . , train2, test2, 
               stand = TRUE, k = best_k, prob=TRUE)

# Predictions of the claim probabilities under k-NN
pvalues2 <- attr(results, "prob")
summary(pvalues2)

pvalues2[results == 0] <- 1- pvalues2[results == 0]
summary(pvalues2)

# --- 5. MODEL COMPARISON & ROC CURVE ANALYSIS ---
# Evaluation of forecast performance under k-NN
knn_forecast <- forecast_eval(test2, pvalues2, "k-NN") 
fpr_knn <- knn_forecast$FPR[2:3]
tpr_knn <- knn_forecast$TPR[2:3]

eval_comp <- rbind(glm_forecast,knn_forecast)

pred <- prediction(pvalues, test_data$y)
perf <- performance(pred, "tpr", "fpr")

pred2 <- prediction(pvalues2, test2$y)
perf2 <- performance(pred2, "tpr", "fpr")
glm_auc <- performance(pred, "auc")@y.values[[1]]
knn_auc <- performance(pred2, "auc")@y.values[[1]]

par(mfrow = c(1,1))
plot(perf, col = "blue", main = "ROC Curve Comparison")
plot(perf2, col = "darkorange", add = TRUE)
abline(0, 1, lty = 2, col = "black")

# Highlighting t = 0.20 and t = 0.10 operating points on both ROC curves
points(fpr_glm, tpr_glm, pch = 19, col = "blue")
points(fpr_knn, tpr_knn, pch = 19, col = "darkorange")

legend("bottomright",
       legend = c("Logistic Regression", "k-NN"),
       col = c("blue", "darkorange"),
       lty = c(1,1), bty = "n")
