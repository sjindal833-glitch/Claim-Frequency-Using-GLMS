# ------------------------------------------------------------------------------
# HEALTH INSURANCE CLAIMS DATASET 5000 OBSERVATIONS
# ------------------------------------------------------------------------------

set.seed(123)

n <- 5000

# Policy ID
Policy_ID <- 100001:(100000 + n)

# Age
Age <- sample(18:80, n, replace = TRUE)

# Gender
Gender <- sample(c("Male", "Female"),n,replace = TRUE,
                 prob = c(0.55, 0.45))

# Occupation
Occupation <- sample(c("Salaried", "Self_Employed", "Student", "Retired"),
  n,replace = TRUE,prob = c(0.50, 0.25, 0.15, 0.10))

# BMI
BMI <- round(rnorm(n, mean = 26, sd = 4),1)
BMI[BMI < 18] <- 18
BMI[BMI > 40] <- 40

# Smoking Status
Smoking_Status <- sample(c("Yes","No"),n,replace = TRUE,
  prob = c(0.25,0.75))

# Chronic Illness
Chronic_Illness <- sample(c("Yes","No"),n,replace = TRUE,
  prob = c(0.20,0.80))

# Previous Claims
Previous_Claims <- sample(0:5,n,replace = TRUE,
  prob = c(0.45,0.25,0.15,0.08,0.05,0.02))

# Medication Count
Medication_Count <- sample(0:8,n,replace = TRUE,
  prob = c(0.30,0.20,0.15,0.10,0.08,0.06,0.05,0.04,0.02))

# Policy Tenure
Policy_Tenure <- sample(1:15, n, replace = TRUE)

# Sum Insured
Sum_Insured <- sample(c(300000,500000,700000,1000000,1500000),
  n,replace = TRUE,prob = c(0.20,0.35,0.20,0.15,0.10))

# Exposure
Exposure <- rep(1,n)

# ------------------------------------------------------------------------------
# GENERATE CLAIM FREQUENCY
# ------------------------------------------------------------------------------

log_lambda <- -1.8 +0.015*(Age - 40) +0.35*(Smoking_Status == "Yes") +
  0.45*(Chronic_Illness == "Yes") +0.22*Previous_Claims +
  0.08*Medication_Count +0.01*(BMI - 25)

lambda <- exp(log_lambda)

Claim_Count <- rpois(n, lambda)

# ------------------------------------------------------------------------------
# FINAL DATASET
# ------------------------------------------------------------------------------

claims_data <- data.frame(Policy_ID,Age,Gender,Occupation,BMI,Smoking_Status,
  Chronic_Illness,Previous_Claims,Medication_Count,Policy_Tenure,Sum_Insured,
  Exposure,Claim_Count)

# View first rows
head(claims_data)

# Save CSV
write.csv(claims_data,"Health_Insurance_Claims_5000.csv",
  row.names = FALSE)

# Dataset dimensions
dim(claims_data)

# Summary
summary(claims_data)

## CREATING GLM MODEL-----------------------------------------------------------

glm_poisson <- glm(Claim_Count ~ Age +Gender +Occupation +BMI +Smoking_Status +
    Chronic_Illness +Previous_Claims +Medication_Count +Policy_Tenure +
    Sum_Insured,family = poisson(link = "log"),data = claims_data)

summary(glm_poisson)


## Step 1: Generate and Validate the Data-set------------------------------------
dim(claims_data)

summary(claims_data)


## Step 2 : Performing EDA------------------------------------------------------

str(claims_data)

# CLAIM COUNT DISTRIBUTION
barplot(table(claims_data$Claim_Count),
        main="Claim Count Distribution",
        xlab="Number of Claims",
        ylab="Frequency",
        col="skyblue")


#Age Distribution 
boxplot(claims_data$Age,
        main="Age Distribution",col="pink")


#SMOKING STATUS
pie(table(claims_data$Smoking_Status),
    main="Smoking Status")

#CHRONIC ILLNESS
table(claims_data$Chronic_Illness)

barplot(table(claims_data$Chronic_Illness),main = "Chronic Illness",
        col = c("lightgreen","red"))

#OCCUPATION DISTRIBUTION
barplot(table(claims_data$Occupation),
        horiz=FALSE,
        col=rainbow(4),
        main="Occupation Distribution")

#Claim Count By Smoking Status 
claim_smoking <- table(claims_data$Smoking_Status,
                       claims_data$Claim_Count)

barplot(claim_smoking,
        col = rainbow(ncol(claim_smoking)),
        main = "Distribution of Claim Counts by Smoking Status",
        xlab = "Smoking Status",
        ylab = "Number of Policyholders")

legend("topright",
       legend = colnames(claim_smoking),
       fill = rainbow(ncol(claim_smoking)),
       title = "Claim Count")

#Claim Count By Illness 
mean_claim_illness <- aggregate(Claim_Count ~ Chronic_Illness,
                                data = claims_data,
                                mean)

barplot(mean_claim_illness$Claim_Count,
        names.arg = mean_claim_illness$Chronic_Illness,
        col = c("lightgreen", "red"),
        ylim = c(0, max(mean_claim_illness$Claim_Count) + 0.2),
        main = "Average Claim Frequency by Chronic Illness",
        xlab = "Chronic Illness",
        ylab = "Average Claim Count")

#Age Vs Claim Count 

plot(claims_data$Age,
     claims_data$Claim_Count,
     pch=16,
     col="blue",
     main="Age vs Claim Count",
     xlab="Age",
     ylab="Claim Count")


## Step 3: Calculate Claim Frequency--------------------------------------------

#Average Claim Frequency
mean_claim_frequency <- mean(claims_data$Claim_Count)

mean_claim_frequency

## Step 4: Convert Variables to Factors-----------------------------------------

claims_data$Gender <- as.factor(claims_data$Gender)

claims_data$Occupation <- as.factor(claims_data$Occupation)

claims_data$Smoking_Status <- as.factor(claims_data$Smoking_Status)

claims_data$Chronic_Illness <- as.factor(claims_data$Chronic_Illness)

## Step 5: Split Data into Training and Testing Sets----------------------------

set.seed(123)

train_index <- sample(1:nrow(claims_data),0.8*nrow(claims_data))

train <- claims_data[train_index,]

test <- claims_data[-train_index,]

length(train$Claim_Count)
length(test$Claim_Count)


## Step 6: Fit the Poisson GLM--------------------------------------------------
glm_poisson <- glm(Claim_Count ~ Age +Gender +Occupation +BMI +Smoking_Status +
    Chronic_Illness +Previous_Claims +Medication_Count +Policy_Tenure +
    Sum_Insured,family = poisson(link = "log"),data = train)

summary(glm_poisson)


## Step 7: Interpret Results----------------------------------------------------

#Extracting the coefficients
coef(glm_poisson)

#Calculate Incidence Rate Ratios (IRR)
exp(coef(glm_poisson))

#Create a Results Table
results_table <- data.frame(Coefficient = coef(glm_poisson),
          IRR = exp(coef(glm_poisson)))

round(results_table, 4)

#Obtain p-values
coef_table <- summary(glm_poisson)$coefficients

coef_table

#Create a Complete Interpretation Table
final_results <- data.frame(Estimate = coef(glm_poisson),
  IRR = exp(coef(glm_poisson)),P_Value = summary(glm_poisson)$coefficients[,4])

round(final_results, 4)

#Extract Significant Variables Only
CI <- exp(confint(glm_poisson))

CI

#Export Results to Excel/CSV
write.csv(final_results,"GLM_Results.csv",row.names = TRUE)


## Step 8: Check Overdispersion-------------------------------------------------

dispersion <- sum(residuals(glm_poisson,type="pearson")^2) /
  glm_poisson$df.residual

dispersion

#INTERPREATION ~~ POISSON MODEL IS OK


##Step 9: Fit Negative Binomial Model-------------------------------------------

library(MASS)

glm_nb <- glm.nb(Claim_Count ~ Age +Gender +Occupation +BMI +Smoking_Status +
    Chronic_Illness +Previous_Claims +Medication_Count +Policy_Tenure +
    Sum_Insured,data = train)

summary(glm_nb)


## Step 10: Compare Models------------------------------------------------------

AIC(glm_poisson)
AIC(glm_nb)

#MODEL WITH NEGATIVE BINOMIAL IS BETTER AS IT HAS LOW AIC.


##Step 11: Predict Claim Frequency----------------------------------------------

pred <- predict(glm_poisson,newdata = test,type = "response")

head(pred)


#Step 12 :Model Validation
plot(test$Claim_Count,pred,pch = 16,col = "blue",xlab = "Actual Claims",
     ylab = "Predicted Claims",main = "Actual vs Predicted Claims")


