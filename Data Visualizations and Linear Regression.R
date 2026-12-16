# Setup and libraries
options(scipen = 999)
options(digits = 10)

library(sandwich)
library(lmtest)
library(modelsummary)
library(car)

# Data loading and variable creation
myData <- read.csv("Final_Health_Data.csv")

myData$IncomeGroup <- factor(myData$IncomeGroup,
                             levels = c("Low", "Lower-Middle", "Upper-Middle", "High"))

data2019 <- myData[myData$year == 2019, ]

# Exploratory Plots
# 1. Distribution of OOP spending
hist(data2019$OOP,
     col = "lightblue", border = "white",
     main = "OOP Spending Share",
     xlab = "OOP (% of health spending)")

# 2. OOP and life expectancy
plot(data2019$OOP, data2019$LifeExpectancy,
     pch = 19, col = "steelblue",
     main = "OOP and Life Expectancy",
     xlab = "OOP (% of health spending)",
     ylab = "Life expectancy (years)")

# 3. Health spending and life expectancy
plot(data2019$LogSpending, data2019$LifeExpectancy,
     pch = 19, col = "darkgreen",
     main = "Spending and Life Expectancy",
     xlab = "Log health spending per person",
     ylab = "Life expectancy (years)")

# 4. OOP and under-five mortality
plot(data2019$OOP, data2019$UnderFiveMortality,
     pch = 19, col = "darkorange",
     main = "OOP and Child Mortality",
     xlab = "OOP (% of health spending)",
     ylab = "Under-five mortality per 1,000 live births")


myData$OOP10 <- myData$OOP / 10

# Split total health spending per person between "Out of Pocket" and "Other" spending
myData$OOPPerPerson <- myData$HealthSpendingPerCapita * myData$OOP / 100
myData$OtherPerPerson <- myData$HealthSpendingPerCapita - myData$OOPPerPerson

# Models
model <- lm(LifeExpectancy ~ OOP10, data = myData)

model2 <- lm(LifeExpectancy ~ OOP10 + LogSpending + LogGDP + factor(year),data = myData)

model2b <- lm(LifeExpectancy ~ OOP10 + LogSpending + LogGDP + IncomeGroup + factor(year), data = myData)

# Regress life expectancy on spending and GDP with country and year fixed effects
model3 <- lm(LifeExpectancy ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP + factor(iso3_code) + factor(year), data = myData)

# model 3 specifications with log under-five mortality (LogMortality) as the dependent variable
model4 <- lm(LogMortality ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP +
               factor(iso3_code) + factor(year), data = myData)

coeftest(model4, vcov = vcovCL(model4, cluster = ~iso3_code))[
  c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP"), ]

model5 <- lm(LifeExpectancy ~ log(OOPPerPerson)*IncomeGroup + log(OtherPerPerson) + LogGDP +
               factor(iso3_code) + factor(year), data = myData)

# Robustness checks
myData_trim <- myData[myData$LifeExpectancy >= 40, ]

model3_trim <- lm(LifeExpectancy ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP +
                    factor(iso3_code) + factor(year), data = myData_trim)

# Compare to the full-sample model
coef(model3)[c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP")]
coef(model3_trim)[c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP")]

<<<<<<< HEAD
# Clustered Results
coeftest(model3, vcov = vcovCL(model3, cluster = ~iso3_code))[
  c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP"), ]

models <- list(
  "Simple"        = model,
  "Controls"      = model2,
  "+Income Group" = model2b,
  "Life Exp. FE"  = model3,
  "Log Mortality FE" = model4,
  "Interaction"   = model5
)

modelsummary(
  models,
  vcov = ~iso3_code,                 # clustered by country
  coef_map = c(
    "OOP10"               = "OOP share (per 10 pts)",
    "LogSpending"         = "Log health spending per person",
    "log(OOPPerPerson)"   = "Log OOP spending per person",
    "log(OtherPerPerson)" = "Log other spending per person",
    "LogGDP"              = "Log GDP per capita"
  ),
  gof_map = c("nobs", "r.squared", "adj.r.squared"),
  stars = TRUE,
  title = "Health financing and population health (SEs clustered by country)",
  notes = "Life Exp. FE, Log Mortality FE and Interaction include country and year fixed effects. Interaction terms with income group are not shown. Log Mortality FE uses log under-five mortality as the outcome.",
  output = "results_table.html"
)

linearHypothesis(model3, "log(OOPPerPerson) = log(OtherPerPerson)",
                 vcov = vcovCL(model3, cluster = ~iso3_code))

coeftest(model4, vcov = vcovCL(model4, cluster = ~iso3_code))[c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP"), ]
coeftest(model5, vcov = vcovCL(model5, cluster = ~iso3_code))[grep("OOPPerPerson", rownames(coef(summary(model5)))), ]

b <- coef(model5)[!is.na(coef(model5))]
V <- vcovCL(model5, cluster = ~iso3_code)[names(b), names(b)]
k <- grep("OOPPerPerson", names(b), value = TRUE)   # main effect + 3 interactions

grp <- c("Low", "Lower-Middle", "Upper-Middle", "High")
out <- t(sapply(1:4, function(i) {
  L <- setNames(numeric(length(b)), names(b))
  L[k[1]] <- 1
  if (i > 1) L[k[i]] <- 1
  est <- sum(L * b)
  se  <- sqrt(as.numeric(t(L) %*% V %*% L))
  c(Estimate = est, SE = se, p = 2 * pnorm(-abs(est / se)))
}))
rownames(out) <- grp
round(out, 3)
=======
# Uses model 3 specifications with UnderFiveMortality as the dependent variable
model4 <- lm(UnderFiveMortality ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP + factor(iso3_code) + factor(year), data = myData)
summary(model4)
>>>>>>> 17f583b3dc9f9983c8ebbf9d78ad1be05d078385
