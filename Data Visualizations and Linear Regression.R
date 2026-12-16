options(scipen = 999)
options(digits = 10)

myData <- read.csv("Final_Health_Data.csv")
myData

data2019 <- myData[myData$year == 2019, ]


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

model <- lm(LifeExpectancy ~ OOP10, data = myData)
summary(model)

model2 <- lm(LifeExpectancy ~ OOP10 + LogSpending + LogGDP + factor(year),data = myData)
summary(model2)

# Regress life expectancy on spending and GDP with country and year fixed effects
model3 <- lm(LifeExpectancy ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP + factor(iso3_code) + factor(year), data = myData)
summary(model3)

coef(model3)[c("log(OOPPerPerson)", "log(OtherPerPerson)", "LogGDP")]

# Uses model 3 specifications with UnderFiveMortality as the dependent variable
model4 <- lm(UnderFiveMortality ~ log(OOPPerPerson) + log(OtherPerPerson) + LogGDP + factor(iso3_code) + factor(year), data = myData)
summary(model4)
