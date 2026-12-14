options(scipen = 999)
options(digits = 10)

myData <- read.csv("Final_Health_Data.csv")
myData

myData$OOP10 = myData$OOP / 10

model <- lm(LifeExpectancy ~ OOP10, data = myData)
summary(model)

model2 <- lm(LifeExpectancy ~ OOP10 + LogSpending + LogGDP + factor(year),data = myData)
summary(model2)
