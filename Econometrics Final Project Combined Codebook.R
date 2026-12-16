# ECON Final Project

# Data Cleaning and Preparation
options(scipen = 999)
options(digits = 10)
#setwd("/Users/antoinettetorio/Downloads")

library(dplyr)
library(tidyr)
library(ggplot2)

# Import datasets
financing <- read.csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-21/financing_schemes.csv")
spending <- read.csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-21/health_spending.csv")

# View datasets
View(financing)
View(spending)

# Check dimensions
dim(financing)
dim(spending)

# Check column names
names(financing)
names(spending)

# Identify available indicators
unique(financing$indicator_code)
unique(spending$indicator_code)

# Check years
range(financing$year)
range(spending$year)

# Extract household out-of-pocket spending share
oop <- financing %>% filter(indicator_code == "hf3_che") %>% select(country_name, iso3_code, year, value) %>% rename(OOP = value)

View(oop)

# Extract total health expenditure
health <- spending %>%
  filter(indicator_code == "che_usd2023") %>%
  select(iso3_code, year, value) %>%
  rename(HealthSpending = value)

View(health)

# Merge datasets by country code and year
myData <- left_join(health, oop,
                    by = c("iso3_code", "year"))

# Restrict analysis period
myData <- myData %>%
  filter(year >= 2001 & year <= 2023)

View(myData)
summary(myData)
dim(myData)

# Check for missing values
colSums(is.na(myData))

# Check for duplicate country-year observations
sum(duplicated(myData[c("iso3_code", "year")]))

# Number of unique countries
length(unique(myData$iso3_code))

# Check for invalid OOP percentages
sum(myData$OOP < 0 | myData$OOP > 100)

# Check for nonpositive health spending
sum(myData$HealthSpending <= 0)

# Import World Bank data
worldbank <- read.csv("worldbank.csv",
                      na.strings = c("..", ""),
                      check.names = FALSE)

View(worldbank)
dim(worldbank)
names(worldbank)

# Keep relevant indicators
worldbank <- worldbank %>%
  filter(`Series Code` %in% c(
    "SP.DYN.LE00.IN",
    "SH.DYN.MORT",
    "SP.POP.TOTL",
    "NY.GDP.PCAP.PP.KD"
  ))

dim(worldbank)

# Reshape years into a single column
worldbank <- worldbank %>%
  pivot_longer(
    cols = starts_with("20"),
    names_to = "year",
    values_to = "value"
  )

# Convert year to numeric
worldbank$year <- as.integer(substr(worldbank$year, 1, 4))

# Keep relevant columns
worldbank <- worldbank %>%
  select(`Country Code`, year, `Series Code`, value)

# Reshape indicators into separate columns
worldbank <- worldbank %>%
  pivot_wider(
    names_from = `Series Code`,
    values_from = value
  )

# Rename variables
worldbank <- worldbank %>%
  rename(
    iso3_code = `Country Code`,
    LifeExpectancy = SP.DYN.LE00.IN,
    UnderFiveMortality = SH.DYN.MORT,
    Population = SP.POP.TOTL,
    GDPPerCapita = NY.GDP.PCAP.PP.KD
  )

View(worldbank)
dim(worldbank)
summary(worldbank)

# Merge datasets by country code and year
myData <- left_join(myData, worldbank,
                    by = c("iso3_code", "year"))

View(myData)
dim(myData)
summary(myData)

# Check for missing values
colSums(is.na(myData))

# Check for duplicate country-year observations
sum(duplicated(myData[c("iso3_code", "year")]))

# Check for nonpositive values
sum(myData$Population <= 0, na.rm = TRUE)
sum(myData$GDPPerCapita <= 0, na.rm = TRUE)
sum(myData$UnderFiveMortality <= 0, na.rm = TRUE)

# Check life expectancy values
summary(myData$LifeExpectancy)

# Identify countries with missing values
unique(myData$country_name[is.na(myData$LifeExpectancy)])
unique(myData$country_name[is.na(myData$UnderFiveMortality)])
unique(myData$country_name[is.na(myData$Population)])
unique(myData$country_name[is.na(myData$GDPPerCapita)])

# Examine unusually low life expectancy values
outliers <- filter(myData, LifeExpectancy < 40)
View(outliers)
# Unusually low life expectancy values are retained.
# A sensitivity analysis will be conducted during regression analysis.

# Remove observations with missing values
cleanData <- na.omit(myData)
# Removed 152 observations with missing values.
# Final sample contains 4,227 observations across 186 countries.
# Complete observations allow all models to use the same sample.

# Check dimensions
dim(cleanData)

# Check for remaining missing values
colSums(is.na(cleanData))

# Number of observations removed
nrow(myData) - nrow(cleanData)

# Number of unique countries
length(unique(cleanData$iso3_code))

# Calculate health spending per capita
cleanData$HealthSpendingPerCapita <- cleanData$HealthSpending / cleanData$Population

# Log transformations
cleanData$LogSpending <- log(cleanData$HealthSpendingPerCapita)
cleanData$LogGDP <- log(cleanData$GDPPerCapita)
cleanData$LogMortality <- log(cleanData$UnderFiveMortality)

# Review final dataset
View(cleanData)
summary(cleanData)
dim(cleanData)

# Check for invalid values after log transformations
sum(!is.finite(cleanData$LogSpending))
sum(!is.finite(cleanData$LogGDP))
sum(!is.finite(cleanData$LogMortality))

# Export final dataset
# write.csv(cleanData, "Final_Health_Data.csv", row.names = FALSE)

# dataset creation commented out for submission purposes.



# Data Visualizations and Regression Analysis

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
