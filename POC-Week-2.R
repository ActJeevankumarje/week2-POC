# 1. Create data frame "dfCountries", load countries population file in it.
dfCountries <- read.csv("Countries Population.csv")
head(dfCountries)
nrow(dfCountries)
# deleting NA column
sum(is.na(dfCountries$X))
sum(is.na(dfCountries$X.1))
dfCountries$X <- NULL
dfCountries$X.1 <- NULL

# 2. Sort countries according to their population in ascending and descending order
# acsending
library(dplyr)
sorted_asc <- arrange(dfCountries, dfCountries$Total.Population.2017)
head(sorted_asc)

sorted_desc <- arrange(dfCountries, desc(dfCountries$Total.Population.2017))
head(sorted_desc)

# 3. A vector of countries with population more than 10000000
countries_above_10M <- filter(dfCountries, dfCountries$Total.Population.2017 > 10000000)
countries_above_10M$Country.Name
length(countries_above_10M$Country.Name)

# 4. Create a dataframe "dfBigAndSmall" that has countries with population greater than 10M and less than 2M.
dfBigAndSmall <- filter(dfCountries,dfCountries$Total.Population.2017 > 10000000 | dfCountries$Total.Population.2017 < 2000000)
length(dfBigAndSmall)
#verification by finding >2m and <10M -> 0 rows
filter(dfBigAndSmall, dfBigAndSmall$Total.Population.2017 < 10000000 & dfBigAndSmall$Total.Population.2017 > 2000000)

# 5. Create levels of income group from dataset "Countries region mapping" levels: Low, Lower mid, Upper mid, High
library(readxl)
dfCountriesRegionMapping <- read_excel("Countries Region Mapping.xlsx")
head(dfCountriesRegionMapping)

distinct(dfCountriesRegionMapping, dfCountriesRegionMapping$IncomeGroup)
renameIncomeGroup <- function(incomeClass) {
  if (incomeClass == "High income")
    return("High")
  if (incomeClass == "Low income")
    return("Low")
  if (incomeClass == "Lower middle income")
    return("Lower Mid")
  if (incomeClass == "Upper middle income")
    return("Upper Mid")
  
}

result <- sapply(dfCountriesRegionMapping$IncomeGroup, FUN=renameIncomeGroup)
dfCountriesRegionMapping$IncomeGroup <- result
dfCountriesRegionMapping
# rename(dfCountriesRegionMapping, levelsOfIncome = IncomeGroup)

# 6. Merge the 3 datasets attached into 1 dataframe : "dfCountryMaster"
############# REFERENCE ###############################################
# dfCountriesIndicators <- read.csv("Countries Indicators.csv")
# head(dfCountriesIndicators)
# colnames(dfCountriesIndicators)
# sum(is.na(dfCountriesIndicators$X))
# sum(is.na(dfCountriesIndicators$X.1))
# # deleting X and X.1, since all values are NULL
# dfCountriesIndicators$X <- NULL
# dfCountriesIndicators$X.1 <- NULL
# 
# nrow(dfCountries)
# nrow(dfCountriesIndicators)
# nrow(dfCountriesRegionMapping)
# 
# colnames(dfCountries)
# sum(is.na(dfCountries$X))
# sum(is.na(dfCountries$X.1))
# # deleting X and X.1, since all values are NULL
# dfCountries$X <- NULL
# dfCountries$X.1 <- NULL
# 
# #padding dfCountries
# padding_df <- as.data.frame(
#   matrix(NA, nrow = 22, ncol = ncol(dfCountries))
# )
# colnames(padding_df) <- colnames(dfCountries)
# dfCountries <- rbind(dfCountries, padding_df)
# nrow(dfCountries)
# 
# #padding dfCountriesRegionmapping
# padding_df <- as.data.frame(
#   matrix(NA, nrow = 25, ncol = ncol(dfCountriesRegionMapping))
# )
# colnames(padding_df) <- colnames(dfCountriesRegionMapping)
# dfCountriesRegionMapping <- rbind(dfCountriesRegionMapping, padding_df)
# nrow(dfCountriesRegionMapping)
# 
# dfCountriesIndicators <- rename(dfCountriesIndicators, Country.Code = CountryCode)
# 
# dfCountryMaster <- cbind(dfCountries, dfCountriesIndicators, dfCountriesRegionMapping)
# head(dfCountryMaster)
###########################################################################
dfCountriesIndicators <- read.csv("Countries Indicators.csv")
nrow(dfCountriesIndicators)
sum(is.na(dfCountriesIndicators$X))
sum(is.na(dfCountriesIndicators$X.1))
dfCountriesIndicators$X <- NULL
dfCountriesIndicators$X.1 <- NULL

dfCountryMaster_temp <- full_join(dfCountriesRegionMapping, dfCountriesIndicators, by="Country.Code")
dfCountryMaster <- full_join(dfCountryMaster_temp, dfCountries, by="Country.Code")
head(dfCountryMaster)
nrow(dfCountryMaster)

# 7. Summarize dfCountryMaster countries by region.
summarise_by_region <- dfCountryMaster %>% group_by(Region) %>% summarise(country_count=n_distinct(Country.Name))
print(head(summarise_by_region))
nrow(summarise_by_region)

# 8. Summarize dfCountryMaster countries by region and income group.
summarise_by_region_and_IncomeGroup <- dfCountryMaster %>% group_by(Region, IncomeGroup) %>% summarise(country_count = n_distinct(Country.Name)) 
print(head(summarise_by_region_and_IncomeGroup))
nrow(summarise_by_region_and_IncomeGroup)

# 9. Summarize dfCountryMaster countries by region. Result to have the following columns in it.
# Number of countries.
# Total population in millions.
# Average of GDP per capita
# Countries with low income.
# Median GDP per capita
# minimum and maximum mortality rate under 5.

dfCountryMaster$GDP.per.capita.2017 <- gsub(",", "", dfCountryMaster$GDP.per.capita.2017)
dfCountryMaster$GDP.per.capita.2017 <- sapply(dfCountryMaster$GDP.per.capita.2017, FUN = as.numeric)

summarize_region <- dfCountryMaster %>% group_by(Region) %>% summarise(
  ncountries=n_distinct(Country.Name), 
  totalPopulation=sum(Total.Population.2017, na.rm = TRUE), 
  avgGDPperCapita=mean(GDP.per.capita.2017, na.rm=TRUE), 
  lowIncomeCountries = sum(IncomeGroup == "Low", na.rm = TRUE),
  medianGDP.perCapita =  median(GDP.per.capita.2017, na.rm=TRUE), 
  min.mortalityRate = min(Under.5.Mortality.Rate.2017, na.rm = TRUE), 
  max.MortalityRate=max(Under.5.Mortality.Rate.2017, na.rm = TRUE)
  )

print(summarize_region)

# 10. Write the above result in csv.
write.csv(summarize_region, "summary.csv")

# 11. Histogram of gdp per capita
library(ggplot2)
library(ggthemes)
pl <- ggplot(dfCountryMaster, aes(x=GDP.per.capita.2017))
pl2 <- pl + xlab("GDP per Capita for 2017") + ggtitle("count v/s GDP per capita 2017")
pl2 + geom_histogram(binwidth = 500, color="red", fill="pink", alpha=0.4)

# 12. Plot of income group by region.
tbl <- table(dfCountryMaster$Region, dfCountryMaster$IncomeGroup)
mosaicplot(tbl, main="Mortality Under 5 by Region", color=TRUE, las=2, xlab="Region", ylab="Income Group")

# 13. Plot of mortality rate under 5 by region
pl <- ggplot(dfCountryMaster, aes(y=Under.5.Mortality.Rate.2017, x=Region))
pl2 <- pl + ylab("Under 5 Mortality rate for 2017") + xlab("Region") + ggtitle("Region v/s Under 5 mortality rate")
pl2 + geom_boxplot() + theme_bw()

# 14. Scatter plot of mortality rate under 5 against GDP per capita.
pl <- ggplot(dfCountryMaster, aes(x=Under.5.Mortality.Rate.2017, y=GDP.per.capita.2017))
pl2 <- pl + geom_point() + ylab("Mortality rate under 5") + xlab("GDP per capita") + ggtitle("Mortality rate under 5 v/s GDP per capita")
pl2

# 15. Plot of mortality rate under 5 against GDP and region.
pl <- ggplot(dfCountryMaster, aes(x=Under.5.Mortality.Rate.2017, y=GDP.per.capita.2017))
pl2 <- pl + geom_point(aes(shape = factor(Region), color=factor(Region)))+ylab("Mortality rate under 5") + xlab("GDP per capita") + ggtitle("Mortality rate under 5 v/s GDP per capita")
pl3 <- pl2 + coord_cartesian(x=c(0, 100))
pl3

