#Add essentia packages
library(readxl)
library(openxlsx)
library(writexl)
library(corrplot)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lmtest)
library(stargazer)
library(EnvStats)
library(RColorBrewer)
library(reshape2)
library(FinCal)
library(FinancialMath)
library(pander)
library(car)
library(tibble)
library(zoo)
library(vars)
library(lmtest)
library(tseries)
library(forecast)
library(lubridate)
library(readr)
library(zoo)






"I love Taisiia ❤️"





#Oil 
Olive_oil_prices <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Olive oil prices.csv", 
                             col_types = cols(observation_date = col_date(format = "%Y-%m-%d"), 
                                              POLVOILUSDQ = col_number()))


Rapeseed_oil_prices <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Rapeseed oil prices.csv", 
                                col_types = cols(observation_date = col_date(format = "%Y-%m-%d"), 
                                                 PROILUSDQ = col_number()))
Sunflower_oil_prices <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Sunflower oil prices.csv", 
                                 col_types = cols(observation_date = col_date(format = "%Y-%m-%d"), 
                                                  PSUNOUSDM = col_number()))

Sunflower_oil_prices %>%
  mutate(year = format(as.Date(observation_date, "%Y-%m-%d"), "%Y")) %>%
  group_by(year)


#from monthly date to yearly
Sunflower_oil_pricesYearly <- Sunflower_oil_prices %>%
  mutate(observation_date = as.Date(observation_date, format = "%Y-%m-%d"),
         year = year(observation_date)) %>%
  group_by(year) %>%
  summarise(avg_value = mean(PSUNOUSDM, na.rm = TRUE))

#from monthly date to yearly
Rapeseed_oil_pricesYearly<- Rapeseed_oil_prices %>%
  mutate(observation_date = as.Date(observation_date, format = "%Y-%m-%d"),
  year = year(observation_date)) %>%
  group_by(year) %>%
  summarise(avg_value = mean(PROILUSDQ, na.rm = TRUE))

#from monthly date to yearly
Olive_oil_pricesYearly <- Olive_oil_prices %>%
  mutate(observation_date = as.Date(observation_date, format = "%Y-%m-%d"),
  year = year(observation_date)) %>%
  group_by(year) %>%
  summarise(avg_value = mean(POLVOILUSDQ, na.rm = TRUE))



oil_price <- data.frame(Olive_oil_pricesYearly$avg_value, Sunflower_oil_pricesYearly$avg_value, Rapeseed_oil_pricesYearly$avg_value)



oil_price_yearly <- left_join(Olive_oil_prices, Sunflower_oil_prices, by = "observation_date")
oil_price_yearly <- left_join(oil_price_yearly, Rapeseed_oil_prices, by = "observation_date")
oil_price_yearly



#seeds prices

sunflower_seed_price <- read_delim("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/sunflower_seed_price.csv", 
                                   delim = ",", escape_double = FALSE, col_types = cols(year = col_date(format = "%Y"), 
                                                                                        seed_price = col_number()), trim_ws = TRUE)
sunflower_seed_price


sunflower_seed_price <- sunflower_seed_price %>%
  dplyr::mutate(Year = year(year)) %>% 
  dplyr::select(Year, seed_price)  # Keep only necessary columns

# Expand to Monthly Data
sunflower_seed_price_monthly <- sunflower_seed_price %>%
  expand(Year, Month = 1:12) %>%  # Generate all months per year
  mutate(Date = as.Date(paste(Year, Month, "01", sep = "-"))) %>%  # Convert to Date format
  left_join(sunflower_seed_price, by = "Year") %>%  # Merge yearly prices
  arrange(Date) %>%  # Ensure chronological order
  mutate(seed_price = na.spline(seed_price))  # Apply cubic spline interpolation

sunflower_seed_price_monthly <- sunflower_seed_price_monthly %>%
  dplyr::select(-Year, -Month)
sunflower_seed_price_monthly

sunflower_seed_price_monthly$year <- sunflower_seed_price_monthly$Date
sunflower_seed_price_monthly <- sunflower_seed_price_monthly %>%
  dplyr::select(-Date)

sunflower_seed_price_monthly
class(sunflower_seed_price_monthly)


summary(oil_price_yearly)

maslo_model <- lm(oil_price_yearly$PSUNOUSDM ~ oil_price_yearly$POLVOILUSDQ + oil_price_yearly$PROILUSDQ, data = oil_price_yearly)

maslo_model
summary(maslo_model)
anova(maslo_model)
vif(maslo_model)
par(mfrow = c(2, 2))
plot(maslo_model)

ggplot(data = oil_price_yearly, aes(x=observation_date))+
  geom_line(aes(y = PSUNOUSDM, colour = "sunflower"))+
  geom_line(aes(y = POLVOILUSDQ, colour = "olive"))+
  geom_line(aes(y = PROILUSDQ, colour = "rapeseed"))+
  scale_colour_manual(values = c('sunflower'='yellow2', 'olive' = 'yellowgreen', 'rapeseed' = 'wheat3'))+
  theme_bw()+
  xlab(label = 'Time')+
  ylab(label = 'Oil Price per tonne, in U.S.$')
colors(distinct = FALSE)
#wages

Romania_wages <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Romania wages.csv", 
                          col_types = cols(year = col_date(format = "%Y"), 
                                           salary = col_number()))
Romania_wages

# Convert 'year' to integer
Romania_wages <- Romania_wages %>%
  mutate(Year = year(year))  # Extract year as an integer

# Expand data to monthly and format as YYYY-MM
Romania_wages
Romania_wages_monthly <- Romania_wages %>%
  expand(Year, Month = 1:12) %>%  # Create monthly data
  dplyr::mutate(YearMonth = sprintf("%d-%02d", Year, Month)) %>%  # Format as YYYY-MM
  dplyr::left_join(Romania_wages, by = "Year") %>%  # Merge salary data
  dplyr::select(YearMonth, salary)  # Keep only relevant columns

Romania_wages_monthly <- Romania_wages_monthly %>%
  mutate(Date = as.Date(paste0(YearMonth, "-01")))

wages <- Romania_wages_monthly %>%
  filter(YearMonth > 2005)
  wages
wages <- wages %>% 
  dplyr::select(-YearMonth)

wages$year <- wages$Date
wages <- wages %>%
  dplyr::select(-Date)



wages
class(wages$year)







#producer price index

ppi <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Producer Price Index.csv", 
                col_types = cols(observation_date = col_date(format = "%Y-%m-%d"), 
                                 WPU01 = col_number()))

ppi

ppi$year <- ppi$observation_date
ppi <- ppi %>%
  dplyr::select(-observation_date)
ppi



# Solvents
Naphta <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Naphta.csv", 
                   col_types = cols(Date = col_datetime(format = "%Y-%m-%d %H:%M:%S"), 
                                    Y = col_number()))

Naphta


Naphta <- Naphta %>%
  dplyr::mutate(Date = format(as.Date(Date), "%Y-%m"))


# Convert 'Date' from "YYYY-MM" format to proper Date format
Naphta <- Naphta %>%
  dplyr::mutate(Date = as.Date(paste0(Date, "-01")))  # Append "-01" to form "YYYY-MM-01"

Naphta <- Naphta %>%
  dplyr::filter(Date > '2006-04-01')
Naphta

hexane <- 1198


Naphta

# OR Filter by year 2023
Naphta_2023 <- Naphta %>% 
  filter(format(Date, "%Y") == "2023")
Naphta_2023



average2023 <- mean(Naphta_2023$Y)
average2023



ratio <- hexane/average2023
estimated_value <- ratio*Naphta$Y
estimated_value



summary(Naphta$Y)

Naphta$hexane_price <- estimated_value
Naphta

Naphta$year <- Naphta$Date
Naphta$naphta_price <- Naphta$Y
Naphta <- Naphta %>%
  dplyr::select(-Date, -Y)
Naphta

#cpi
cpi <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Consumer price index.csv", 
                                 col_types = cols(Date = col_datetime(format = "%Y-%m-%d %H:%M:%OS")))

cpi <- cpi %>%
  dplyr::mutate(Date = as.yearmon(Date, "%Y-%m"))
cpi <- cpi %>%
  dplyr::mutate(Date = format(as.Date(as.yearmon(Date)), "%Y-%m"))
cpi



cpi <- cpi %>%
  group_by(Date) %>%
  summarise(Y = mean(Y, na.rm = TRUE))

cpi <- cpi %>%
  mutate(Date = as.Date(paste0(Date, "-01")))
cpi

cpi$cpi <- cpi$Y
library(dplyr)


cpix <- cpi %>%
  dplyr::select(-Y)  # Force dplyr to be used
cpi <- cpix

cpi$year <- cpi$Date
cpi <- cpi %>%
  dplyr::select(-Date)


cpi


# M E R G I N G

oil_price_yearly$year <- oil_price_yearly$observation_date

oil_price_yearly

df <- left_join(wages, oil_price_yearly, by = 'year')
df <- df %>% 
  dplyr::select(-observation_date)
df

df <- left_join(df, sunflower_seed_price_monthly, by = 'year')
df

df <- left_join(df, ppi, by = 'year')
df

df <- df %>%
arrange(year) %>%  # Ensure data is in correct time order
mutate(across(c(POLVOILUSDQ, PSUNOUSDM, PROILUSDQ), ~ na.approx(., na.rm = FALSE)))

df <- df %>%
  drop_na(seed_price)
df



df2 <- left_join(df, Naphta, by ='year')
df2

df2 <- df2 %>%
arrange(year) %>%  # check the data order aaaa
mutate(across(c(hexane_price, naphta_price), ~ na.approx(., na.rm = FALSE)))

df <- df2 %>%
  drop_na(hexane_price)
df

df <- df %>%
  drop_na(seed_price)
df

rm(df2)

df2 <- left_join(df, cpi, by = 'year')
df2
df <- df2
rm(df2)

dfx <- df
df$ppi<- df$WPU01
df <- df %>%
  dplyr::select(-WPU01)
df
df$salary <- as.numeric(df$salary)
df$POLVOILUSDQ <- as.numeric(df$POLVOILUSDQ)
df$PSUNOUSDM <- as.numeric(df$PSUNOUSDM)
df$PROILUSDQ <- as.numeric(df$PROILUSDQ)
df$seed_price <- as.numeric(df$seed_price)
df$ppi <- as.numeric(df$ppi)
df$hexane_price <- as.numeric(df$hexane_price)
df$naphta_price <- as.numeric(df$naphta_price)
df$cpi <- as.numeric(df$cpi)
df
class(df$cpi)

str(df$ppi)  # Should return "num"
str(df$cpi)  # Should return "num"


dfx <- df

df
# real prices



df <- df %>%
  mutate(
    RealSeedPrice = seed_price / (ppi / 100),
    RealSolventPrice = naphta_price / (ppi / 100),
    RealAPIprice = hexane_price/(ppi/100),
    RealLaborCost = salary / (ppi / 100),
    RealSunflowerOilPrice = PSUNOUSDM / (cpi / 100),
    RealRapeseedOilPrice = PROILUSDQ / (cpi / 100),
    RealOliveOilPrice = POLVOILUSDQ / (cpi / 100)
  )
df
data <- df

# Cost-Impact Analysis: Multiple Regression Model


df <- df %>%
  arrange(year) %>%  # Ensure chronological order
  mutate(
    RealSeedPrice_Lag1 = lag(RealSeedPrice, n = 1),
    RealSolventPrice_Lag1 = lag(RealSolventPrice, n = 1),
    RealLaborCost_Lag1 = lag(RealLaborCost, n = 1)
  )

cost_model <- lm(
  RealSunflowerOilPrice ~ RealSeedPrice + RealSolventPrice + RealLaborCost,
  data  = df
)

par(mfrow = c(2, 2))
plot(cost_model)
par(mfrow = c(1, 1))

cost_model_lagged <- lm(
  RealSunflowerOilPrice ~ RealSeedPrice + RealSolventPrice + RealLaborCost +
    RealSeedPrice_Lag1 + RealSolventPrice_Lag1 + RealLaborCost_Lag1,
  data = df
)
vif(cost_model)
vif(cost_model_lagged)
summary(cost_model_lagged)
anova(cost_model_lagged)

summary(cost_model)  # View model results
anova(cost_model)
colnames(df)
data <- df %>%
  dplyr::select(-PROILUSDQ, -POLVOILUSDQ, -PSUNOUSDM, -hexane_price, -naphta_price)
data
colnames(data)

datanotime <- data %>%
  dplyr::select(-year)

par(mfrow = c(1, 1))

cor <- cor(datanotime)
cor
corrmatrix <- corrplot(cor)
corrmatrix_num <- corrplot(cor, method = 'number')


# Visualization of cost components
ggplot(data, aes(x = year)) +
  geom_line(aes(y = RealSeedPrice, color = "Seed Price")) +
  geom_line(aes(y = RealSolventPrice, color = "Solvent Price")) +
  geom_line(aes(y = RealLaborCost, color = "Labor Cost")) +
  labs(y = "Cost (Adjusted for Inflation)", x = "Year")+
  theme_bw()


elasticity_model <- lm(log(RealSunflowerOilPrice) ~ log(RealSeedPrice) + log(RealSolventPrice) + log(RealLaborCost), data = df)
summary(elasticity_model)
par(mfrow = c(2, 2))
plot(elasticity_model)
par(mfrow = c(1, 1))

library(sandwich)
library(lmtest)

coeftest(elasticity_model, vcov = vcovHC(elasticity_model, type = "HC3"))
influential_points <- which(cooks.distance(elasticity_model) > 0.5)
influential_points
data[influential_points, ]


robust_model <- lm(log(RealSunflowerOilPrice) ~ log(RealSeedPrice) + log(RealSolventPrice) + log(RealLaborCost), 
                   data = df, weights = 1/fitted(elasticity_model)^2)
summary(robust_model)
par(mfrow = c(2, 2))
plot(robust_model)
par(mfrow = c(1, 1))

resettest(elasticity_model)

vif(elasticity_model)

influential_points <- which(cooks.distance(robust_model) > 0.5)
data[influential_points, ]




# 2️⃣ Profitability Analysis: Hexane vs. AIP Extraction
# Oil Yield for each method
data <- data %>%
  mutate(
    OilYield_Hexane = 0.85,
    OilYield_AIP = 0.71,
    Revenue_Hexane = (OilYield_Hexane * RealSunflowerOilPrice) * 1000,
    Revenue_AIP = (OilYield_AIP * RealSunflowerOilPrice) * 1000,
    Profit_Hexane = Revenue_Hexane - (RealSeedPrice + RealSolventPrice + RealLaborCost),
    Profit_AIP = Revenue_AIP - (RealSeedPrice + RealSolventPrice + RealLaborCost)
  )
data
  
# Compare profitability
ggplot(data, aes(x = year)) +
  geom_line(aes(y = Profit_Hexane, color = "Hexane Profit")) +
  geom_line(aes(y = Profit_AIP, color = "AIP Profit")) +
  labs(title = "Profitability Comparison: Hexane vs. AIP", y = "Profit per Ton", x = "year")

# Scenario Analysis: Impact of Replacing Hexane with AIP
data <- data %>%
  mutate(
    Cost_Difference = (RealSolventPrice * 0.85) - (RealSolventPrice * 0.71),
    Profit_Change = Profit_AIP - Profit_Hexane
  )

# Visualization of impact of full replacement
ggplot(data, aes(x = year)) +
  geom_line(aes(y = Profit_Change, color = "Profit Change with AIP")) +
  labs(title = "Impact of Hexane Replacement with AIP", y = "Profit Difference", x = "Year")  




# 3️⃣ Market Integration Analysis: VAR Model for Price Relationships

data$year <- year(as.Date(data$year))  # Extracts year from a date format
data$year <- as.numeric(as.character(data$year))
#Or to make it in months
# Ensure Date is in proper format

# Extract Year-Month format

price_data <- data %>% 
  dplyr::select(RealSunflowerOilPrice, RealRapeseedOilPrice, RealOliveOilPrice, RealSeedPrice, RealSolventPrice)

price_ts <- ts(price_data, start = min(data$year), end = max(data$year), frequency = 12)
data$year
price_ts
class(data$year)

# Check stationarity
adf.test(price_ts[,1])  # Sunflower Oil
adf.test(price_ts[,2])  # Rapeseed Oil
adf.test(price_ts[,3])  # Olive Oil

# Fit VAR model
var_model <- VAR(price_ts, p = 2, type = "const")
summary(var_model)

irf(var_model)
plot(irf(var_model))



# Granger Causality Tests
grangertest(RealSunflowerOilPrice ~ RealRapeseedOilPrice, order = 2, data = data)
grangertest(RealSunflowerOilPrice ~ RealOliveOilPrice, order = 2, data = data)

# Plot price correlations
ggplot(data, aes(x = year)) +
  geom_line(aes(y = RealSunflowerOilPrice, color = "Sunflower Oil")) +
  geom_line(aes(y = RealRapeseedOilPrice, color = "Rapeseed Oil")) +
  geom_line(aes(y = RealOliveOilPrice, color = "Olive Oil")) +
  labs(title = "Market Integration: Oil Price Trends", y = "Price (Adjusted for Inflation)", x = "Year")


serial_test <- serial.test(var_model, lags.pt = 10, type = "PT.asymptotic")
print(serial_test)

normality_test <- normality.test(var_model)
print(normality_test)
par(mfrow = c(1, 1))
stability_test <- stability(var_model)
plot(stability_test)


# 4️⃣ Forecasting Price Trends with ARIMA
arima_model <- auto.arima(price_ts[,2])  # Forecast Sunflower Oil Price
forecast_sunflower <- forecast(arima_model, h = 100)
plot(forecast_sunflower, main = "Sunflower Oil Price Forecast", ylab = "Price", xlab = "Year")
price_ts
forecast_sunflower
colnames(data)
 
  
# With cganged solvent!!!
price_data_api <- data %>% 
  dplyr::select(RealSunflowerOilPrice, RealRapeseedOilPrice, RealOliveOilPrice, RealSeedPrice, RealAPIprice)

price_ts_api <- ts(price_data_api, start = min(data$year), end = max(data$year), frequency = 12)
data$year
price_ts_api
class(data$year)

# Check stationarity
adf.test(price_ts_api[,1])  # Sunflower Oil
adf.test(price_ts_api[,2])  # Rapeseed Oil
adf.test(price_ts_api[,3])  # Olive Oil

# Fit VAR model
var_model_api <- VAR(price_ts_api, p = 2, type = "const")
summary(var_model_api)

irf(var_model_api)
plot(irf(var_model_api))



# Granger Causality Tests
grangertest(RealSunflowerOilPrice ~ RealRapeseedOilPrice, order = 2, data = data)
grangertest(RealSunflowerOilPrice ~ RealOliveOilPrice, order = 2, data = data)

# Plot price correlations
ggplot(data, aes(x = year)) +
  geom_line(aes(y = RealSunflowerOilPrice, color = "Sunflower Oil")) +
  geom_line(aes(y = RealRapeseedOilPrice, color = "Rapeseed Oil")) +
  geom_line(aes(y = RealOliveOilPrice, color = "Olive Oil")) +
  labs(title = "Market Integration: Oil Price Trends", y = "Price (Adjusted for Inflation)", x = "Year")


arima_model_api <- auto.arima(price_ts_api[,2])  # Forecast Sunflower Oil Price
forecast_sunflower_api <- forecast(arima_model_api, h = 100)
plot(forecast_sunflower_api, main = "Sunflower Oil Price Forecast using AIP instead of hexane", ylab = "Price", xlab = "Year")
price_ts_api
forecast_sunflower_api
ggdata <- data.frame(forecast_sunflower_api, forecast_sunflower)
ggdata




# EXPURE analysis

# Add financial statements
Expure_profit <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/Expur profit.csv", 
                         col_types = cols(`2014` = col_number(), 
                                          `2015` = col_number(), `2016` = col_number(), 
                                          `2017` = col_number(), `2018` = col_number(), 
                                          `2019` = col_number(), `2020` = col_number(), 
                                          `2021` = col_number(), `2022` = col_number(), 
                                          `2023` = col_number()))

Expure_profit
Expure_profit <- t(Expure_profit)
Expure_profit <- as.data.frame(Expure_profit)
Expure_profit


expure_finance_statement <- read_csv("~/Library/Mobile Documents/com~apple~CloudDocs/HSE/Researches/Sunflower oil/expure finance statement.csv", 
                                     col_types = cols(`2014` = col_number(), 
                                                      `2015` = col_number(), `2016` = col_number(), 
                                                      `2017` = col_number(), `2018` = col_number(), 
                                                      `2019` = col_number(), `2020` = col_number(), 
                                                      `2021` = col_number(), `2022` = col_number(), 
                                                      `2023` = col_number()))

expure_finance_statement

expure_finance_statement <- t(expure_finance_statement)
expure_finance_statement <- as.data.frame(expure_finance_statement)

colnames(expure_finance_statement) <- expure_finance_statement[1, ]  # Assign first row as column names
expure_finance_statement <- expure_finance_statement[-1, ]  

colnames(Expure_profit) <- Expure_profit[1, ]  # Assign first row as column names
Expure_profit <- Expure_profit[-1, ]  

#rownames 
expure_finance_statement <- rownames_to_column(expure_finance_statement, var = "year")
Expure_profit <- rownames_to_column(Expure_profit, var = "year")



class(Expure_profit$`Net Profit/Loss - EUR`)
Expure_profit$`Net Profit/Loss - EUR` <- as.numeric(Expure_profit$`Net Profit/Loss - EUR`)
Expure_profit$`Sales - EUR` <- as.numeric(Expure_profit$`Sales - EUR`)
Expure_profit$`Gross Profit/Loss - EUR` <- as.numeric(Expure_profit$`Gross Profit/Loss - EUR`)

Expure_profit


Expure_profit$GPM <- Expure_profit$`Gross Profit/Loss - EUR`/ Expure_profit$`Sales - EUR`
Expure_profit$NPM <- Expure_profit$`Net Profit/Loss - EUR`/ Expure_profit$`Sales - EUR`
Expure_profit
Expure_profit


Expure_profit$year <- as.numeric(Expure_profit$year)
par(mfrow = c(2, 1))
plot(Expure_profit$year,Expure_profit$GPM, type="b", sub = 'Expure', ylab = 'Value', xlab = 'Year', main = "Gross Profit Margin", col='orange3')
plot(Expure_profit$year,Expure_profit$NPM, type="b",sub = 'Expure', ylab = 'Value', xlab = 'Year', main = "Net Profit Margin", col='skyblue3')
par(mfrow = c(1, 1))

# MERGING
class(expure_finance_statement$year)
expure_finance_statement$year <- ymd(paste0(expure_finance_statement$year, "-01-01"))
Expure_profit$year <- ymd((paste0(Expure_profit$year, '-01-01')))
expure_finance_statement
class(Expure_profit$year)

datax <- inner_join(df, expure_finance_statement, by = 'year')
datax

datax <- inner_join(datax, Expure_profit, by ='year')
datax

colnames(datax)
class(datax$`Total Income - EUR`)

datax$`Total Income - EUR` <- as.numeric(datax$`Total Income - EUR`)
datax$Employees <- as.numeric(datax$Employees)
datax$`Total Expenses - EUR` <- as.numeric(datax$`Total Expenses - EUR`)

datax
class(datax$RealLaborCost)

modelx_income <- lm(`Total Income - EUR` ~ RealSolventPrice + RealSeedPrice+ RealRapeseedOilPrice, data = datax)
summary(modelx_income)
anova(modelx_income)
vif(modelx_income)
par(mfrow = c(2, 2))
plot(modelx_income)
par(mfrow = c(1, 1))


modelx_cost <- lm(log(`Total Expenses - EUR`) ~ log(RealSolventPrice) +  log(RealSeedPrice)  + log(RealRapeseedOilPrice), data = datax)
summary(modelx_cost)
anova(modelx_cost)
vif(modelx_cost)
par(mfrow = c(2, 2))
plot(modelx_cost)
par(mfrow = c(1, 1))

modelx_income_semi_log <- lm(log(`Total Income - EUR`) ~ log(RealSolventPrice) + log(RealSeedPrice) + log(RealRapeseedOilPrice), data = datax)
summary(modelx_income_semi_log)


# forecast
dataxm <- datax %>%
  dplyr::select(year, `Total Expenses - EUR`, `Total Income - EUR`, RealSolventPrice, RealSeedPrice, RealRapeseedOilPrice, RealAPIprice)
dataxm

library(dplyr)
library(tidyr)
library(zoo)

# Define column names for processing
col_names <- c("Total Expenses - EUR", "Total Income - EUR", "RealSolventPrice", "RealSeedPrice", "RealRapeseedOilPrice", 'RealAPIprice')

# Step 1: Extract unique yearly values (only first occurrence per year)
df_yearly <- dataxm %>%
  group_by(year) %>%
  summarise(across(all_of(col_names), ~ first(na.omit(.)), .names = "{.col}"), .groups = "drop")

# Step 2: Create a complete monthly dataset
df_monthly <- expand.grid(
  year = df_yearly$year,
  Month = 1:12
) %>%
  left_join(df_yearly, by = "year") %>%
  arrange(year, Month)

# Step 3: Set non-first-month values to NA (force interpolation)
df_monthly <- df_monthly %>%
  mutate(across(all_of(col_names), ~ ifelse(Month == 1, .x, NA_real_)))

# Step 4: Interpolate across the entire dataset smoothly
df_monthly <- df_monthly %>%
  mutate(Date = as.Date(paste(year, Month, "01", sep = "-"))) %>%
  arrange(Date) %>%
  mutate(across(all_of(col_names), ~ na.approx(.x, rule = 2, na.rm = FALSE)))

# Step 5: Check results
library(ggplot2)
ggplot(df_monthly, aes(x = Date)) +
  geom_line(aes(y = `Total Expenses - EUR`, color = "Total Expenses")) +
  geom_line(aes(y = `Total Income - EUR`, color = "Total Income")) +
  geom_line(aes(y = RealSolventPrice, color = "RealSolventPrice")) +
  geom_line(aes(y = RealAPIprice, color = "RealAipPrice")) +
  labs(title = "Smooth Monthly Interpolation", x = "Date", y = "Value") +
  scale_color_manual(values = c("Total Expenses" = "skyblue2", "Total Income" = "red", "RealSolventPrice" = "green", 'RealAPIprice' = 'orange2'))


dataxm <- df_monthly %>%
  dplyr::select(-year, - Month)

dataxm



library(forecast)

# Convert Total Income and Expenses into time series
ts_income <- ts(dataxm$`Total Income - EUR`, start = 2014, end = 2022, frequency = 12)
ts_expenses <- ts(dataxm$`Total Expenses - EUR`, start = 2014, end = 2022, frequency = 12)
ts_income
ts_expenses


income_ets <- ets(ts_income)  # Fit ETS model
forecast_income_ets <- forecast(income_ets, h = 100)  # Forecast next 5 years
plot(forecast_income_ets)  # Plot forecast


# Fit ARIMA models
income_arima <- auto.arima(ts_income)
expenses_arima <- auto.arima(ts_expenses)

# Forecast next 5 years
forecast_income <- forecast(income_arima, h = 100)
forecast_expenses <- forecast(expenses_arima, h = 100)

# Plot Forecasts
plot(forecast_income, main="Forecasted Total Income")
plot(forecast_expenses, main="Forecasted Total Expenses")





#AIP

# Adjust Revenue & Costs for AIP scenario
dataxm$Revenue_AIP <- (0.71 / 0.85) * dataxm$`Total Income - EUR`
dataxm$Cost_AIP <- dataxm$`Total Expenses - EUR` * (1 + (0.85 - 0.71) / 0.85)

# Forecast AIP Scenario
ts_income_AIP <- ts(dataxm$Revenue_AIP, start = 2014, end = 2022, frequency = 12)
ts_expenses_AIP <- ts(dataxm$Cost_AIP, start = 2014, end = 2022, frequency = 12)

income_arima_AIP <- auto.arima(ts_income_AIP)
expenses_arima_AIP <- auto.arima(ts_expenses_AIP)

forecast_income_AIP <- forecast(income_arima_AIP, h = 10)
forecast_expenses_AIP <- forecast(expenses_arima_AIP, h = 10)

plot(forecast_income_AIP, main="Forecasted Total Income (AIP)")
plot(forecast_expenses_AIP, main="Forecasted Total Expenses (AIP)")


# MACHINE LEARNING

library(caret)
set.seed(123)

# Split dataset into training (80%) and testing (20%)
trainIndex <- createDataPartition(dataxm$`Total Income - EUR`, p = 0.8, list = FALSE)
trainData <- dataxm[trainIndex, ]
testData <- dataxm[-trainIndex, ]

library(randomForest)

# Train Random Forest model
rf_model <- randomForest(`Total Income - EUR` ~ RealSolventPrice + RealSeedPrice + RealRapeseedOilPrice, data = trainData, ntree = 5000)

# Predict on test set
predictions <- predict(rf_model, newdata = testData)
plot(predictions)
# Evaluate Model Performance
postResample(predictions, testData$`Total Income - EUR`)

# Estimate AIP price adjustment factor
AIP_estimated_price <- testData$RealAPIprice  # Define this based on industry data
AIP_price_adjustment_factor <- AIP_estimated_price / mean(testData$RealSolventPrice)
AIP_yield_adjustment_factor <- 85 / 71 

testData$RealSolventPrice
AIP_price_adjustment_factor
testData
testData_AIP <- testData
testData_AIP$RealSolventPrice <- testData$RealSolventPrice * (AIP_price_adjustment_factor)
testData_AIP$RealSeedPrice <- testData$RealSeedPrice * (AIP_yield_adjustment_factor)

# Predict under AIP scenario
predictions_AIP <- predict(rf_model, newdata = testData_AIP)
predictions_AIP
testData
# Compare Hexane vs. AIP profitability
comparison <- data.frame(
  Year = testData$Date,
  Predicted_Income_Hexane = predictions,
  Predicted_Income_AIP = predictions_AIP
)

print(comparison)

plot(comparison)
ggplot(data = comparison, aes(x = Year))+
  geom_line(aes(y = Predicted_Income_Hexane, color = 'hexane'))+
  geom_line(aes(y = Predicted_Income_AIP, color = 'aip')) +
  scale_color_manual(values = c('hexane' = 'orange2', 'aip' = 'forestgreen'))+
  theme_bw()


colors()









# Oil price like y. MACHINE LEARNING
library(caret)
set.seed(123)

df

# Split dataset into training (80%) and testing (20%)
trainIndex <- createDataPartition(df$RealSunflowerOilPrice, p = 0.8, list = FALSE)
trainData <- df[trainIndex, ]
testData <- df[-trainIndex, ]

library(randomForest)
testData
# Train Random Forest model
rf_model <- randomForest(RealSunflowerOilPrice ~ RealSolventPrice + RealSeedPrice + RealRapeseedOilPrice, data = trainData, ntree = 5000)

# Predict on test set
predictions <- predict(rf_model, newdata = testData)
plot(predictions)
# Evaluate Model Performance
postResample(predictions, testData$RealSunflowerOilPrice)


# Estimate AIP price adjustment factor
AIP_estimated_price <- testData$RealAPIprice  # Define this based on industry data
AIP_price_adjustment_factor <- AIP_estimated_price / mean(testData$RealSolventPrice)
AIP_yield_adjustment_factor <- 85 / 71 

testData$RealSolventPrice
AIP_price_adjustment_factor
testData
testData_AIP <- testData
testData_AIP$RealSolventPrice <- testData$RealSolventPrice * (AIP_price_adjustment_factor)
testData_AIP$RealSeedPrice <- testData$RealSeedPrice * (AIP_yield_adjustment_factor)

# Predict under AIP scenario
predictions_AIP <- predict(rf_model, newdata = testData_AIP)
predictions_AIP
testData
# Compare Hexane vs. AIP profitability
comparison <- data.frame(
  Year = testData$year,
  Predicted_Income_Hexane = predictions,
  Predicted_Income_AIP = predictions_AIP
)

print(comparison)

plot(comparison)
ggplot(data = comparison, aes(x = Year))+
  geom_line(aes(y = Predicted_Income_Hexane, color = 'hexane'))+
  geom_line(aes(y = Predicted_Income_AIP, color = 'aip')) +
  geom_smooth(aes(y = Predicted_Income_Hexane, colour = 'smooth hexane'))+
  geom_smooth(aes(y=Predicted_Income_AIP, color = 'smooth aip'))+
  scale_color_manual(values = c('hexane' = 'orange2', 'aip' = 'forestgreen', 'smooth hexane' = 'yellow2', 'smooth aip' = 'lightgreen'))+
  theme_bw()+
  ylab(label = 'Sunflower Oil Prices')




cols <- colnames(data)
cols


#CAGR




ppi
Sunflower_oil_prices
Sunflower_oil_prices$year <- Sunflower_oil_prices$observation_date
Sunflower_oil_prices <- Sunflower_oil_prices %>%
  dplyr::select(-observation_date)

sunfloweer_oil_real_price <- inner_join(Sunflower_oil_prices, ppi, by = 'year')
sunfloweer_oil_real_price$sunflower <- sunfloweer_oil_real_price$PSUNOUSDM
sunfloweer_oil_real_price$ppi <- sunfloweer_oil_real_price$WPU01
sunfloweer_oil_real_price <- sunfloweer_oil_real_price %>% 
  dplyr::select(-PSUNOUSDM, -WPU01)
sunfloweer_oil_real_price

sunfloweer_oil_real_price <- sunfloweer_oil_real_price %>%
  mutate(
    RealSunflowerPrice = sunflower / (ppi / 100))
sunfloweer_oil_real_price


library(dplyr)

cagr_value <- sunfloweer_oil_real_price %>%
  summarise(CAGR = (last(sunflower) / first(sunflower))^(1 / (as.numeric(difftime(last(year), first(year), units = "days")) / 365.25)) - 1)

cagr_value_adjusted <- sunfloweer_oil_real_price %>%
  summarise(CAGR = (last(RealSunflowerPrice) / first(RealSunflowerPrice))^(1 / (as.numeric(difftime(last(year), first(year), units = "days")) / 365.25)) - 1)

cagr_value 
cagr_value_adjusted # FINAL CAGR VALUE

df$year
df$RealSunflowerOilPrice
stargazer(cagr_value)

