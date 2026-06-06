###############################################################################
### Forecasting Instruments for Financial Problems ###############################
###############################################################################
rm( list=ls()) 

############################### TP2 ###########################################

# Exercise 1. In R, work with the package fpp3 and load the data set books.
# The data set books contains the daily sales of paperback and 
# hardcover books at the same store. The task is to forecast the next 
# four days’ sales for paperback and hardcover books.

getwd()
setwd("C:/Users/Pittavino/Dropbox/Venezia_CaFoscari/Teaching/FMPB/2025-2026/Exercises/Exo2")
#setwd("G:/Il mio Drive/FinancialMathPbForBusiness/2023-2024/Exercises/Exo2")
#setwd()

library(fpp3)
#library(xlsx)
library(readxl)
library(ggplot2)
library(fpp2)

# a. Plot the series and discuss the main features of the data.

data(books)
str(books)
?books

# Daily sales of paperback and hardcover books at the same store.

plot(books)
plot(books[,1], main = "Paperback")
plot(books[,2], main = "Hardcover")


days <- seq(1, length.out = length(books[,1]), by = 1 ) # by 1 month
paperback <- as.numeric(books[,1] )
hardcover <- as.numeric(books[,2])

books_df <-  
  bind_cols(Dates = days) |> 
  bind_cols(Paperback = paperback) |> 
  bind_cols(Hardcover = hardcover) 


books_df
ggplot(books_df, aes(Dates, Paperback)) +
  geom_line(color = "blue") + 
  geom_line(aes(Dates, Hardcover), color = "red")+
  labs(title = "Books sales") 

# Comments: seasonality and upward trend for both cases. 

# b. Use simple exponential smoothing with the ses function and explore different values 
# of α for the paperback series. Record the within-sample 
# SSE for the one-step forecasts. Plot SSE against α and 
# find which value of α works best. --> α = 0.21
# What is the effect of α on the forecasts? As α increases, the prediction has "shorter memory".

?ses #fpp2, forecast package

paperback <- books[,1]
hardcover <- books[,2]

help("ses")

par(mfrow=c(2,2))

for(i in seq(0.01, 0.99, 0.1)){
  
  model.ses = ses(paperback, alpha = i, initial = "simple", h = 1)
 
  alpha_txt = paste("SES alpha:",i,sep=" ")
  
  rmse = round(sqrt(sum(model.ses$residuals^2)/length(model.ses$residuals)),2) 
  
  # sse = round(sum(model.ses$residuals^2),2) not on the same scale

  rmse_txt = paste("rmse:",rmse,sep=" ")
 
  title_txt = paste(alpha_txt,rmse_txt, sep =" ")
  
  plot(model.ses, main = title_txt, PI=FALSE)
  lines(fitted(model.ses), lwd=2, col="red")

  }

# c. Now let ses select the optimal value of α. 
# Use this value to generate forecasts for the next four
# days. Compare your results with 2.

par(mfrow=c(1,1))
model_ses_simple = ses(paperback, initial = "simple", h = 4)

summary(model_ses_simple)

plot(model_ses_simple, PI=FALSE)
lines(fitted(model_ses_simple), lwd=2, col="red")

# Similar results: α = 0.2125

# d. Repeat but with initial="optimal". 
# How much difference does an optimal initial level make? We improve the RMSE.  

model_ses_optimal = ses(paperback, initial = "optimal", h = 4)
summary(model_ses_optimal)
plot(model_ses_optimal, PI=FALSE)
lines(fitted(model_ses_optimal), lwd=2, col="red")
  
# e. Repeat steps (b)-(d) with the hardcover series.


# b. Use simple exponential smoothing with the ses function 
# (setting initial="simple") and explore different values of α 
# for the hardcover series. Record the within-sample SSE for 
# the one-step forecasts. Plot SSE against α and find which 
# value of α works best. What is the effect of α on the forecasts?


hardcover = books[,2]

par(mfrow=c(2,2))
for(i in seq(0.01,0.99,0.1)){
  model.ses = ses(hardcover, alpha = i, initial = "simple", h = 1)
  
  alpha_txt = paste("SES alpha:",i,sep=" ")
  rmse = round(sqrt(sum(model.ses$residuals^2)/length(model.ses$residuals)),2)
  rmse_txt = paste("rmse:",rmse,sep=" ")
  title_txt = paste(alpha_txt,rmse_txt, sep =" ")
 
  plot(model.ses, main = title_txt, PI=FALSE)
  lines(fitted(model.ses), lwd=2, col="red")
  Sys.sleep(1)
}


# c. Now let ses select the optimal value of α. Use this value 
#to generate forecasts for the next four days. Compare your results with 2.

par(mfrow=c(1,1))
model_ses_simple_h = ses(hardcover, initial = "simple", h = 4)
summary(model_ses_simple_h)
plot(model_ses_simple_h, PI=FALSE)
lines(fitted(model_ses_simple_h), lwd=2, col="red")


# d. Repeat but with initial="optimal". 
# How much difference does an optimal initial level make?

model_ses_optimal_h = ses(hardcover, initial = "optimal", h = 4)
summary(model_ses_optimal_h)
plot(model_ses_optimal_h, PI=FALSE)
lines(fitted(model_ses_optimal_h), lwd=2, col="red")

######################################################################

# Exercise 2. Use the data set in Exercise 1, to repeat the analysis 
# with several variants of a holt’s model:

# 1. A holt’s model with the holt function in R. Summarize the results, 
# plot the series and add the past forecasts. Start first with some 
# random choices for α and ˜ β (etc.) and proceed after checking and
# choosing the model with the optimal choices for them.

# Note: there are some constraints on the parameters: 0 < α < 1, 
# 0 ⩽ ˜ β ⩽ 1, 0 < γ < 1 − α, 0.8 < Φ < 0.98. 
# Parameter γ is only needed for seasonality effect. 
# Parameter Φ is needed in case of damping effect.

?holt

par(mfrow=c(2,2))

for(i in seq(0.2,0.8,0.2)){
  model.holt = holt(paperback, alpha = i, beta = i,initial = "optimal", h = 1)
  
  alpha_beta_txt = paste("Holt's alpha and beta:", i, sep=" ")
  rmse = round(sqrt(sum(model.holt$residuals^2)/length(model.holt$residuals)),2)
  rmse_txt = paste("rmse:", rmse, sep=" ")
  title_txt = paste(alpha_beta_txt, rmse_txt, sep =" ")
 
  plot(model.holt, main = title_txt, PI=FALSE)
  lines(fitted(model.holt), lwd=2, col="red")
  }
par(mfrow=c(1,1))

model.holt = holt(paperback, initial = "optimal", h=4)
summary(model.holt)

plot(model.holt)
lines(fitted(model.holt), lwd=2, col="red")


# 2. A holt’s model with damped trend (see options in ?holt). 
# Summarize it, plot the series and add the past forecasts.

model.holt = holt(paperback, initial = "optimal", h=4, damped=TRUE) #phi, beta, alpha (if null are estimated)
summary(model.holt)
plot(model.holt)
lines(fitted(model.holt), lwd=2, col="red")
?holt

# Note: RMSE are on the same scale and can be compared... the smallest the better!

# 3. A holt’s model with the ets function. Summarize it, 
# plot the decomposition, plot the forecast and add the past forecasts.
# Note: In the ets function, the first letter corresponds to the error type. 
# Use A (the only models seen in class until now).

model.ets = ets(y=paperback, model="AAN", damped=TRUE)
summary(model.ets)
plot(model.ets) # decomposition

plot(forecast(model.ets, h=4), PI=FALSE)
lines(fitted(model.ets), lwd=2, col="red")

###############################################################################

## Exercise 3
# Use the domotic data set (Domotic2.xlsx) available in Moodle under datasets. 
# In this exercise, the weather temperature is to be predicted (WeatherTemperature). 
# This is indeed an important information to set the working parameters of the domotic house.


#1. Load the data, take only the data of April (18.04.2012 - 30.04.2012) and 
#   the temperature column (Temperature_Comedor_Sensor) and plot them. 
#   Do you think it can be predicted using a Holt-Winters method? Why?

# Yes, the seasonality is present so we need to take it into account.

#domotic = read.xlsx("Domotic2.xlsx",sheetName = "Domotic_house")
#Domotic2 <- read_excel("Domotic2.xlsx")
#View(Domotic2)
domotic <- read_excel("Domotic2.xlsx")
str(domotic)
head(domotic[, 1:3])
domotic$Date <- as.Date(domotic$Date, origin = "1899-12-30")

april <- domotic[1:1248,1:3] 

plot(april$Temperature_Comedor_Sensor, ylab = "Temperature Sensor", type= "l")

ggplot(april, aes(seq(dim(april)[1]), Temperature_Comedor_Sensor)) +
  geom_line() + labs(x = "Time", y = "Temperature", title = "Temperature")


# 2. Compute the hourly averages over this period and build a ts object with 
# them (seasonality 24 hours). Use this object to make a forecast for May. 
# Plot the forecasts

temp.avg = matrix(april$Temperature_Comedor_Sensor, nc=4, byrow=TRUE)
temp.avg = apply(temp.avg, 1, mean)
temp.ts = ts(temp.avg, frequency=24, start=c(18,1)) #data starts the 18th of April and end the 30th
plot.ts(temp.ts)

?hw

temp.hw = hw(temp.ts, damped=FALSE, seasonal="additive")
summary(temp.hw)
plot(temp.hw, PI=FALSE)
lines(fitted(temp.hw), lwd=2, col="red")

# 3. Compare your forecast with the observed data for May. Does the prediction look good? 

may.df <- domotic[1249:1375,1:3] 

may.df = rbind(may.df,NA) #missing one quarter

temp.avg = matrix(may.df$Temperature_Comedor_Sensor, nc=4, byrow=TRUE)
temp.avg = apply(temp.avg, 1, mean, na.rm=TRUE)

temp.may.ts <- ts(temp.avg, frequency=24, start=c(31,1))

plot(temp.hw, PI=FALSE)
lines(fitted(temp.hw), lwd=2, col="red") # add the past forecasts

lines(temp.may.ts, col="black")


# 4. Can this analysis be repeated for "CO2ComedorSensor" variable? 
# Plot the series of data and comment the previous question.

co2 <- domotic$CO2_Comedor_Sensor
plot.ts(co2) 

#seasonality not clear as before, probably we could think at other methods as well.

###############################################################################

## Exercise 4 

# Data set global_economy contains the annual Exports from many countries. Select one country to analyse.

# 1. Plot the Exports series for selected country and discuss the main features of the data.

# Look at the data
global_economy 

# group by countries
global_economy |> 
  group_by(Country, Code) |> 
  count(n()) 
# print(n=263)  # to print all countries

# Country Luxembourg
lux_export <- global_economy |> 
  filter(Code == "LUX") |> 
  select(Exports)

head(lux_export)

lux_export |> 
  autoplot(Exports) + labs(title = "Luxembourg export")

# Data on Luxembourg export cover the period from 1960 to 2017. 
# Data exhibit an exponentially increasing trend with no seasonality.

# 2. Use one of the viewed methods (simple exponential smoothing, Holt, Holt-Winter) which is appropriated to your series. 
# Justify your choice. Comment on your model’s parameter(s). How well does your model fit the data?

# For series with trend Holt's method is appropriate and it fits well the data in this case. 

par(mfrow=c(1,2))

# Holt method
holt_lux <- forecast::holt(lux_export$Exports, 
                           #PI = F, h=1
)
summary(holt_lux)

plot(holt_lux)
lines(fitted(holt_lux), lwd=2, col="red")

# Holt method exponential
holt_lux <- forecast::holt(lux_export$Exports, exponential = T) #not possible

# Holt model with damped trend
holt_lux_damped <- forecast::holt(lux_export$Exports, damped = T)
summary(holt_lux_damped)

plot(holt_lux_damped)
lines(fitted(holt_lux_damped), lwd=2, col="red")

# With ETS function

# AAN model
holt_fit_AAN <- lux_export |>
  model(
    `Holt's method` = ETS(Exports ~ error("A") + trend("A") + season("N"))
  ) 


# have a look at the parameters
report(holt_fit_AAN)

# AMN model
holt_fit_AMN <- lux_export |>
  model(
    `Holt's method` = ETS(Exports ~ error("A") + trend("M") + season("N"))
  ) 

# have a look at the parameters
report(holt_fit_AMN)

# MAN model
holt_fit_MAN <- lux_export |>
  model(
    `Holt's method` = ETS(Exports ~ error("M") + trend("A") + season("N"))
  ) 

# have a look at the parameters
report(holt_fit_MAN)

# MMN model
holt_fit_MMN <- lux_export |>
  model(
    `Holt's method` = ETS(Exports ~ error("M") + trend("M") + season("N"))
  ) 

# have a look at the parameters
report(holt_fit_MMN)

# 3. Run model with different values of the parameter(s). 
# Plot it against parameter(s) values. How each parameter does impact the forecast?

# As alpha increases, more importance is given to present observations for the determination of the level (short memory).

# As beta increases, more importance is given to present variations in the level with respect to past level variations (trends, T_t-1).

par(mfrow=c(2,2))

for(i in seq(0.5, 0.9, 0.2)){
  for(j in seq(0.1, 0.5, 0.2)){
    
    holt_par <- forecast::holt(lux_export$Exports, alpha = i, beta = j,
                               initial = "optimal", h = 1)
    
    alpha_beta_txt = paste("Holt's alpha and beta:", i, j, sep=" ")
    rmse = round(sqrt(sum(holt_par$residuals^2)/length(holt_par$residuals)),2)
    rmse_txt = paste("rmse:", rmse, sep=" ")
    title_txt = paste(alpha_beta_txt, rmse_txt, sep =" ")
    
    plot(holt_par, main = title_txt, PI=FALSE)
    lines(fitted(holt_par), lwd=2, col="red")
  }
}

par(mfrow=c(1,1))

# 4. Provide forecast for 5 steps ahead. Does your prediction look good? Please, explain.

# Yes, the prediction looks good because e.g., it is increasing as h increases (taking into account the trend).

# MMN model
holt_fit_MMN <- lux_export |>
  model(
    `Holt's method` = ETS(Exports ~ error("M") + trend("M") + season("N"))
  ) 
# have a look at the parameters
report(holt_fit_MMN)

# components
components(holt_fit_MMN) |>
  autoplot() +
  labs(title = "ETS components")

# forecast
holt_fit_MMN |> 
  forecast(h = 5) |>
  autoplot(lux_export)+
  labs(title="Luxembourg export, ETS(MMN)")

# With forecast, linear Holt case

par(mfrow=c(1,1))

holt_5h <- forecast::holt(lux_export$Exports,
                           initial = "optimal", h = 5)

summary(holt_5h)

plot(holt_5h)
lines(fitted(holt_5h), lwd=2, col="red")

