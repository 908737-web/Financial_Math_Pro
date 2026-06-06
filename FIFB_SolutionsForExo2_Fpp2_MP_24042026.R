###############################################################################
### Forecasting Instruments for Financial Problems ###############################
###############################################################################
rm( list=ls())

#set wd and load libraries
getwd()
#setwd("G:/Il mio Drive/FinancialMathPbForBusiness/2023-2024/Exercises/Exo2")
setwd("C:/Users/Pittavino/Dropbox/Venezia_CaFoscari/Teaching/FMPB/2025-2026/Exercises/Exo2")
require(fpp2)
library(fpp2)
library(readxl)

########################
## Exercise 1
data(books)

## 1.a
plot(books) 
str(books)

## 1.b
paperback <- books[,1]
mod <- ses(y=paperback) ## repeat with alpha=0.1, 0.9; compare...
#check for values between .1 and .9
par(mfrow=c(3,3))
for(i in seq(.1,.9,.1)){
  mymod = ses(paperback, alpha = i)
  plot(paperback, main = paste("SES with alpha parameter value = ", i))
  lines(fitted(mymod), col ="red")
}
par(mfrow=c(1,1))

#Inspect ses model on paperback
attributes(mod)
summary(mod) # for a defined alpha
class(mod)
help(plot.forecast)
plot(mod, PI=T)
lines(fitted(mod), lwd=2, col="red") # add the past forecasts

## 1.c
paperback.ses <- ses(y=paperback) # optimal alpha
summary(paperback.ses) 
plot(paperback.ses, PI=FALSE)
lines(fitted(paperback.ses), lwd=2, col="red") # add the past forecasts
summary(paperback.ses)

## 1.d
## In fact "initial" is the default; change to "simple"
paperback.ses2 <- ses(y=paperback, initial="simple") # optimal alpha
summary(paperback.ses2) 
plot(paperback.ses2, PI=FALSE)
lines(fitted(paperback.ses2), lwd=2, col="red") # add the past forecasts

## 1.e repeat for hardcover
## not much surprising...
hardcover <- books[,2]

#try different values of alpha ofr a ses
par(mfrow=c(3,3))
for(i in seq(.1,.9,.1)){
  mymod = ses(hardcover, alpha = i)
  plot(hardcover, main = paste("SES with alpha parameter value = ", i))
  lines(fitted(mymod), col ="red")
}
par(mfrow=c(1,1))

#optimal model
hardcover.ses = ses(y=hardcover) 
summary(hardcover.ses)
plot(hardcover)
lines(fitted(hardcover.ses), col ="red")
summary(hardcover.ses)

###############################
## Exercise 2

## Paperback and hardcover have a trend. Use the Holt's method

## various choices of alpha and beta
## try with alpha=0.1, 0.5, 0.9 x beta=0.1, 0.5, 0.9
mod <- holt(paperback, alpha=0.9, beta=0.3)
summary(mod)
plot(mod, PI=FALSE)
lines(fitted(mod), lwd=2, col="red") # add the past forecasts

## optimal choices of alpha and beta
paperback.h <- holt(paperback)
summary(paperback.h)
plot(paperback.h, PI=FALSE)
lines(fitted(paperback.h), lwd=2, col="red") # add the past forecasts

## With a damped trend
mod <- holt(paperback, alpha=0.1, beta=0.1, phi=0.9, damped=TRUE)
summary(mod)
plot(mod, PI=FALSE)
lines(fitted(mod), lwd=2, col="red") # add the past forecasts

## optimal choice for damped trend
paperback.d <- holt(paperback, damped=TRUE)
summary(paperback.d)
plot(paperback.d, PI=FALSE)
lines(fitted(paperback.d), lwd=2, col="red") # add the past forecasts

## Using function ETS (Holt with damped trend)
paperback.ets <- ets(y=paperback, model="ZZZ")
summary(paperback.ets)
plot(paperback.ets) ## shows a decomposition

plot(forecast(paperback.ets), PI=FALSE)# shows the forecast, like before
lines(fitted(paperback.ets), lwd=2, col="red") # add the past forecasts

###############################
## Exercise 3

#clean environment
rm(list=ls())

#load data
domo.comp <- read_excel("Domotic2.xlsx")
names(domo.comp)

## data of april = rows c(1:1248)
domo <- as.data.frame(domo.comp[1:1248,c("Date","Time", "Weather_Temperature" )])
str(domo)
plot(x = seq(dim(domo)[1]), y = domo$Weather_Temperature, type= "l", ylab= "Temperature", xlab ="Time point")

## To make hourly average, one makes average every 4 data
## One way
temp.avg <- matrix(domo$Weather_Temperature, nc=4, byrow=TRUE)
temp.avg <- apply(temp.avg, 1, mean)
temp.ts <- ts(temp.avg, frequency=24, start=c(18,1))
plot(temp.ts)

## Forecasting using a H-W method, seasonality is 24
temp.hw <- hw(temp.ts, damped=FALSE, seasonal="additive")
summary(temp.hw)
plot(temp.hw, PI=FALSE)
lines(fitted(temp.hw), lwd=2, col="red") # add the past forecasts

## add the observed data from may
## Exclude hour 7:00 - 7:30 because we don't have the final observation at 7:45
may.obs = as.data.frame(domo.comp[1249:1372,c("Date","Time", "Weather_Temperature" )])
temp.may.avg = matrix(may.obs$Weather_Temperature, nc=4, byrow=TRUE)
temp.may.avg <- apply(temp.may.avg, 1, mean) # na.rm is needed here
temp.may.ts <- ts(temp.may.avg, frequency=24, start=c(31,1))
lines(temp.may.ts, col="darkorange")## not so bad...

## With CO2_Comedor_Sensor
names(domo.comp)
df = as.data.frame(domo.comp[1:1248,c("Date","Time", "CO2_Comedor_Sensor" )])
plot(x = seq(dim(df)[1]), y = df$CO2_Comedor_Sensor, type ="l")
## probably it won't work because of the non-repeating seasonality

model = ets(y=df$CO2_Comedor_Sensor, model="AAA")
lines(fitted(model), col = "red")
plot(model)

head(df)