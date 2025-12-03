# Time Series Final Project

D <- read.csv("https://nmimoto.github.io/datasets/car.csv", header=T)
source("https://nmimoto.github.io/R/TS-00.txt")
car <- ts(D[,2], start=c(1960,1), freq=12)
# load TSA package while protecting the original acf()
acf1 = acf
library(TSA)
acf = acf1
library(forecast)
car
is.ts(car)        # is it Time Series object?
# True
frequency(car)    # is frequency set?
# 12

#Plot Car Data
plot(car, type="o", main='Car Data')
# Appears non stationary, potentially trending upwards and seasonal
plot(car, type="l", ylab="num of sales")
points(y=car, x=time(car), pch=as.vector(season(car)))
#high car sales in April and May every year

# Plot ACF and PACF 
layout(matrix(1:2, 1,2))
acf(car, lag.max=48)
pacf(car, lag.max=48)
# Spikes every year signal seasonality

# Linear Trend + Seasonality 
# De-seasonalize with monthly average
#--- Take Monthly Averages
Y = car
Mav1  = aggregate(c(Y), list(month=cycle(Y)), mean)$x          #- 1yr long Mtly Av
Y.MtlyAv = ts(Mav1[cycle(Y)], start=start(Y), freq=frequency(Y))  #- Mtly Av
Y.DS     = Y-Y.MtlyAv            # Deseasonalized Y

plot(Y, type="o")               # original
lines(Y.MtlyAv, col="blue")     # seasonal averages

car.DS = Y.DS                  # Deseasonalized
plot(car.DS, type="o", main="De-seasonalized Car Data")

# Fit Line and Check Residuals for Stationary
layout(1) # reset window

#--- Fit line
Reg1 = lm(car.DS ~ time(car.DS))
summary(Reg1)

plot(Reg1$resid, type="o")    # de-seasonalized Car
abline(Reg1, col="red")       # plot regression line
# looks stationary visually

Stationarity.tests(Reg1$resid)
# Large Small Small => All agree Stationary

layout(matrix(1:2, 1,2))
acf(Reg1$resid)
pacf(Reg1$resid)



#### Fit Line + ARMA
Fit11 = auto.arima(car.DS, d=0, D=0, xreg=time(car.DS),
                   stepwise=FALSE, approximation=FALSE)
Fit11
# ARMA(2,0)x(0,1)[12]
# Ar2 slightly insig.

# Check +1
Fit11b = Arima(car.DS, order=c(3,0,0), seasonal=c(0,0,2), xreg=time(car.DS))  # +1 AR and SMA
summary(Fit11b)
# AR2 AR3 and Sma2 insig.
# keep 11 over 11b

Randomness.tests(Fit11$resid)
# Passes all tests Adequate Model

# Try without ar2 because insig term
Fit12 = Arima(car.DS, order=c(1,0,0), seasonal=c(0,0,1), xreg=time(car.DS))
summary(Fit12)
# ARMA(1,0)x(0,1)[12]
# Sma1 slightly insig.

#Check +1
Fit12b = Arima(car.DS, order=c(2,0,0), seasonal=c(0,0,2), xreg=time(car.DS))  # +1 AR and SMA
summary(Fit12b)
# Ar2 and Sma2 insig.
# Keep 12 over 12b

Randomness.tests(Fit12$resid)
# Passes all tests Adequate Model

# Try without sma1
Fit13 = Arima(car.DS, order=c(1,0,0), xreg=time(car.DS))
summary(Fit13)
# all terms sig.

# Check +1
Fit13b = Arima(car.DS, order=c(2,0,0), xreg=time(car.DS))        # +1 AR
summary(Fit13b)
# Ar2 insig.
# Keep 13 over 13b

Randomness.tests(Fit13$resid)
# Passes all tests Adequate Model
# Barely passes BL20

# Will try retrospectively forecasting Fit11, 12, 13 to pick best model
source('https://nmimoto.github.io/R/TS-00.txt')

# Fit11
Pred11 = Rolling1step.forecast(car.DS,
                               window.size=84,        # forecast the last 2 years
                               Arima.order=c(2,0,0),
                               include.mean=TRUE,      # need this for intercept
                               include.drift = FALSE,   #
                               xreg = TRUE,             # NULL=no xreg.  TRUE=Linear Trend is present
                               seasonal = c(0, 0, 1))

# Fit12
Pred12 = Rolling1step.forecast(car.DS,
                               window.size=84,        # forecast the last 2 years
                               Arima.order=c(1,0,0),
                               include.mean=TRUE,      # need this for intercept
                               include.drift = FALSE,   #
                               xreg = TRUE,             # NULL=no xreg.  TRUE=Linear Trend is present
                               seasonal = c(0, 0, 1))


# Fit13
Pred13 = Rolling1step.forecast(car.DS,
                               window.size=84,        # forecast the last 2 years
                               Arima.order=c(1,0,0),
                               include.mean=TRUE,      # need this for intercept
                               include.drift = FALSE,   #
                               xreg = TRUE,             # NULL=no xreg.  TRUE=Linear Trend is present
                               seasonal = c(0, 0, 0))


# Static H=50 step forecast
statitic50 = forecast(Fit13, 50)
statitic50
plot(statitic50)


###### Fit with SARIMA

plot(car, type="o", main='Car Data')

# If you take a difference (Del)
plot(diff(car), type="o")
# flattens linear trend but still seasonality

# seasonal difference Del_12
plot(diff(car,12), type="l")

Stationarity.tests(diff(car,12))
# Large, Small, Small => all agree stationary
# D = 1

# with (d=0, D=1)
plot(diff(car, 12), type="o")

layout(matrix(1:2, 1, 2))
acf(diff(car, 12)  , lag.max=36)
pacf(diff(car, 12) , lag.max=36)

layout(1)

Fit91 = auto.arima(car, d=0, D=1, stepwise=FALSE, approximation=FALSE)
Fit91
# ARIMA(2,0,0)(0,1,2)[12] with drift 
# AR2 and SMA2 insig. 

Randomness.tests(Fit91$residuals)
# inadequate by ML20
# Passes other tests

# Try without AR2 and SMA2
Fit81 = Arima(car, order=c(1,0,0), seasonal=c(0,1,1), include.drift=TRUE )
Fit81
# All terms sig.

Randomness.tests(Fit81$residuals)
# Inadequate by BL20 ML15 ML20

# Static 50-step forecast
Reg2 = lm(car~time(car.DS))
h=50
plot(forecast(Fit13, h, xreg=last(time(car.DS))+(1:h)/frequency(car.DS)))
abline(Reg2, col="red")
