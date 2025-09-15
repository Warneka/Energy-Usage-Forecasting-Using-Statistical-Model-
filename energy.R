# Load Required Libraries:
library(readr)
library(dplyr)
library(lubridate)
library(forecast)
library(tseries)
library(sweep) #similar to broom for time series data. Broom tidiers for forecast pkg
library(tseries)
library(lubridate)
library(tidyverse)
library(timetk)
library(readxl) #read excel data
library(tidyquant)
library(scales)
library(forecast)   #  forecasting pkg
library(DT)  #creating a java based table
library(timekit)
library(stringr) #working with text objects
library(plotly) #for visualizing interactive graphics
library(broom)
library(tibble)
library(gam) #general additive models package.
library(viridis)
library(RColorBrewer)

# Load and Preprocess the Dataset:
# Load the dataset
energy_data <- read.csv("C:\\Users\\shukl\\Desktop\\TimeseriesEnergy\\D202.csv")

# Convert DATE to a date format
energy_data$DATE <- as.Date(energy_data$DATE, format = "%m/%d/%Y")

# Aggregate the data by date
energy_by_date <- aggregate(energy_data["USAGE"], by = energy_data["DATE"], sum)
head(energy_by_date)

# Make sure 'DATE' is in Date format
#energy_by_date$DATE <- as.Date(energy_by_date$DATE)

library(ggplot2)
# Create an interactive line chart
plot <- ggplot(energy_by_date, aes(x = DATE, y = USAGE)) +
  geom_line(color = "blue") +
  labs(title = "Energy Consumption Over Time", x = "Date", y = "Energy Usage") +
  theme_minimal()
plot

energy_by_date<-as.data.frame(energy_by_date,format = "%m/%d/%Y")

min(energy_by_date$DATE)
max(energy_by_date$DATE)

data.ts <- ts(energy_by_date$USAGE, start=c(2016-10-22), frequency=365)

#Data has both trend and seasonality

#Decomposing using MA
dec<-decompose(data.ts,type="additive")
dec$x #original series
dec$seasonal #seasonal indices (guessed based on frequency of ts() object)
dec$trend #trend component
dec$random #random component
dec$figure #seasonal components
dec$type # type of seasonality
plot(dec)

decM<-decompose(data.ts,type="multiplicative")
decM$x #original series
decM$seasonal #seasonal indices (guessed based on frequency of ts() object)
decM$trend #trend component
decM$random #random component
decM$figure #seasonal components
decM$type # type of seasonality
plot(decM)
#Decomposing using stl() and forecasting
#Additive model
dstl<-stl(data.ts,s.window = "periodic")
dstl$time.series#decomposed series

# time series isn't matching up, so check for missing values:
date_range <- seq(min(energy_by_date$DATE), max(energy_by_date$DATE), by=1)
date_range[!date_range %in% energy_by_date$DATE]


# Split the data into training and testing sets

train_data <- ts(data.ts[1:(length(data.ts)-180)], start=c(2016-10-22), frequency=365)
test_data <- data.frame(y = data.ts[(length(data.ts)-179):length(data.ts)])

#Check Stationary

hs_data.ts <- data.ts %>% 
  msts(seasonal.periods = c(180))

# check for stationary
adf.test(hs_data.ts)


# assign final ts object
hs_msts <- test_data %>% 
  msts(seasonal.periods = c(180))

# check for stationary
adf.test(hs_msts)


# Build ARIMA model
arima_model <- auto.arima(train_data)
arima_model
arima_model_alternative <- arima(train_data, order = c(3,1,1))
arima_model_alternative <- forecast(arima_model, h = 30)
model <- auto.arima(train_data, stepwise=TRUE, approximation = TRUE,seasonal = T)
summary(model)

forecast <- forecast(model, h=180, level=95)
plot(forecast)
test_data$yhat <- forecast$mean
test_data$yhat_lower <- forecast$lower
test_data$yhat_upper <- forecast$upper
test_data$error <- test_data$y-test_data$yhat

test_data$date <- seq(as.Date("2018-04-28"), as.Date("2018-10-24"), by=1)
mean(abs(test_data$error))

colors <- c("True Values" = 'black', "Fitted Values" = "steelblue", 'Confidence Interval' = 'lightblue')
ggplot(test_data, aes(x=date, group=1), alpha=1) +
  geom_line(aes(y=y, col='True Values'), size=1) +
  geom_line(aes(y = yhat, col='Fitted Values'), size=1) + 
  geom_ribbon(aes(ymin=yhat_lower, ymax=yhat_upper), fill='lightblue', alpha=0.4) +
  labs(x="Date",
       y="USAGE") +
  ggtitle("ARIMA Forecast of Daily energy consumption") +
  scale_color_manual(values = colors) +
  theme(legend.title=element_blank()) +
  theme(axis.line.x=element_line(color='black', size=0.75, linetype='solid'),
        axis.line.y=element_line(color='black', size=0.75, linetype='solid'),
        panel.background=element_rect('white', 'white', size=0.5),
        legend.key=element_rect(fill='transparent', color='transparent'))


# Plot ARIMA forecast
autoplot(model) + labs(title = "ARIMA Forecast")
checkresiduals(model)

# Evaluate ARIMA model
accuracy(model)

# Build Holt-Winters model

modeldat<- energy_by_date

dim(modeldat)[1]
modeldat[dim(modeldat)[1],1]
modeldat%>%mutate(Date=as.Date(DATE))%>%summary()%>%tk_tbl()
tail(modeldat)%>%knitr::kable()

modeldat%>%ggplot(aes(DATE,USAGE))+geom_line()+
  
  geom_point(alpha = 0.5, color = palette_light()[[1]], shape=20,size=2) +
  labs(title = "consumption", x = "Time", y = "Number of \n Durability Vehicles",
       subtitle = "data from 2016 & 2017") +
  theme_tq()

#split train and test
#modeldat=modeldat%>%mutate(Date=as.Date(DATE))

min(modeldat$DATE)
max(modeldat$DATE)

train <- modeldat %>%
  dplyr::filter(DATE < ymd("2017-12-24"))

test <- modeldat %>%
  dplyr:: filter(DATE >= ymd("2017-12-24"))

######
##Holt-Winters Exponential Smoothing
#Triple Exponential Smoothing, also known as the Holt-Winters method, is one of the many methods or algorithms that can be used to forecast data points in a series, provided that the series is “seasonal”, i.e. repetitive over some period.

#Naive Method
#This is the most primitive forecasting method. The premise of the naive method is that the expected point is equal to the last observed point:
  
  #y^x=1x∑i=1xyi

#Simple Average
#A less primitive method is the arithmetic average of all the previously observed data points. We take all the values we know, calculate the average and bet that that’s going to be the next value. Of course it won’t be it exactly, but it probably will be somewhere in the ballpark, hopefully you can see the reasoning behind this simplistic approach.

#y^x+1=yx

#Single Exponential Smoothing
#y^x=αyx+(1−α)y^x−1

#convert the data into a time series object.

modelseries=modeldat%>%tk_xts()


modelseries%>%timetk::tk_tbl()%>%head()

autoplot(modelseries)+ labs(title = "energy consumption Forecasting", x = "Time", y = "cunsumption",
                            subtitle = "data from 2016 & 2018") 

#Holt-Winters exponential smoothing with trend and without seasonal component.
#l.start can be chosen as the first observation and b.start can be chosen as the difference between the first to observations.

modelseriesforecasts<-HoltWinters(modelseries, gamma=FALSE, l.start=4.52, b.start=1)


sweep::sw_tidy(modelseriesforecasts)%>%knitr::kable()
#Examine the model by exploring the fitted values and observed values, SSE and coefficients of the model.
modelseriesforecasts$seasonal%>%tk_tbl()%>%knitr::kable()
modelseriesforecasts$x%>%tk_tbl()%>%knitr::kable()
modelseriesforecasts$fitted%>%tk_tbl()%>%knitr::kable()

#Graph the observed data versus the model fit to the data.
require(graphics)
#plot(na.omit(modelseriesforecasts))
#autoplot.zoo(modelseriesforecasts)

na.omit(modelseriesforecasts)%>%plot() 
#When gamma is set to TRUE to model seasonal time series, The following error shows up Error in decompose(ts(x[1L:wind], start = start(x), frequency = f), seasonal) : time series has no or less than 2 periods. The series appears to be non seasonal The first value in the time series is usually chosen as the initial value for the level.
#simple exponential smoothing
H1=HoltWinters(modelseries, beta=FALSE, gamma=FALSE)

H2= HoltWinters(modelseries, beta=FALSE, gamma=FALSE, l.start=4.52)

sweep::sw_tidy(H2)%>%knitr::kable()  
#Holt-Winters exponential smoothing with trend and without seasonal component.
modelseriesforecast<-HoltWinters(modelseries,gamma =FALSE)
summary(modelseriesforecast)
sweep::sw_tidy(modelseriesforecast)%>%knitr::kable()
sweep::sw_glance(modelseriesforecast)
#Holts local Trend Method
holt(y=modelseries, h = 12, level = c(90, 95),
     initial = "optimal", alpha = NULL,
     beta = NULL, phi = NULL, lambda = NULL, biasadj = TRUE)%>%tk_tbl()%>%knitr::kable()
mdfit=modelseriesforecasts$fitted%>%timetk::tk_tbl()
mdfit%>%head()%>%knitr::kable()
select=dplyr::select

Date=modeldat%>%select(DATE)%>%slice(-c(1,2))

mdfit1=add_column(Date,fit=mdfit$xhat)

mdfit1%>%head()%>%knitr::kable()
mdfit1%>%tail()%>%knitr::kable()
modeldat%>%ggplot(aes(DATE,USAGE))+geom_line(aes(DATE,USAGE,color="Observed"), size=1.5, linetype=1)+
  
  # remove legend title
  
  theme(legend.title = element_blank()) +
  
  #geom_point(alpha = 0.5, shape=20,size=2) +
  
  #geom_point(aes(x=Date,y=fit),data=mdfit1)+
  
  geom_line(aes(x=DATE,y=fit,color="predicted"),data=mdfit1, size=1.5, linetype=1)+
  
  #  change legend title
  # guides(fill=guide_legend(title="Key")) +
  labs(title = "Predicted Values vs Observed values", x = "Time",y=" Energy consumption")+
  
  theme_tq()
p=modeldat%>%ggplot(aes(DATE,USAGE))+geom_line(aes(DATE,USAGE,color="Observed"), size=1.5, linetype=1)+
  
  #geom_point(alpha = 0.5, shape=20,size=2) +
  
  # geom_point(aes(x=Date,y=fit),data=mdfit1)+
  
  geom_line(aes(x=DATE,y=fit,color="predicted"),data=mdfit1, size=1.5, linetype=1)+
  
  #  change legend title
  # guides(fill=guide_legend(title="Key")) +
  labs(title = "Predicted Values vs Observed values", x = "Time",y=" consumption")+
  
  # remove legend title
  
  theme(legend.title = element_blank()) +
  
  theme_tq()

ggplotly()

modelseriesforecasts2<-forecast(modelseriesforecasts, h=12)

autoplot(modelseriesforecasts2)+labs(y="Durability")+
  labs(title = "Observed values and Forecast Values", x = "Time",y=" Durability Vehicles")

HoltWinters_mod=modelseriesforecasts2%>%timetk::tk_tbl()

# replace white spaces in column names with _

names(HoltWinters_mod)<-gsub("\\s", "_", names(HoltWinters_mod))

HoltWinters_mod%>%knitr::kable()

HoltWinters_mod1=forecast(modelseriesforecasts,level = c(90,95,99), h=12)%>%timetk::tk_tbl()

HoltWinters_mod1=HoltWinters_mod1%>%timetk::tk_tbl()

# replace white spaces in column names with _

names(HoltWinters_mod1)<-gsub("\\s", "_", names(HoltWinters_mod1))

HoltWinters_mod1%>%knitr::kable()
Future_Date=modelseries%>% tk_index()%>%tk_make_future_timeseries(n_future = 12)
HoltWinters_mod1%>%add_column(Future_Date)

pred=cbind.data.frame(Future_Date,HoltWinters_mod1)

pred%>%knitr::kable()

forecast::checkresiduals(modelseriesforecast) #plots histogram and density of residuals
forecast::ggtsdisplay(residuals(modelseriesforecast), lag.max=40, main='HoltWinters Exponenetial smoothing Residuals')


