#Example application for CLVTools

#load libraries
library(data.table) #for data handling
library(lubridate) #for dates
library(CLVTools)
library(bit64) #for very large integers

# source all required helper functions
source("functions/f_BuildCohorts.r") #to easily create customer cohorts

## Data preparation ----
data.transactions <- fread("data/transactions_allCohorts.csv")
#only select relevant variables
#Make sure to also fix the naming of variables 
setnames(data.transactions, c("CUSTNO", "ORDER_DATE", "EXT_PRICE"), c("Id", "Date", "Price"))
data.transactions <- data.transactions[, list(Id, Date, Price)]


# get rid of the time stamp if necessary
#data.transactions[, Date:= substr(Date, 1, 10)]
# fix the date
data.transactions[, Date:=ymd(Date)]

# sum up transactions per day
data.transactions <- data.transactions[, list(Price=sum(Price)), by=list(Id, Date)]

# Add Cohort Information -----------------------
#note: we use "month" here to define cohorts
temp <- f_BuildCohorts(data.transactions, min(data.transactions$Date), max(data.transactions$Date),option = "month", id.var = "Id", date.var = "Date")
data.transactions <- temp$Data
data.transactions <- data.transactions[, .(Id, Date, Price, Cohort)]

#define relevant cohorts
#here we use three monthly cohorts to build one cohort. #change cohort numbers!
cohort.list <- list(c(1,2,3), c(4,5,6), c(7,8,9), c(10,11,12), c(13,14,15))
#for two monthy cohorts:
#cohort.list <- list(c(1,2), c(3,4), c(5,6), c(7,8), c(9,10))
cohort.list <- list(c(1,2,3))

#remove data that is not used
#data.transactions <- data.transactions[Cohort %in% unlist(cohort.list)]

#add new cohort info based on the cohort list
#this will provide a new cohort nummer starting at 1 according to the cohort list
for(i in 1:length(cohort.list)){
  data.transactions[Cohort %in% cohort.list[[i]], Cohort.new:=i]
}
#remove old cohort information
data.transactions[, Cohort:=NULL]

data.transactions <- data.transactions[Cohort.new==1]



# Create a clvdata object CLVTools -----------------------
# initialize the clvdata object from the CLVTools package
clvd.mydata <- clvdata(data.transactions,
                       estimation.split = 104, #estimation period in weeks
                       time.unit = "week", #unit of measurement
                       date.format="ymd", #format of the date in the data
                       name.id = "Id", # name of the id variable in the data
                       name.date = "Date", #name of the date variable in the data
                       name.price = "Price") #name of the price variable in the data. We do not use that here.

#check descriptives
summary(clvd.mydata)
plot(clvd.mydata)


# Basic Pareto/NBD model from CLVTools -----------------------
#estimate the standard Pareto/NBD model
pnbd.standard <- pnbd(clvd.mydata, optimx.args = list(control = list(trace=5)))

#check the estimated model
summary(pnbd.standard)
plot(pnbd.standard)

#Predict
pnbd.standard.prediction <- predict(pnbd.standard)


# Check MAE and RMSE -----------------------
library(forecast)
accuracy(pnbd.standard.prediction$CET, pnbd.standard.prediction$actual.x)


