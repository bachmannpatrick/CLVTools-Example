


#load libraries
library(data.table)
library(lubridate)
library(bit64)
library(CLVTools)
library(fastDummies)

# source all required helper functions
source("functions/f_BuildCohorts.r")


## Data preparation ----
data.transactions <- fread("data/Hackernews_transactions_allCohorts.csv")
data.transactions <- data.transactions[, list(Id, Date)]

# Adjust all formats and dates
#setnames(data.transactions, c("Id", "Date"))

# fix the date
# get rid of the time
#data.transactions[, Date:= substr(Date, 1, 10)]
data.transactions[, Date:=ymd(Date)]

# sum up transactions per day
data.transactions <- unique(data.transactions[,list(Count=sum(.N)),by=c("Id","Date")])


# Add Cohort Information -----------------------
  #note: we use "month" here to define cohorts
  temp <- f_BuildCohorts(data.transactions, min(data.transactions$Date), max(data.transactions$Date),option = "month", id.var = "Id", date.var = "Date")
  data.transactions <- temp$Data
  data.transactions <- data.transactions[, .(Id, Date, Count, Cohort)]
  
  #define relevant cohorts note: the first cohorts are "faulty" due to a strange first date
  #here we use monthly cohorts to build one cohort.
  #cohort.list <- list(c(100), c(101), c(102), c(103), c(104))
  #cohort.list <- list(c(49,50,51), c(52,53,54), c(55,56,57), c(58,59,60), c(61,62,63))
  cohort.list <- list(c(40,41,42), c(43,44,45), c(46,47,48), c(49,50,51), c(52,53,54))
  #for two monthy cohorts:
  #cohort.list <- list(c(100,101), c(102,103), c(104,105), c(106,107), c(108,109))
  
  #remove data that is not used
  data.transactions <- data.transactions[Cohort %in% unlist(cohort.list)]
  
  #add new cohort info based on the cohort list
  #this will provide a new cohort nummer starting at 1 according to the cohort list
  for(i in 1:length(cohort.list)){
    data.transactions[Cohort %in% cohort.list[[i]], Cohort.new:=i]
  }
  #remove old cohort information
  data.transactions[, Cohort:=NULL]


# Create a clvdata object CLVTools -----------------------
  # initialize the clvdata object from the CLVTools package
  clvd.mydata <- clvdata(data.transactions,
                         estimation.split = 104, #estimation period in weeks
                         time.unit = "week", #unit of measurement
                         date.format="ymd", #format of the date in the data
                         name.id = "Id", # name of the id variable in the data
                         name.date = "Date", #name of the date variable in the data
                         name.price = NULL) #name of the price variable in the data. We do not use that here.
  
  #check descriptives
  summary(clvd.mydata)
  plot(clvd.mydata)


# Basic Pareto/NBD model from CLVTools -----------------------
  #estimate the standard Pareto/NBD model
  pnbd.standard <- pnbd(clvd.mydata)
  
  #check the estimated model
  summary(pnbd.standard)
  plot(pnbd.standard)
  
  #Predict
  pnbd.standard.prediction <- predict(pnbd.standard, prediction.end=208) #prediction end: duration of the prediction in weeks or simply specify the end date "2014-01-29".


# Covariates Pareto/NBD model from CLVTools -----------------------
  #extract covariates per customer
  customer.cov <- dummy_cols(unique(data.transactions[, list(Id, Cohort.new)]), select_columns = "Cohort.new")
  
  #add the covariates to the clvdata object
  clv.static<- SetStaticCovariates(clv.data = clvd.mydata, 
                                   data.cov.life = customer.cov, 
                                   data.cov.trans = customer.cov,
                                   names.cov.life = c("Cohort.new_2", "Cohort.new_3", "Cohort.new_4", "Cohort.new_5"), #Cohort.new_1 is baseline
                                   names.cov.trans =c("Cohort.new_2", "Cohort.new_3", "Cohort.new_4", "Cohort.new_5"), #Cohort.new_1 is baseline, 
                                   name.id = "Id")
  
  #estimate the standard Pareto/NBD model
  pnbd.static <- pnbd(clv.static)
  
  #check the estimated model
  summary(pnbd.static)
  plot(pnbd.static)
  
  #Predict
  pnbd.static.prediction <- predict(pnbd.static, prediction.end=208) #prediction end: duration of the prediction in weeks or simply specify the end date "2014-01-29".

