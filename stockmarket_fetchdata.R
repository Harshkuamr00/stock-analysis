library(jsonlite)
library(httr)
library(dplyr)
library(DBI)
library(RMySQL)

# Connect to MySQL
conn <- dbConnect(
  RMySQL::MySQL(),
  dbname = "basecamp",
  host = "localhost",
  port = 3306,
  user = "Rsql",
  password = "1234",
  client.flag = as.integer(bitwOr(65536L, 128L))
)

# API key and symbol
api_key <- "00S2AU0YMUW0XFKL"
symbol <- "IBM"

# Fetch monthly data
url_monthly <- paste0(
  "https://www.alphavantage.co/query?",
  "function=TIME_SERIES_MONTHLY",
  "&symbol=", symbol,
  "&apikey=", api_key
)

response_monthly <- GET(url_monthly)
data_monthly <- content(response_monthly, "text") %>% fromJSON(flatten = TRUE)

# Extract time series data
time_series_monthly <- data_monthly[["Monthly Time Series"]]
stock_df_monthly <- as.data.frame(do.call(rbind, time_series_monthly), stringsAsFactors = FALSE)
stock_df_monthly$timestamp <- as.POSIXct(rownames(stock_df_monthly), format = "%Y-%m-%d")
colnames(stock_df_monthly) <- gsub("^\\d+\\. ", "", colnames(stock_df_monthly))
stock_df_monthly <- stock_df_monthly[, c("timestamp", "open", "high", "low", "close", "volume")]
stock_df_monthly[, 2:ncol(stock_df_monthly)] <- lapply(stock_df_monthly[, 2:ncol(stock_df_monthly)], as.numeric)

# Print the first few rows
head(stock_df_monthly)

# Insert data into MySQL
dbWriteTable(
  conn,
  name = "stock_data_ibm_monthly",
  value = stock_df_monthly,
  append = TRUE,
  row.names = FALSE
)

## fetch daily data (last 100 days)
# Fetch daily data (last 100 days)
url_daily <- paste0(
  "https://www.alphavantage.co/query?",
  "function=TIME_SERIES_DAILY",
  "&symbol=", symbol,
  "&apikey=", api_key
)

response_daily <- GET(url_daily)
data_daily <- content(response_daily, "text") %>% fromJSON(flatten = TRUE)

# Extract time series data
time_series_daily <- data_daily[["Time Series (Daily)"]]
stock_df_daily <- as.data.frame(do.call(rbind, time_series_daily), stringsAsFactors = FALSE)
stock_df_daily$timestamp <- as.POSIXct(rownames(stock_df_daily), format = "%Y-%m-%d")
colnames(stock_df_daily) <- gsub("^\\d+\\. ", "", colnames(stock_df_daily))
stock_df_daily <- stock_df_daily[, c("timestamp", "open", "high", "low", "close", "volume")]
stock_df_daily[, 2:ncol(stock_df_daily)] <- lapply(stock_df_daily[, 2:ncol(stock_df_daily)], as.numeric)

# Print the first few rows
head(stock_df_daily)

# Insert data into MySQL
dbWriteTable(
  conn,
  name = "stock_data_ibm_daily",
  value = stock_df_daily,
  append = TRUE,
  row.names = FALSE
)


# close the connection
dbDisconnect(conn)


# Data summary function
data_summary <- function(data) {
  print(sapply(data, class))
  print(head(data))
  print(summary(data))
  print(str(data))
  print(colSums(is.na(data)))
}

# Apply data summary
data_summary(stock_df_monthly)
data_summary(stock_df_daily)


# Outlier plotting function
ploting_outliers <- function(data, col_name) {
  boxplot(data[[col_name]], na.rm = TRUE, main = paste0("Boxplot of ", col_name))
}

# Plot outliers for monthly data
ploting_outliers(stock_df_monthly, "open")
ploting_outliers(stock_df_monthly, "high")
ploting_outliers(stock_df_monthly, "low")
ploting_outliers(stock_df_monthly, "close")
ploting_outliers(stock_df_monthly, "volume")

# Outlier handling function
handle_outliers <- function(data, col_name) {
  Q1 <- quantile(data[[col_name]], 0.25, na.rm = TRUE)
  Q3 <- quantile(data[[col_name]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  median_value <- median(data[[col_name]], na.rm = TRUE)
  outlier_mask <- data[[col_name]] < lower_bound | data[[col_name]] > upper_bound
  
  num_replaced <- sum(outlier_mask, na.rm = TRUE)
  data[outlier_mask, col_name] <- median_value
  
  cat(sprintf("Column '%s': %d outliers replaced with median (%.2f)\n", col_name, num_replaced, median_value))
  return(data)
}

# Apply outlier handling for monthly data
cols_to_process <- c("high", "low", "volume")
for (col in cols_to_process) {
  stock_df_monthly <- handle_outliers(stock_df_monthly, col)
  stock_df_daily<-handle_outliers(stock_df_daily, col)
}

# Plot outliers after handling
ploting_outliers(stock_df_monthly, "high")
ploting_outliers(stock_df_monthly, "low")
ploting_outliers(stock_df_monthly, "volume")

ploting_outliers(stock_df_daily, "high")
ploting_outliers(stock_df_daily, "low")
ploting_outliers(stock_df_daily, "volume")


## create year, month , day

x<-as.Date(stock_df_monthly$timestamp)
y<-as.Date(stock_df_daily$timestamp)

df_daily$timestamp<-y
df_monthly$timestamp<-x

month<-as.numeric(format(x,'%m'))
date<-as.numeric(format(y,'%d'))
year<-as.numeric(format(x, "%Y"))


df_daily<-cbind(stock_df_daily, date)
df_monthly<-cbind(stock_df_monthly, month)
df_yearly<-cbind(stock_df_monthly,year)

head(df_daily)
head(df_monthly)
head(df_yearly)
#df_monthly<-subset(df_monthly, select = -month)
#stock_df_monthly<-subset(stock_df_monthly, select = -month)
head(stock_df_monthly)
head(df_monthly)
#----------------------------------------------------------------------
  
## time series analysis 
###Trends and patterns over time, especially for closing prices.
## observe closing price over the monthly trend
library(ggplot2)
## maximum and minumum closing vlaue
mx_closing_monthly<- max(df_monthly$close)
min_closing_monthly<- min(df_monthly$close)
print(paste0("Maximum closing value :",mx_closing_monthly))
print(paste0("Minimum closing value :",min_closing_monthly))

# Convert timestamp to month name
df_monthly$month_name <- format(stock_df_monthly$timestamp, "%B")
head(df_monthly)
df_sorted<-df_monthly[order(df_monthly$timestamp),] # arrange 

head(df_sorted)
# Aggregate: Calculate the mean closing price for each month
stock_monthly_close <- aggregate(close ~ month_name, data = df_sorted, FUN = mean)

library(ggplot2)

# Plot the monthly average closing prices
monthly_plot <- ggplot(stock_monthly_close, aes(x = month_name, y = close, group = 1)) +
  geom_line(color = "blue") +  # Use geom_line for trends
  geom_point(color = "red") +  # Add points for each month
  ggtitle("Monthly Average Closing Price") +
  xlab("Month") +
  ylab("Average Close") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels for readability

monthly_plot

## finding the coorelation
correlation<-cor(df_monthly$month,df_monthly$close,method = 'pearson')
print(paste0("Correlation of month over close price is ",correlation))

#---------------------------------------------------------------------------------------------------------

## daily trend analysis
min_daily<-min(df_daily$day)
max_daily<-max(df_daily$day)
print(paste0("Minimum close value is :",min_daily))
print(paste0("Maximum close value is :",max_daily))

head(df_daily)
df_daily$day_of_week <- weekdays(as.Date(df_daily$timestamp)) ## changing weekdays
head(df_daily)
write.csv(df_daily,"daily_ibm_stock_data.csv")
write.csv(df_monthly,"monthly_ibm_stocm_data.csv")
write.csv(df_yearly,"yearly_ibm_stock_data.csv")
## aggregate
stock_daily_close<-aggregate(close ~ day_of_week, data = df_daily ,FUN = "mean")

## plot daily trend
daily_plot<-ggplot(data= stock_daily_close, aes(x= day_of_week, y= close, group = 1))+
  geom_line(color = "blue") +  # Use geom_line for trends
  geom_point(color = "red") +  # Add points for each day
  ggtitle("Daily Average Closing Price") +
  xlab("Day of week") +
  ylab("Average Close") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

daily_plot
## finding the coorelation
correlation<-cor(df_daily$date,df_daily$close,method = 'pearson')
print(paste0("Correlation of month over close price is ",correlation))
# trend is negative
#------------------------------------------------------------------------------------

## yearly trend analysis
min_yearly<-min(df_yearly$year)
max_yearly<-max(df_yearly$year)
print(paste0("Maximum closing value is ",max_yearly))
print(paste0("Minimum closing value is ",min_yearly))

## aggreate
stock_yearly_close<-aggregate(close ~ year,data = df_yearly,FUN = "mean")

## yearly plot 
yearly_plot<-ggplot(data = stock_yearly_close,aes(x=year,y=close,goup=1))+
  geom_line(color = "blue") +  # Use geom_line for trends
  geom_point(color = "red") +  # Add points for each year
  ggtitle("Yearly Average Closing Price") +
  xlab("Years") +
  ylab("Average Close") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

yearly_plot
## corelation
correlation<-cor(df_yearly$year,df_yearly$close,method = 'pearson')
print(paste0("Correlation of month over close price is ",correlation))


#-------------------------------------------------------------------------------------

## feature scalling
### by doing training set perform better when feature are scaled 

## Feature scaling for monthly data
df_monthly$scaled_close <- scale(stock_df_monthly$close)
df_monthly$scaled_volume <- (df_monthly$volume - min(df_monthly$volume)) / (max(df_monthly$volume) - min(df_monthly$volume))

## feature scaling for daily data
df_daily$scaled_close <- scale(df_daily$close)
df_daily$scaled_volume <- (df_daily$volume - min(df_daily$volume)) / (max(df_daily$volume) - min(df_daily$volume))

## feature scaling for yearly data
df_yearly$scaled_close<-scale(df_yearly$close)
df_yearly$scaled_volume<-(df_yearly$volume- min(df_yearly$volume)) / (max(df_yearly$volume)) - min(df_yearly$volume)
## hypothesis testing
# Compare monthly vs. daily closing Vs yearly closing prices
monthly_close <- df_monthly$close
daily_close<-df_daily$close
yearly_close<-df_yearly$close

# Perform t-test
t_test_result <- t.test(monthly_close, daily_close)
t_test_result2<-t.test(yearly_close,monthly_close)
print(t_test_result)
print(t_test_result2)

#----------------------------------------------------------------------------------


#---------------------------------------------------------------
  
## visualize the correaltion
library(corrplot)
# Correlation matrix for monthly data
cor_matrix_monthly <- cor(df_monthly[, c("open", "high", "low", "close", "volume","month")], use = "complete.obs")
print(cor_matrix_monthly)
corel_monthly<-corrplot(cor_matrix_monthly, method = 'circle')

# Correlation matrix for daily data
head(df_monthly)
cor_matrix_daily <- cor(df_daily[, c("open", "high", "low", "close", "volume","date")], use = "complete.obs")
print(cor_matrix_daily)
corel_daily<-corrplot(cor_matrix_daily,method = 'circle')

# correlation matrix for yearly data
cor_matrix_yearly<-cor(df_yearly[,c("open","high","low","close","volume","year")], use = "complete.obs")
print(cor_matrix_yearly)
corel_yearly<-corrplot(cor_matrix_yearly,method = 'circle')
#------------------------------------------------------------------------------------------------------

library(forecast)

# Convert monthly data to time series object
ts_monthly <- ts(df_monthly$close, frequency = 12)
ts_daily<-ts(df_daily$close,frequency = 30)
ts_yearly<-ts(df_yearly$close)

# Fit ARIMA model
fit_month <- auto.arima(ts_monthly)
fit_daily<- auto.arima(ts_daily)
fit_yearly<-auto.arima(ts_yearly)
# Forecast next 12 months
forecast_result_daily <- forecast(fit_daily, h = 7)
forecast_result_monthly<-forecast(fit_month,h=12)
forecast_result_yearly<-forecast(fit_yearly,h=5)

# Print forecast
print(forecast_result_daily)

# Plot forecast
plot(forecast_result_monthly, main = "Monthly Closing Price Forecast", ylab = "Closing Price", xlab = "Time")
plot(forecast_result_daily, main = "Daily Closing Price Forecast", ylab = "Closing Price", xlab = "Time")
plot(forecast_result_yearly, main = "Yearly Closing Price Forecast", ylab = "Closing Price", xlab = "Time")
