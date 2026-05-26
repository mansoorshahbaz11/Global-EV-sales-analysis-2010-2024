library(ggplot2)
library(dplyr)
library(tidyr)
library(forecast)
library(randomForest)
library(tseries)
library(tsutils)
library(tidyverse)  # For data manipulation
library(cluster)    # For clustering algorithms
library(factoextra)
data.1 = read.csv(file.choose(), header = TRUE)
View(data.1)

##  Trend Analysis: How have EV stock share and sales share evolved over-time in different regions?
EV <- filter(data.1, parameter %in% c("EV sales share", "EV stock share"),category %in% "Historical")
View(EV)

sapply(data.1,class)


EV <- EV[(EV$region != "Rest of the world") & (EV$category == "Historical"), ]


EV_sum <- EV %>%
  group_by(year,parameter,region,category) %>%
  summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop")

View(EV_sum)
ggplot(EV_sum, aes(x = year, y = total_value, color = parameter, group = parameter)) +
  geom_line(size = 1) +  # Use line plot for trend analysis
  geom_point(size = 2) +
  facet_wrap(~region) +
  labs(
    title = "Trend of EV Stock Share and Sales Share Over Time by Region",
    x = "Year",
    y = "Percentage",
    color = "Parameter"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5))




## Q2 Regional Comparison: Which regions have shown the highest growth in EV adoption, and what factors might explain these differences?


EV2 = data.1
View(EV2)

options(scipen = 999)

EV_stock <- EV2[(EV2$parameter == "EV stock") & !(EV2$region %in% c("World", "Rest of the world")) & (EV2$category == "Historical"),]

View(EV_stock)


#FCEV stands for fuel cell electric vehicle
#PHEV stands for Plug-In Hybrid Electric Vehicle
#BEV stands for Battery Electric Vehicle

EV_stock_growth <- EV_stock %>%
   arrange(region,year,mode,powertrain) %>%   group_by(region,mode,powertrain) %>%
  mutate(growth_rate = (value - lag(value)) / lag(value)*100)


View(EV_stock_growth)

write.csv(EV_stock_growth,"EV Stock Growth.csv", row.names = FALSE )

#Taking average 
EV_stock_growth_avg <- EV_stock %>%
  arrange(region,year,mode,powertrain) %>%   group_by(region,mode,powertrain) %>%
  mutate(growth_rate = (value - lag(value)) / lag(value)*100) %>%
  summarise(avg = mean(growth_rate,na.rm = TRUE),.groups = 'drop')


View(EV_stock_growth_avg)

top_regions <- EV_stock_growth_avg %>%
  top_n(10,avg)

View(top_regions)


ggplot(EV_stock_growth_avg %>% filter(region %in% top_regions$region), aes(x = interaction(powertrain,mode, sep = " / "), y = avg, fill = region, group = region)) +
  geom_bar(stat = "identity",position = "dodge") +
  facet_wrap(~region)+
  theme_minimal() +
  labs(title = "Regional EV Stock Growth", y = "Growth Rate (%)", x = "Powertrain / Mode", fill = "Regions")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5))


#LM

#Summarize trends by year


annual_summary <- data.1 %>%
  filter(!(region %in% c("Rest of the world", "World"))) %>%
  filter(category == "Historical") %>%
  group_by(region, year) %>%
  summarize(
    total_ev_stock = sum(value[parameter == "EV stock"]),
    total_ev_sales = sum(value[parameter == "EV sales"]),
    stock_share = mean(value[parameter == "EV stock share"]),
    sales_share = mean(value[parameter == "EV sales share"]),
    charging_points = sum(value[parameter == "EV charging points"]),
    .groups = "drop_last"
  )

View(annual_summary)

model <- lm(total_ev_sales ~ stock_share + sales_share + charging_points, data = annual_summary)
summary(model) #The multiple R sq value is 93.22% which defines these independent factor can define 91% variation of data in dependent variable.

library(car)
vif(model)

Confint(model,level = 0.99)
#p value is quite small which explains data is quite significant


# #Q:3 Powertrain Focus: How do different powertrain types (e.g., BEV, PHEV) compare in terms of 
# sales growth across various regions?

sales_growth <- data.1 %>%
  filter(parameter == "EV sales" & powertrain %in% c("BEV", "PHEV") & category == "Historical" & !(region %in% c("Rest of the world","World")),)
View(sales_growth)


# write.csv(sales_growth, "sales_growth.csv",row.names = TRUE)

sales <- sales_growth %>%
  arrange(region,powertrain,year) %>%
  group_by(region, powertrain) %>%
  mutate(growth_rate2 = (value - lag(value))/lag(value)*100) %>%
  na.omit()

View(sales)

sales_avg <- sales %>%
  group_by(region,powertrain,year) %>%
  summarise(growth_avg = mean(growth_rate2,na.rm = TRUE), .groups = "drop")

View(sales_avg)


write.csv(sales_avg, "sales_avg.csv",row.names = TRUE)

ggplot(sales_avg, aes(x = year, y = growth_avg, color = powertrain, group = powertrain)) +
  geom_line() +
  facet_wrap(~region) +
  theme_minimal() +
  labs(title = "Year-on-Year EV Sales Growth by Region and Powertrain",
       x = "Year",
       y = "Growth Rate (%)",
       color = "Powertrain") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#Applying regression analysis

#Regression Analysis

sales_avg$region <- as.factor(sales_avg$region)
sales_avg$powertrain <- as.factor(sales_avg$powertrain)

reg <- lm(growth_avg ~ region*powertrain*year , data = sales_avg)
summary(reg)


# Q4: Forecasting Future Trends: Can we forecast future EV sales and stock share using historical 
# data? What models (e.g., ARIMA, Random Forest) provide the best predictions?
  

ev_sales_fc <- data.1 %>%
   filter(parameter == "EV sales share" & category == "Historical",) %>%
  arrange(year) %>%
  group_by(year) %>%
  summarise(EV_Sales = mean(value, na.rm = TRUE), .groups = 'drop')

  
ev_stock_fc <- data.1 %>%
  filter(parameter == "EV stock share" & category == "Historical")%>%
  arrange(year) %>%
  group_by(year) %>%
  summarise(EV_Stock = mean(value, na.rm = TRUE), .groups = 'drop')

View(ev_sales_fc)

View(ev_stock_fc)


ev_sales_fc <- ev_sales_fc %>%
  arrange(year)

ev_stock_fc <- ev_stock_fc %>%
  arrange(year)

ggplot(ev_sales_fc, aes(x = year, y = EV_Sales)) +
  geom_line() + geom_bar(stat = 'Identity')+
  labs(title = "EV Sales Over Time", x = "Year", y = "AVG Sales")

ggplot(ev_stock_fc, aes(x = year, y = EV_Stock)) +
  geom_line() + geom_bar(stat = 'Identity') +
  labs(title = "EV Stock Over Time", x = "Year", y = "AVG Stock")


cma <- cmav(sales_ts,ma = 5,outplot = 1, fill = FALSE)

sum(is.na(cma))  # Count the number of missing values in `cma`
cma_clean <- na.omit(cma)


coxstuart(cma_clean)




sales_ts <- ts(ev_sales_fc$EV_Sales, start = c(min(ev_sales_fc$year)), frequency = 1)
sales_ts
ndiffs(sales_ts)

# # Fit the ARIMA model
# arima_model <- auto.arima(sales_ts)
# arima_model
# 
# checkresiduals(arima_model)
# 
# future_arima1 <- forecast(arima_model, h = 5)  # Forecast next 5 years
# future_arima1
# 
# autoplot(future_arima) +
#   ggtitle("ARIMA Forecast for EV Sales") +
#   xlab("Year") +
#   ylab("Sales") +
#   theme_minimal()
# 
# # Create a time series object for EV stock
# sales_ts_s <- ts(ev_stock_fc$EV_Stock, start = c(min(ev_sales_fc$year)), frequency = 1)
# sales_ts_s
# ndiffs(sales_ts_s)
# 
# 
# arima_model <- auto.arima(sales_ts_s)
# arima_model
# 
# checkresiduals(arima_model)
# 
# future_arima2 <- forecast(arima_model, h = 5)  # Forecast next 5 years
# future_arima2
# 
# autoplot(future_arima) +
#   ggtitle("ARIMA Forecast for EV Stock") +
#   xlab("Year") +
#   ylab("Sales") +
#   theme_minimal()
# 
# 




merged_data <- full_join(ev_sales_fc, ev_stock_fc, by = "year")


# Create time series objects
sales_ts <- ts(merged_data$EV_Sales, start = min(merged_data$year), frequency = 1)
stock_ts <- ts(merged_data$EV_Stock, start = min(merged_data$year), frequency = 1)


ndiffs(sales_ts) #forecasting are non stationary with
ndiffs(stock_ts)



sales_forecast <- forecast(auto.arima(sales_ts), h = 5)
stock_forecast <- forecast(auto.arima(stock_ts), h = 5)




sales_forecast_df <- data.frame(
  year = seq(max(merged_data$year) + 1, by = 1, length.out = length(sales_forecast$mean)),
  Value = as.numeric(sales_forecast$mean),
  Type = "EV_Sales",
  Series = "Forecast"
)



stock_forecast_df <- data.frame(
  year = seq(max(merged_data$year) + 1, by = 1, length.out = length(stock_forecast$mean)),
  Value = as.numeric(stock_forecast$mean),
  Type = "EV_Stock",
  Series = "Forecast"
)


historical_long <- merged_data %>%
  pivot_longer(cols = c(EV_Sales, EV_Stock), names_to = "Type", values_to = "Value") %>%
  mutate(Series = "Historical")

forecast_long <- bind_rows(sales_forecast_df, stock_forecast_df)

combined_data <- bind_rows(historical_long, forecast_long)


ggplot(combined_data, aes(x = year, y = Value, color = Type, linetype = Series)) +
  geom_line(size = 1) +
  labs(
    title = "Time Series Analysis and Forecasting for EV Sales and Stock",
    x = "Year",
    y = "Value",
    color = "Type",
    linetype = "Series"
  ) +
  theme_minimal()


##Question 5: How might changes in policy, such as subsidies or regulations, influence the 
# growth of EV adoption in different regions




# Part 3:


# Question 1: How can the global EV market be segmented based on factors like 
#region, powertrain, and mode of transport?
  

mc = data.1

View(mc)



EV_segmented <- data.1 %>%
  filter(parameter %in% c("EV sales", "EV stock")) %>%
  select(region, powertrain, mode, year, value)

# Perform segmentation
EV_segmented_region <- EV_segmented %>%
  group_by(region) %>%
  summarise(total_value = sum(value, na.rm = TRUE)) %>%
  arrange(desc(total_value))

EV_segmented_powertrain <- EV_segmented %>%
  group_by(powertrain) %>%
  summarise(total_value = sum(value, na.rm = TRUE)) %>%
  arrange(desc(total_value))

EV_segmented_mode <- EV_segmented %>%
  group_by(mode) %>%
  summarise(total_value = sum(value, na.rm = TRUE)) %>%
  arrange(desc(total_value))


# Segment by region
ggplot(EV_segmented_region, aes(x = reorder(region, total_value), y = total_value, fill = region)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "EV Market Segmentation by Region", x = "Region", y = "Total Value")

# Segment by powertrain
ggplot(EV_segmented_powertrain, aes(x = reorder(powertrain, total_value), y = total_value, fill = powertrain)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "EV Market Segmentation by Powertrain", x = "Powertrain", y = "Total Value")

# Segment by mode of transport
ggplot(EV_segmented_mode, aes(x = reorder(mode, total_value), y = total_value, fill = mode)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "EV Market Segmentation by Mode of Transport", x = "Mode of Transport", y = "Total Value")



#Question 2: What are the key drivers of EV sales in different segments, and how do they 
#vary across regions?
  
ev_data = data.1

str(ev_data)


summary(ev_data)
desc(ev_data)

# Filter for EV sales
ev_sales <- ev_data %>%
  filter(parameter == "EV sales" & category == "Historical")

View(ev_sales)
ev_charging <- ev_data %>%
  filter(parameter == "EV charging points")

ev_electricity <- ev_data %>%
  filter(parameter == "Electricity demand")




combine <- ev_sales %>%
  inner_join(ev_charging, by = "year")

View(combine)


cor(combine$value.x, combine$value.y)



# Combine relevant data for correlation analysis
combined_data <- ev_data %>%
  filter(parameter %in% c("EV sales share")) 

combined_data2 <- ev_data %>%
  filter(parameter %in% c("Electricity demand")) 


View(combined_data2)
combo <- combined_data %>%
  inner_join(combined_data2, by = "year")

View(combo)

cor(combo$value.x, combo$value.y)


model <- lm(value.x ~ value.y , data = combo)
model

model2 <- lm(value.x ~ value.y , data = combine)
summary(model2)


#Question 4: Cluster Analysis: Can we identify distinct clusters of regions or categories that exhibit similar 
#EV adoption patterns?


glimpse(data.1)
data_clean <- data.1 %>%
  select(region, category,value) %>%  # Select numeric columns for clustering
  drop_na()                      # Handle missing values
View(data_clean)
# Scale the data
data_scaled <- scale(data_clean$value)

# Determine the optimal number of clusters using the Elbow Method
fviz_nbclust(data_scaled, kmeans, method = "wss")  # Plot Within-Sum-of-Squares (WSS)

# Perform K-means clustering
set.seed(123)  # For reproducibility
kmeans_result <- kmeans(data_scaled, centers = 3)  # Replace 3 with the optimal number of clusters

# Add cluster labels to the original data
data$Cluster <- kmeans_result$cluster

# Visualize clusters (using PCA for 2D visualization)
fviz_cluster(kmeans_result, data = data_scaled, geom = "point", stand = FALSE)

# Analyze the clusters
summary(data %>% group_by(Cluster))

