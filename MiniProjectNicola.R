library(data.table)
GlobalWarmingTemperature <- fread("Datasets/global")

#load in the data 
library(readxl)
GlobalWarming_Data <- read.csv("/Users/nicol/OneDrive/Desktop/PSY6422_files/PSY6422-project/global-warming-annual-temperature-anomaly.csv")
GlobalWarming_Data <- read_excel("/Users/nicol/Downloads/global-warming-annual-temperature-anomaly.z


#install necessary packages 
library(tidyverse)
library(ggalluvial)
library(ggridges)
library(AER)
library(plotly)
library(naniar)

#view data to see headings 
summary(GlobalWarming_Data)
head(GlobalWarming_Data)

#check for missing data 
vis_miss(GlobalWarming_Data)

#insepct dataset 
names(GlobalWarming_Data)
dim(GlobalWarming_Data)
table(GlobalWarming_Data$code)
View(GlobalWarming_Data)
glimpse(GlobalWarming_Data)

#Create a scatter plot to view trends in data
plot(GlobalWarming_Data$Year, GlobalWarming_Data$Global.temperature.anomaly,
     main = "Year vs. Global Temperature Anomaly",
     xlab = "Year",
     ylab = "Difference in Mean Temperature",
     pch = 16,        
     col = "darkblue", 
     cex = 1.2)       

# Add a simple linear regression line to show the trend
model <- lm(Global.temperature.anomaly ~ Year, data = GlobalWarming_Data)
abline(model, col = "red", lwd = 3, lty = 2)

#Scatterplot to see general trends in data
ggplot(data = GlobalWarming_Data, aes(x = Year, y = Global.temperature.anomaly)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(title = "Year vs. Global Temperature Anomaly", x = "Year", y = "Difference in Mean Temperature")

#Scatterplot showing differences for differences in regions 
  ggplot(GlobalWarming_Data, aes(x = Year, y = Global.temperature.anomaly, color = as.factor(Entity))) +
  geom_point(size = 2) +
  labs(title = "Year vs. Global Temperature Anomaly by Region",
       color = "Entity")

#initial visualisation for longitudinal data - create a spaghetti plot to see overall trends
ggplot(data = GlobalWarming_Data, mapping = aes(x = Year, y = Global.temperature.anomaly, group = Entity )) +
  geom_line() +
  labs(title = "Difference in Mean Temperature by Year")
  
  #Final visualisation - a heatmap showing trends in Global warming since 1850
  
  