library(data.table)
GlobalWarmingTemperature <- fread("Datasets/global")

#load in the data 
library(readxl)
GlobalWarming_Data <- read.csv("/Users/nicol/OneDrive/Desktop/PSY6422_files/PSY6422-project/global-warming-annual-temperature-anomaly.csv")
GlobalWarming_Data <- read_excel("/Users/nicol/Downloads/global-warming-annual-temperature-anomaly.z



#load necessary packages 
library(tidyverse)
library(AER)
library(plotly)
library(naniar)
library(ggplot2)

#Install and load animation package
install.packages("gganimate")
library(gganimate)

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
  geom_point(size = 2) + geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  labs(title = "Year vs. Global Temperature Anomaly by Region",
       color = "Entity") 
       

#initial visualisation for longitudinal data - create a spaghetti plot to see overall trends
ggplot(data = GlobalWarming_Data, mapping = aes(x = Year, y = Global.temperature.anomaly, group = Entity )) +
  geom_line() +
  labs(title = "Difference in Mean Temperature by Year")
  
  #Final visualisation - a heatmap showing trends in Global warming since 1850
  
  
  Temperature_heatmap <- GlobalWarming_Data %>%
  ggplot(mapping = aes(x = Year, y = Entity, fill = Global.temperature.anomaly)) +
  geom_tile() +
  scale_fill_viridis_c(option = "rocket") +
  labs(title = "Heatmap of Global Temperature Increase ",
       subtitle = "Global Warming from 1850 to 2026",
       x = "Year", y = "Mean Temperature difference", fill = "Mean Temperature Difference") +
  theme(axis.text.y = element_text(size = 6))

Temperature_heatmap

#Make the heatmap interactive 
ggplotly(Temperature_heatmap)

head(GlobalWarming_Data$Year)

ggplot(GlobalWarming_Data,
aes(x = Global.temperature.anomaly,
y = Year)) + ggridges::geom_density_ridges()


ggplot(GlobalWarming_Data, aes(x = Year, y = as.factor(Global.temperature.anomaly), fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 3, rel_min_height = 0.01) +
  scale_fill_viridis_c(option = "C") +
  labs(title = "Mean Temperature Differences by Year",
       x = "Year", y = "Mean Temperature Difference (°C)")
       
       
       
p_scatter <- ggplot(GlobalWarming_Data, aes(x = Year, y = Global.temperature.anomaly, color = Entity)) +
  geom_point() +
  labs(title = "Mean Temperature Differences by Year")

p_scatter

ggplotly(p_scatter)
  
  
  
#Ridges visualisation - I think there is too much data (i.e years) for this to work 
ggplot(GlobalWarming_Data, aes(x = Global.temperature.anomaly,
y = as.factor(Year), fill = after_stat(x))) +
geom_density_ridges_gradient(
scale = 2, rel_min_height = 0.01
) + scale_fill_viridis_c(option = "C") +
labs(title = "Mean Temperature Differences by Year",
x = "Mean Temperature Difference (°C)", 
y = "Year",
fill = "Temperature Increase"
) +
theme_minimal()


animated_GlobalWarming <- GlobalWarming_Data %>%
  ggplot(aes(x = Year, y = Global.temperature.anomaly, colour = Entity)) +
  geom_point(size = 5) +
  labs(
    title = "Mean Temperature Differences by Year",
    subtitle = "Year: {frame_time}",
    y = "Mean Temperature Difference (°C)"
  ) +
  transition_time(Year) +
  shadow_mark() +
  theme_minimal(base_size = 14)
renderer = gifski_renderer(file = animated_GlobalWarming.gif)
animated_GlobalWarming


install.packages("gifski")
install.packages("png")
library(gifski)
library(png) 
