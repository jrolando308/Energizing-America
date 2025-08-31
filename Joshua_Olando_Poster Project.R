# Joshua Olando
# IST 719
# 11 Mar 2025
# Final Project

#load packages
library(ggplot2)
library(maps)
library(mapproj)
library(treemap)
library(tidyverse)


#Collect the data
df <- read.csv("C:\\Users\\jrola\\OneDrive\\Desktop\\Applied Data Science 2024 SU\\IST 719 - Information Visualization\\poster project\\organised_Gen.csv"
               ,header = TRUE
               ,stringsAsFactors = FALSE)


#clean the data
#convert megawatt hours to gigawatt hours
colnames(df)[colnames(df) == "GENERATION..Megawatthours."] <- "generation.gigawatthours"
df$generation.gigawatthours <- df$generation.gigawatthours/1000

#convert gigawatt hours into million gigawatt hours
df$generation.gigawatthours <- df$generation.gigawatthours/1000000

#check for NAs
sum(is.na(df)) #zero found

#remove values for 2022 since it does not have a years worth of data
df <- subset(df, YEAR != 2022)


#build plots
#plot for question: How has the total energy changed over the years in the U.S.?
q1 <- subset(df, STATE == "US-TOTAL" & 
               TYPE.OF.PRODUCER == "Total Electric Power Industry" &
               ENERGY.SOURCE == "Total")
agg.q1 <- aggregate(q1$generation.gigawatthours, list(q1$YEAR), sum)
colnames(agg.q1) <- c('YEAR', 'GWhrs')
ggplot(agg.q1) + 
  aes(x = YEAR, y = GWhrs) +
  geom_line(color = "blue", size = 1.2) +  
  geom_point(color = "red", size = 2) +    
  labs(title = "U.S. Total Energy Production 2001-2021",
       x = "Year",
       y = "Million Gigawatt-Hours") +
  theme_minimal() +                        
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),  
    axis.title.x = element_text(size = 14, face = "bold"),             
    axis.title.y = element_text(size = 14, face = "bold"),             
    axis.text = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1) 
  ) +
  scale_x_continuous(breaks = seq(2001, 2021, by = 2)) +  
  scale_y_continuous(labels = scales::comma)   

#plot for question: What is the recent energy production by states?
library(ggplot2)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

q2 <- subset(df, STATE != "US-TOTAL" & 
               STATE != "DC" &
               YEAR == "2021" &
               TYPE.OF.PRODUCER == "Total Electric Power Industry" &
               ENERGY.SOURCE == "Total")
colnames(q2)[colnames(q2) == "STATE"] <- "Code"
st.abrv <- read.csv("C:\\Users\\jrola\\OneDrive\\Desktop\\Applied Data Science 2024 SU\\IST 719 - Information Visualization\\poster project\\states.csv"
                    ,header = TRUE
                    ,stringsAsFactors = FALSE)
q2 <- merge(q2, st.abrv, by = "Code")
q2$State <- tolower(q2$State)
agg.q2 <- aggregate(q2$generation.gigawatthours, list(q2$State), sum)
colnames(agg.q2) <- c('State', 'GWhrs')

us <- ne_states(country = "United States of America", returnclass = "sf")

us <- st_transform(us, crs = st_crs(2163))

agg.q2$State <- tolower(agg.q2$State)
us$region <- tolower(us$name)
dfMap <- merge(us, agg.q2, by.x = "region", by.y = "State")

myMap <- ggplot(data = dfMap) +
  geom_sf(aes(fill = GWhrs), color = "black") +
  scale_fill_gradientn(colors = c("white","blue", "red"), name = "Million Gigawatt-Hours") + 
  ggtitle("2021 Energy Production by State") +
  theme(plot.title = element_text(hjust = 0.5))

myMap

#plot for question: Which energy source produced the most? 

q3 <- subset(df, STATE == "US-TOTAL" & 
               YEAR == "2021" &
               TYPE.OF.PRODUCER == "Total Electric Power Industry" &
               ENERGY.SOURCE != "Total")
agg.q3 <- aggregate(q3$generation.gigawatthours, list(q3$ENERGY.SOURCE), sum)
colnames(agg.q3) <- c("EnergySource", "GWhrs")
agg.q3 <- subset(agg.q3, EnergySource != "Pumped Storage")

bar_chart <- ggplot(agg.q3, aes(x = reorder(EnergySource, -GWhrs), y = GWhrs)) +
  geom_bar(stat = "identity", fill = "blue", color = "black") +
  ggtitle("2021 Energy Production by Energy Source") +
  xlab("Energy Source") +
  ylab("Million Gigawatt-Hours") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

bar_chart

#plot for question:  How has renewable energy changed over time?
q4 <- subset(df, STATE == "US-TOTAL" &
               TYPE.OF.PRODUCER == "Total Electric Power Industry" & 
               ENERGY.SOURCE %in% c("Other Biomass", 
                                    "Solar Thermal and Photovoltaic", 
                                    "Wind", 
                                    "Wood and Wood Derived Fuels", 
                                    "Geothermal", 
                                    "Hydroelectric Conventional"))
agg.q4 <- aggregate(q4$generation.gigawatthours, list(q4$YEAR,q4$ENERGY.SOURCE),sum)
colnames(agg.q4) <- c("Year", "EnergySource", "GWhrs")
ggplot(agg.q4, aes(x = Year, y = GWhrs, color = EnergySource)) +
  geom_line(size = 1.2) +  # Adjust line size
  labs(title = "U.S. Renewable Energy Production 2001-2021",
       x = "Year",
       y = "Million GWhrs",
       color = "Energy Source") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"), 
    axis.text = element_text(size = 12),  
    axis.text.x = element_text(angle = 45, hjust = 1), 
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 6)
  ) +
  scale_x_continuous(breaks = seq(min(agg.q4$Year), max(agg.q4$Year), by = 2)) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = c("purple4", "blue", "green", "yellow", "lightblue", "orangered"))                                     # Format y-axis labels

#alternate chart
q4b <- subset(df, STATE == "US-TOTAL" &
               TYPE.OF.PRODUCER == "Total Electric Power Industry" & 
                ENERGY.SOURCE %in% c("Other Biomass", 
                                     "Solar Thermal and Photovoltaic", 
                                     "Wind", 
                                     "Wood and Wood Derived Fuels", 
                                     "Geothermal", 
                                     "Hydroelectric Conventional"))
agg.q4b <- aggregate(q4b$generation.gigawatthours, list(q4b$YEAR), sum)
colnames(agg.q4b) <- c("Years", "GWhrs")
ggplot(agg.q4b) + 
  aes(x = Years, y = GWhrs) +
  geom_line(color = "green", size = 1.2) +  
  geom_point(color = "blue", size = 2) +    
  labs(title = "U.S. Renewable Energy Production 2001-2021",
       x = "Year",
       y = "Million GigaWatt Hours") +
  theme_minimal() +                        
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),  
    axis.title.x = element_text(size = 14, face = "bold"),             
    axis.title.y = element_text(size = 14, face = "bold"),             
    axis.text = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1) 
  ) +
  scale_x_continuous(breaks = seq(2001, 2021, by = 2)) +  
  scale_y_continuous(labels = scales::comma)  

#plot for question:  What are the top five states leading the way in renewable energy?
q5 <- subset(df, STATE != "US-TOTAL" &
               STATE != "DC" &
               YEAR == "2021" &
               ENERGY.SOURCE != "Total" &
               TYPE.OF.PRODUCER == "Total Electric Power Industry")

renewable_sources <- c("Other Biomass", 
                       "Solar Thermal and Photovoltaic", 
                       "Wind", 
                       "Wood and Wood Derived Fuels", 
                       "Geothermal", 
                       "Hydroelectric Conventional")

q5_renewable <- subset(q5, ENERGY.SOURCE %in% renewable_sources)

agg.q5_renewable <- aggregate(q5_renewable$generation.gigawatthours, list(q5_renewable$STATE), sum)
colnames(agg.q5_renewable) <- c("State", "GWhrs")

# Filter for top 5 states by renewable energy production
top_5_states_renewable <- agg.q5_renewable %>%
  arrange(desc(GWhrs)) %>%
  head(5)

q5$EnergyCategory <- ifelse(q5$ENERGY.SOURCE %in% renewable_sources, "Renewable", "Non-Renewable")
agg.q5 <- aggregate(q5$generation.gigawatthours, list(q5$STATE, q5$EnergyCategory), sum)
colnames(agg.q5) <- c("State", "EnergyCategory", "GWhrs")

agg.q5_top5_renewable <- agg.q5 %>%
  filter(State %in% top_5_states_renewable$State)

agg.q5_top5_renewable$State <- factor(agg.q5_top5_renewable$State, levels = rev(top_5_states_renewable$State))

stacked_bar_chart <- ggplot(agg.q5_top5_renewable, aes(x = State, y = GWhrs, fill = EnergyCategory)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_manual(values = c("Renewable" = "green", "Non-Renewable" = "blue")) +
  labs(title = "Top 5 States by Renewable and Total Energy Production in 2021",
       x = "State",
       y = "Million Gigawatt-Hours",
       fill = "Energy Category") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title.x = element_text(size = 14, face = "bold"),            
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 12)  
  )

stacked_bar_chart

