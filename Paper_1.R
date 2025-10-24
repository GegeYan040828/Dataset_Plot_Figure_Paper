
# install.packages("ggplot2")
library("ggplot2")

library(readr)
Spatio_Data <- read_csv("Spatio_Data.csv")

#First Graph PI and Total number of Episodes
library(dplyr)

Spatio_summary<- Spatio_Data %>%
  group_by(Year) %>%
  summarise(mean_PI = mean(PI), mean_Cum = mean(Episodes))


ggplot(data=Spatio_summary,
       mapping = aes(x=Year,y=mean_PI))+
         geom_line(mapping = aes(x=Year,y=mean_PI*2.5),color = "Steelblue")+
           geom_line(mapping = aes(x=Year,y=mean_Cum), color = "orange")
  labs(
    x = "Year",
    y = "Proportion of individuals with episodes"
  ) 
  
  scale_y_continuous(
    name = "100-500",
    sec.axis = sec_axis((~./2.5 name = "0.25-0.75"))+
      theme(
        axis.title.y.right = element_text(),
        axis.title.y.left = element_text(),
        legend.position = "top"
      )
  )

# Figure 2. 
  Spatio_summary<- Spatio_Data %>%
    group_by(Year) %>%
    summarise(mean_PI = mean(PI), mean_Cum = mean(Episodes))

ggplot(data= Spatio_summary)+
  geom_bar(aes(x = Year, y= mean_Cum),stat = "Identity")

#Figure 3. Bo canceled this

#Figure 4. Too Hard

#Figure 5. 
Spatio_summary <- Spatio_Data %>%
  group_by(BirthYear, Year, Genotype) %>%
  summarise(mean_Cum = mean(Episodes, na.rm = TRUE), .groups = "drop")

ggplot(data = Spatio_summary, aes(x = Year, y = mean_Cum, color = Genotype, group = Genotype)) +
  geom_line(size = 1) +
  geom_point() +
  facet_wrap(~ BirthYear) +
  labs(
    title = "Mean Cumulative Episodes Across Years by Genotype and Birth Year",
    x = "Year",
    y = "Mean Cumulative Episodes",
    color = "Genotype"
  ) 


