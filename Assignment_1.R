#Question 1
library(tidyverse) #load any packages being used in the session
library(pwr)
library(TOSTER)
library(metafor)
avengers_data <-read_csv("avengers.csv") #import data
View(avengers_data) #inspect the data

#Question 2
#check for any missing values in the data
any(is.na(avengers_data)) #identify if there are any missing values 
sum(is.na(avengers_data)) #identify how many missing values there are 
missing_rows <- avengers_data %>%
  filter(if_any(everything(), is.na)) #identify the rows with missing values
avengers_clean <- avengers_data %>% drop_na() #remove the rows with missing values
View(avengers_clean) #inspect to make sure it was done correctly 
 
#create new variable 'combat effectiveness'
avengers_clean <- avengers_clean %>%
  mutate(Combat.Effectiveness = (agility + speed + strength + willpower))
View(avengers_clean) #verify that the variable was correctly created 

#Question 3
#create subset of data that contains only avengers without superpowers who have died 
no_power_dead<- filter (avengers_clean, superpower == "no", died == "yes")

#export this data to a csv 
write_csv(no_power_dead, 'avengers_subset.csv') 

#summarize the properties of the dataset including mean, SD and range of values for combat effectiveness, kills, and injuries
summary_stats <-no_power_dead %>%
  summarise(mean(Combat.Effectiveness,na.rm=TRUE), sd(Combat.Effectiveness,na.rm=TRUE), 
            min(Combat.Effectiveness,na.rm = TRUE), max(Combat.Effectiveness,na.rm = TRUE), 
            mean(kills,na.rm =TRUE), sd(kills,na.rm=TRUE), min(kills,na.rm = TRUE),
            max(kills,na.rm = TRUE), mean(injuries,na.rm=TRUE), sd(injuries,na.rm=TRUE), 
            min(injuries,na.rm = TRUE), max(injuries,na.rm = TRUE))

#summarize the same variables by battlefield location 
summary_stats_location <-no_power_dead %>%
  group_by(north_south)%>%
      summarise(mean(Combat.Effectiveness,na.rm=TRUE), sd(Combat.Effectiveness,na.rm=TRUE), 
            min(Combat.Effectiveness,na.rm = TRUE), max(Combat.Effectiveness,na.rm = TRUE), 
            mean(kills,na.rm =TRUE), sd(kills,na.rm=TRUE), min(kills,na.rm = TRUE),
            max(kills,na.rm = TRUE), mean(injuries,na.rm=TRUE), sd(injuries,na.rm=TRUE), 
            min(injuries,na.rm = TRUE), max(injuries,na.rm = TRUE))

#question 8
#calculate power analysis 
pwr.t.test(d = 0.5, power = 0.80, sig.level = 0.05, alternative = "two.sided")

#question 9 
#calculate sample required for equivalence test  
powerTOSTtwo(alpha= 0.05, statistical_power=0.80, low_eqbound_d= -0.5, high_eqbound_d= 0.5)

#question 10
#calculate sample sizes for the two groups of interest (with and without superpowers)
avengers_clean %>%
  group_by(superpower) %>%
  summarise(sample_size = n())

# calculate cohen's d from t statistic 
stats <- escalc(measure = "SMD", 
                ti = 4.25,
                n1 = 780,
                n2 = 32,
                var.names = c("d","variance"))

#display results
summary(stats)

#check the conventions/benchmarks for cohen's d for interpretation
cohen.ES(test = "t", size = "large")
cohen.ES(test = "t", size = "medium")
cohen.ES(test = "t", size = "small")

