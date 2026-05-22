
#QUESTION 1: Player engagement analysis by experience level 

#Load packages 
library('tidyverse')
library(knitr) 

#Load data 
players = read.csv('players (1).csv')
sessions = read.csv('sessions (1).csv')

#Create player groups 
players$signup_date = as.Date(players$signup_date)
players$experience_level = ifelse(players$signup_date < "2023-01-01", "Veteran",
                                  ifelse(players$signup_date <= "2023-12-31", "Intermediate","New"))

#Join Data
data_q1 = inner_join(sessions, players, by = "player_id")


#Calculate Summary 
summary_q1 = data_q1 %>%
  group_by(experience_level) %>%
  summarise(
    number_of_players = n_distinct(player_id),
    average_play_time = mean(play_time_minutes, na.rm = TRUE), 
    average_score = mean(score, na.rm = TRUE)
  
  )

#Create table 
kable(summary_q1)

#Crete graph 
ggplot(summary_q1, aes(x = experience_level,y = average_play_time)) + 
  geom_col()+
  labs(title = "Average Play Time by Experience Level",
       x = "Experience Level",
       y = "Average Play time")

#Interpretation 
# The results show that average play time is similar across all experience levels.
# New players had the highest average play time (92.4 minutes),
# followed by Veteran player (92.3 minutes), 
# then lastly Intermediate player (91.7 minutes)
#which suggest player experience does not correlate much with average play time.