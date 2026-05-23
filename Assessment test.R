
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

#Join Data sets 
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

#---------------------------------------------------------------------------------------------------------------------------
#QUESTION 2: Game Genre Analysis 

#Load packages 
library('tidyverse')
library(knitr) 

#Load data 
games = read.csv("games (1).csv")
sessions = read.csv("sessions (1).csv")

#Join data sets 
data_q2 = inner_join(sessions, games, by = "game_id")

#Calculate Summary 
summary_q2 = data_q2 %>%
  group_by(genre) %>%
  summarise (
    average_play_time = mean(play_time_minutes, na.rm = TRUE),
    average_score = mean(score, na.rm = TRUE),
    number_of_sessions = n(),
    unique_players = n_distinct(player_id)
  )


#Create table 
kable(summary_q2)


#Create graph 
ggplot(summary_q2,
       aes(x = genre, y = unique_players))+
  geom_col()+
  labs(title = "Number of Unique players by genre",
       x = "Genre",
       y = "Number of unique players")


#Interpretation 
# The results show that Puzzle games had the highest number of sessions and was the most popular genre overall 
# Strategy games had the highest average play time (92.9 minutes) suggesting high engagement compared to other genres 
# Sports games had the highest average score illustrating strong player performance within this genre 

#-----------------------------------------------------------------------------------------------------------------------
# QUESTION 3: 















