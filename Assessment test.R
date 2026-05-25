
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
# QUESTION 3: Top players and their behaviour 

#Load packages 
library('tidyverse')
library(knitr) 

#Load data 
sessions = read.csv("sessions (1).csv")

#Find top 10 players by total play time 
top_10_players = sessions %>%
  group_by(player_id) %>%
  summarise(total_play_time = sum(play_time_minutes, na.rm = TRUE)) %>%
  arrange(desc(total_play_time)) %>%
  slice(1:10)


#Join Data
data_q3 = inner_join(sessions, top_10_players, by = "player_id")

#Calculate Summary 
summary_q3 = data_q3 %>%
  group_by(player_id) %>%
  summarise(
    total_sessions = n(),
    average_play_time = mean(play_time_minutes, na.rm = TRUE),
    average_score = mean(score, na.rm = TRUE)
  )


#Create table 
kable(summary_q3)

#Create graph 
ggplot(data_q3, aes(x = as.factor(player_id), y = score)) +
  geom_boxplot() +
  labs(title = "Score Distribution of Top 10 Players",
       x = "Player ID",
       y = "Score")

#Interpretation 
# The results show that player 3332 had the highest average play time (133 minutes)
# Followed by 3391 and 3812 with both average play time being (130 minutes)
# Most of the top player had between 9-13 total sessions
# suggesting these players were highly active and consistently engaged 

#---------------------------------------------------------------------------------------------------------------------------
#QUESTION 4: Age group behavior comparison

#Load packages 
library('tidyverse')
library(knitr) 

#Load data 
players = read.csv("players (1).csv")
sessions = read.csv("sessions (1).csv")

#Create age groups 
players$age_group = ifelse(players$age >= 16 & players$age <= 25, "16-25",
                           ifelse(players$age >= 26 & players$age <= 35, "26-35",
                                  ifelse(players$age >= 36 & players$age <= 45, "36-45","46+")))

#Join data
data_q4 = inner_join(sessions, players, by = "player_id")

#Calculate summary
summary_q4 = data_q4 %>%
  group_by(age_group) %>%
  summarise(
    average_play_time = mean(play_time_minutes, na.rm = TRUE),
    average_score = mean(score, na.rm = TRUE),
    number_of_sessions = n()
  )

#Create table
kable(summary_q4)

#Create graph
ggplot(summary_q4, aes(x = age_group, y = average_play_time)) +
  geom_col() +
  labs(title = "Average Play Time by Age Group",
       x = "Age Group",
       y = "Average Play Time")


#Interpretation 
# The results show that the 46+ age group had the highest average play time (93.1 minutes)
# This suggests they were the most active players 
# The 26-25 age group had the highest average score (504)
# This indicates a more stronger performance within this age group 
# Therefore younger players were not more active or higher scoring compared to older player

install.packages("tinytex")
tinytex::install_tinytex(force = TRUE)
tinytex::is_tinytex()


