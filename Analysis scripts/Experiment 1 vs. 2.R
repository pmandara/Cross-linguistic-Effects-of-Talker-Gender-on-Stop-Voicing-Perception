# EXPERIMENT 1 VS. EXPERIMENT 2 ANALYSIS

# Load the necessary libraries

library (dplyr)
library(ggplot2)
library (glmmTMB)
library(emmeans)

# Load the VAS task dataframes (Experiment 1 - French, Experiment 2)

french_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_vas.csv')
exp_2_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 2/exp_2_vas.csv')

# Load the Gender Prototypicality Task dataframes

french_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_gender.csv')
exp_2_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 2/exp_2_gender.csv')

# Plot the by-subject VAS response data for Experiment 1

french_vas$response <- as.numeric(french_vas$response)
french_vas$VOT <- as.numeric(french_vas$VOT)
french_vas$talker_gender <- as.factor(french_vas$talker_gender)
french_vas$CF0 <- as.factor(french_vas$CF0)
french_vas$subject <- as.factor(french_vas$subject)

p1 <- ggplot(french_vas, 
             aes(x=VOT, y=response))+
  geom_point()+
  facet_wrap(.~subject)+
  geom_smooth(method='loess', se=F)+
  ylab("VAS Score (1 = BE, 100 = PE)")+
  xlab("VOT")

# Exclude subject 4 as they did not complete the task as intended

french_vas <- french_vas %>% 
  filter(subject != '4')
french_gender <- french_gender %>% 
  filter(subject != '4')

# Repeat for Experiment 2

exp_2_vas$response <- as.numeric(exp_2_vas$response)
exp_2_vas$VOT <- as.numeric(exp_2_vas$VOT)
exp_2_vas$talker_gender <- as.factor(exp_2_vas$talker_gender)
exp_2_vas$CF0 <- as.factor(exp_2_vas$CF0)
exp_2_vas$subject <- as.factor(exp_2_vas$subject)

p2 <- ggplot(exp_2_vas, 
             aes(x=VOT, y=response))+
  geom_point()+
  facet_wrap(.~subject)+
  geom_smooth(method='loess', se=F)+
  ylab("VAS Score (1 = BE, 100 = PE)")+
  xlab("VOT")

# Exclude subject 6 as they did not complete the task as intended

exp_2_vas <- exp_2_vas %>% 
  filter(subject != '6')
exp_2_gender <- exp_2_gender %>% 
  filter(subject != '6')

# GENDER PROTOTYPICALITY TASK (EXPERIMENT 2 ONLY) 

# Convert variables and set contrasts 

exp_2_gender$response <- as.numeric(exp_2_gender$response)
exp_2_gender$gender <- as.factor(exp_2_gender$gender)
exp_2_gender$type <- as.factor(exp_2_gender$type)
exp_2_gender$subject <- as.factor(exp_2_gender$subject)

epsilon <- 1e-6
exp_2_gender$resp <- (exp_2_gender$response / 100) 
exp_2_gender$resp[exp_2_gender$resp== 0] <- epsilon 
exp_2_gender$resp[exp_2_gender$resp == 1] <- 1 - epsilon

contrasts(exp_2_gender$gender) = c(-1, 1)
contrasts(exp_2_gender$type) = c(-1, 1)

# Model 3

model3 <- glmmTMB(
  resp ~ gender * type  + (1 | subject),
  data = exp_2_gender,
  family = beta_family())

# EXPERIMENT 1 VS. EXPERIMENT 2
# Gender Prototypicality Task ("voice" condition only )

# Create a new dataframe from french_gender with only the "original" voices, and remove "language" column

french_gender_original <- french_gender %>%
  filter(voice_type == "original") %>%
  select(-voice_type)

# Change the header of the "gender" column in exp_2_gender to "talker_gender"

exp_2_gender$talker_gender <- exp_2_gender$gender

# Add an "experiment" column

french_gender_original$experiment <- paste0("First")  
exp_2_gender$experiment <- paste0("Second")

# Keep only relevant columns

french_gender_original <- french_gender_original[, c("subject", "listener_gender", "talker_gender", "response", "experiment")]
exp_2_gender <- exp_2_gender[, c("subject", "listener_gender", "talker_gender", "response", "experiment")]

# Combine the two dataframes

combined_gender <- rbind(french_gender_original, exp_2_gender)

# Convert the variables and set contrasts

epsilon <- 1e-6
combined_gender$gender_rate <- (combined_gender$response / 100)
combined_gender$gender_rate[combined_gender$gender_rate == 0] <- epsilon 
combined_gender$gender_rate[combined_gender$gender_rate == 1] <- 1 - epsilon

combined_gender$talker_gender <- factor(combined_gender$talker_gender)
combined_gender$experiment <- factor(combined_gender$experiment)

contrasts(combined_gender$talker_gender) <- contr.sum(2)
contrasts(combined_gender$experiment) <- contr.sum(2)

# Model 4 

model4 <- glmmTMB(
  gender_rate ~ talker_gender * experiment + (1 + talker_gender | subject),
  data = combined_gender,
  family = beta_family())

# EXPERIMENT 1 VS. EXPERIMENT 2
# VAS Task - Analysis

# Create a subset dataframe from french_vas, such that only the "original" voices are included

french_vas_original <- french_vas %>%
  filter(voice_type == "original") %>%
  select(-voice_type)

# Add an "experiment" column 

french_vas_original$experiment <- paste0("First")  
exp_2_vas$experiment <- paste0("Second")

# Combine the two dataframes

combined_vas <- rbind(french_vas_original, exp_2_vas)

# Treat the variables before analysis

combined_vas$response <- as.numeric(combined_vas$response)
combined_vas$VOT <- as.numeric(combined_vas$VOT)
combined_vas$talker_gender <- as.factor(combined_vas$talker_gender)
combined_vas$CF0 <- as.factor(combined_vas$CF0)
combined_vas$experiment <- as.factor(combined_vas$experiment)
combined_vas$experiment <- relevel(combined_vas$experiment, ref = "First")

epsilon <- 1e-6
combined_vas$vas_score <- (combined_vas$response / 100) 
combined_vas$vas_score[combined_vas$vas_score== 0] <- epsilon 
combined_vas$vas_score[combined_vas$vas_score == 1] <- 1 - epsilon

combined_vas$VOT <- scale(combined_vas$VOT)
contrasts(combined_vas$talker_gender) = c(-1, 1)
contrasts(combined_vas$CF0) = c(-1, 1)
contrasts(combined_vas$experiment) = c(-1, 1)

# Model 5

model5 <- glmmTMB(
  vas_score ~ CF0 * VOT * talker_gender * experiment + (1 + CF0 +  VOT + talker_gender | subject),
  data = combined_vas,
  family = beta_family())