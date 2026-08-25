# EXPERIMENT 1 

# Load the necessary libraries

library (dplyr)
library(ggplot2)
library (glmmTMB)
library(emmeans)

# Load the VAS task dataframes

french_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_vas.csv')
italian_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/italian_vas.csv')
english_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/english_vas.csv')

# Load the Gender Prototypicality Task dataframes

french_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_gender.csv')
italian_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/italian_gender.csv')
english_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/english_gender.csv')

# Plot the by-subject French VAS response data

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

# Repeat for the Italian data

italian_vas$response <- as.numeric(italian_vas$response)
italian_vas$VOT <- as.numeric(italian_vas$VOT)
italian_vas$talker_gender <- as.factor(italian_vas$talker_gender)
italian_vas$CF0 <- as.factor(italian_vas$CF0)
italian_vas$subject <- as.factor(italian_vas$subject)

p2 <- ggplot(italian_vas, 
             aes(x=VOT, y=response))+
  geom_point()+
  facet_wrap(.~subject)+
  geom_smooth(method='loess', se=F)+
  ylab("VAS Score (1 = BE, 100 = PE)")+
  xlab("VOT")

# Exclude subjects 10 and 38

italian_vas <- italian_vas %>% 
  filter(!subject %in% c('4', '38'))
italian_gender <- italian_gender %>% 
  filter(!subject %in% c('4', '38'))

# Repeat for the English data

english_vas$response <- as.numeric(english_vas$response)
english_vas$VOT <- as.numeric(english_vas$VOT)
english_vas$talker_gender <- as.factor(english_vas$talker_gender)
english_vas$CF0 <- as.factor(english_vas$CF0)
english_vas$subject <- as.factor(english_vas$subject)

p3 <- ggplot(english_vas, 
             aes(x=VOT, y=response))+
  geom_point()+
  facet_wrap(.~subject)+
  geom_smooth(method='loess', se=F)+
  ylab("VAS Score (1 = BE, 100 = PE)")+
  xlab("VOT")

# Exclude subjects 18 and 27

english_vas <- english_vas %>% 
  filter(!subject %in% c('18', '27'))
english_gender <- english_gender %>% 
  filter(!subject %in% c('18', '27'))

# Add a "language" column, and combine the three VAS dataframes

french_vas$subject <- paste0("FR_", french_vas$subject)
french_vas$language <- paste0("French")

italian_vas$subject <- paste0("IT_", italian_vas$subject)
italian_vas$language <- paste0("Italian")

english_vas$subject <- paste0("EN_", english_vas$subject)
english_vas$language <- paste0("English")

final_df <- rbind(french_vas, italian_vas, english_vas)

# Repeat for the Gender Prototypicality dataframes 

french_gender$subject <- paste0("FR_", french_gender$subject)
french_gender$language <- paste0("French")

italian_gender$subject <- paste0("IT_", italian_gender$subject)
italian_gender$language <- paste0("Italian")

english_gender$subject <- paste0("EN_", english_gender$subject)
english_gender$language <- paste0("English")

final_voice_ratings <- rbind(french_gender, italian_gender, english_gender)

# GENDER PROTOTYPICALITY TASK

# Re-scale response data to 0-1 and exclude exact 0s and 1s

epsilon <- 1e-6
final_voice_ratings$gender_rate <- (final_voice_ratings$response / 100)
final_voice_ratings$gender_rate[final_voice_ratings$gender_rate== 0] <- epsilon
final_voice_ratings$gender_rate[final_voice_ratings$gender_rate == 1] <- 1 - epsilon

# Set contrasts

final_voice_ratings$talker_gender <- as.factor(final_voice_ratings$talker_gender)
contrasts(final_voice_ratings$talker_gender) = c(-1, 1)
final_voice_ratings$voice_type <- as.factor(final_voice_ratings$voice_type)
contrasts(final_voice_ratings$voice_type) = c(-1, 1)
final_voice_ratings$language <- as.factor(final_voice_ratings$language)
contrasts(final_voice_ratings$language) <- contr.treatment(3)

# Model 1

model1 <- glmmTMB(
  gender_rate ~ talker_gender * voice_type * language  + (1 + voice_type | subject),
  data = final_voice_ratings,
  family = beta_family())

# VAS TASK

# Plot empirical data

# Set "French" as the baseline

final_df$language <- as.factor(final_df$language)
final_df$language <- relevel(final_df$language, ref = "French")

# Calculate mean response

average <- aggregate(
  response ~ VOT + talker_gender + language + CF0,
  data = final_df,
  FUN = mean)

# Calculate mean standard error

SE <- aggregate(
  response ~ VOT + talker_gender + language + CF0,
  data = final_df,
  FUN = function(x) sd(x) / sqrt(length(x)))

# Add standard error

average$SE <- SE$response

# Create the plot

p4 <- ggplot(
  average,
  aes(
    x = VOT,
    y = response,
    colour = talker_gender,
    linetype = CF0,
    group = interaction(talker_gender, CF0))) +
  geom_point() +
  geom_errorbar(
    aes(
      ymin = response - SE,
      ymax = response + SE
    ),
    width = 0.5
  ) +
  geom_line() +
  facet_wrap(~ language, nrow = 1) +
  ylab("VAS Score (1 = BE, 100 = PE)") +
  xlab("VOT") +
  scale_x_continuous(
    breaks = 1:9,
    labels = c("-30", "-20", "-10", "0", "10", "20", "30", "40", "50")) +
  labs(
    colour = "Talker Gender",
    linetype = "CF0") +
  theme_bw(base_size = 15) +
  theme(
    plot.title = element_text(hjust = 0.5),
    strip.text = element_text(size = 15, face = "bold"),
    axis.title = element_text(size = 15),
    axis.text = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13),
    legend.position = "right")

# Analysis

# Re-scale response data and set contrasts 

epsilon <- 1e-6
final_df$vas_score <- (final_df$response / 100) 
final_df$vas_score[final_df$vas_score== 0] <- epsilon 
final_df$vas_score[final_df$vas_score == 1] <- 1 - epsilon

final_df$VOT <- scale(final_df$VOT)
final_df$talker_gender <- as.factor(final_df$talker_gender)
contrasts(final_df$talker_gender) = c(-1, 1)
final_df$CF0 <- as.factor(final_df$CF0)
contrasts(final_df$CF0) = c(-1, 1)
contrasts(final_df$language) <- contr.treatment(3)

# Model 2

model2 <- glmmTMB(
  vas_score ~ CF0 * VOT * talker_gender * language + (1 + CF0 + VOT + talker_gender | subject),
  data = final_df,
  family = beta_family())

# Post-hoc pairwise comparisons

emmeans(model2, pairwise ~ CF0 * talker_gender, 
        type = "response")

emmeans(model2, pairwise ~  talker_gender | CF0 | VOT, 
        type = "response")
