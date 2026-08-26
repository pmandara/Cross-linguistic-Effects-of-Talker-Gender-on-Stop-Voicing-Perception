# Load the necessary libraries

library (dplyr)
library(ggplot2)
library (glmmTMB)
library(emmeans)

#  Load the VAS task dataframes (Experiment 1 - French, Experiment 2, Experiment)

french_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_vas.csv')
exp_2_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 2/exp_2_vas.csv')
exp_3_vas <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 3/exp_3_vas.csv')

# Load the Gender Prototypicality Task dataframes

french_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 1/french_gender.csv')
exp_2_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 2/exp_2_gender.csv')
exp_3_gender <- read.csv('/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Dataframes/Experiment 3/exp_3_gender.csv')

# Plot the french_vas data by subject 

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

# Plot the by-subject VAS response data for Experiment 2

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

# Plot the response data by subject 

exp_3_vas$response <- as.numeric(exp_3_vas$response)
exp_3_vas$VOT <- as.numeric(exp_3_vas$VOT)
exp_3_vas$talker_gender <- as.factor(exp_3_vas$talker_gender)
exp_3_vas$CF0 <- as.factor(exp_3_vas$CF0)
exp_3_vas$subject <- as.factor(exp_3_vas$subject)


p3 <- ggplot(exp_3_vas, 
             aes(x=VOT, y=response))+
  geom_point()+
  facet_wrap(.~subject)+
  geom_smooth(method='loess', se=F)+
  ylab("VAS Score (1 = BE, 100 = PE)")+
  xlab("VOT")

# Exclude subjects 2 and 35 as they did not complete the task as intended

exp_3_vas <- exp_3_vas %>% 
  filter(!subject %in% c('2', '35'))
exp_3_gender <- exp_3_gender %>% 
  filter(!subject %in% c('2', '35'))

# Create a new dataframe from french_vas with only the "original" voices

french_vas_original <- french_vas %>%
  filter(voice_type == "original") %>%
  select(-voice_type)

french_gender_original <- french_gender %>%
  filter(voice_type == "original") %>%
  select(-voice_type)

# Create a new dataframe from exp2_gender with only the "voice" manipulation

exp_2_gender <- exp_2_gender %>%
  filter(type == "voice") %>%
  select(-type)

# Add an "experiment" column

french_vas_original$experiment <- paste0("First")  
exp_2_vas$experiment <- paste0("Second")
exp_3_vas$experiment <- paste0("Third")

french_gender_original$experiment <- paste0("First")  
exp_2_gender$experiment <- paste0("Second")
exp_3_gender$experiment <- paste0("Third")

# Change the header of the "gender" column in exp_2_gender and exp_3_gender to "talker_gender"

exp_2_gender$talker_gender <- exp_2_gender$gender
exp_3_gender$talker_gender <- exp_3_gender$gender

# Keep only relevant columns

french_gender_original <- french_gender_original[, c("subject", "listener_gender", "talker_gender", "response", "experiment")]
exp_2_gender <- exp_2_gender[, c("subject", "listener_gender", "talker_gender", "response", "experiment")]
exp_3_gender <- exp_3_gender[, c("subject", "listener_gender", "talker_gender", "response", "experiment")]

final_df <- rbind(french_vas_original, exp_2_vas, exp_3_vas)
final_gender <- rbind (french_gender_original, exp_2_gender, exp_3_gender)

# Experiment 1 vs. Experiment 2 vs. Experiment 3
# Gender Prototypicality task - Analysis

epsilon <- 1e-6
final_gender$gender_rate <- (final_gender$response / 100) 
final_gender$gender_rate[final_gender$gender_rate== 0] <- epsilon 
final_gender$gender_rate[final_gender$gender_rate == 1] <- 1 - epsilon

final_gender$talker_gender <- as.factor(final_gender$talker_gender)
contrasts(final_gender$talker_gender) = c(-1, 1)
final_gender$experiment <- as.factor(final_gender$experiment)
contrasts(final_gender$experiment) = contr.helmert(3)

model1 <- glmmTMB(
  gender_rate ~ talker_gender * experiment  + (1 | subject),
  data = final_gender,
  family = beta_family())

contrasts(final_gender$experiment) = contr.treatment(3)

model2 <- glmmTMB(
  gender_rate ~ talker_gender * experiment  + (1 | subject),
  data = final_gender,
  family = beta_family())


# Experiment 1 vs. Experiment 2 vs. Experiment 3
# Empirical data plotting

final_df$response <- as.numeric(final_df$response)
final_df$VOT <- as.numeric(final_df$VOT)
final_df$talker_gender <- as.factor(final_df$talker_gender)
final_df$CF0 <- as.factor(final_df$CF0)
final_df$experiment <- as.factor(final_df$experiment)

# Calculating average 

average <- aggregate(
  response ~ VOT + talker_gender + experiment + CF0,
  data = final_df,
  FUN = mean)

# Calculating standard error

SE <- aggregate(
  response ~ VOT + talker_gender + experiment + CF0,
  data = final_df,
  FUN = function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))))

# Combining mean and SE safely

average <- merge(
  average, SE,
  by = c("VOT", "talker_gender", "experiment", "CF0"),
  suffixes = c("", ".SE"))

names(average)[names(average) == "response.SE"] <- "SE"

# Plot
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
    width = 0.5) +
  geom_line() +
  facet_wrap(~ experiment, nrow = 1) +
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

# Experiment 1 vs. Experiment 2 vs. Experiment 3:
# VAS Task - Analysis ('Experiment' with Helmert Coding)

epsilon <- 1e-6
final_df$vas_score <- (final_df$response / 100) 
final_df$vas_score[final_df$vas_score== 0] <- epsilon 
final_df$vas_score[final_df$vas_score == 1] <- 1 - epsilon

final_df$VOT <- scale(final_df$VOT)
contrasts(final_df$talker_gender) = c(-1, 1)
contrasts(final_df$CF0) = c(-1, 1)
contrasts(final_df$experiment) = contr.helmert(3)

model3 <- glmmTMB(
  vas_score ~ CF0 * VOT *talker_gender * experiment  + (1 + CF0 + talker_gender + VOT | subject),
  data = final_df,
  family = beta_family())

# Experiment 1 vs. Experiment 2 vs. Experiment 3
# VAS Task - Analysis ('Experiment' with treatment-coding)

contrasts(final_df$experiment) <- contr.treatment(3)

model4 <- glmmTMB(
  vas_score ~ CF0 * VOT *talker_gender * experiment  + (1 + CF0 + talker_gender + VOT | subject),
  data = final_df,
  family = beta_family())

# Pairwise comparisons 

emmeans(model4, pairwise ~ experiment | talker_gender | CF0 , 
        type = "response")