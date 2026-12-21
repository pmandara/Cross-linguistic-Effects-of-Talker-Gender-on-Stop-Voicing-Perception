# EXPERIMENT 1 - MODEL 1: GENDER PROTOTYPICALITY TASK
# Zero-one-inflated beta regression (brms) 
# install.packages(c("posterior", "bayestestR", "logspline"))

# Load the necessary libraries

library(dplyr)
library(ggplot2)
library(brms)
library(emmeans)
library(posterior)
library(bayestestR)

project_dir <- '/Users/pasquale.gmandara/Documents/GitHub/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Bayesian'
setwd(project_dir)   # the saved model files are here
data_dir <- file.path(project_dir, 'Dataframes', 'Experiment 1')

# Load the Gender Prototypicality Task dataframes

french_gender <- read.csv(file.path(data_dir, 'french_gender.csv'))
italian_gender <- read.csv(file.path(data_dir, 'italian_gender.csv'))
english_gender <- read.csv(file.path(data_dir, 'english_gender.csv'))

# Exclusions (same listeners as in the VAS task)

french_gender <- french_gender %>%
  filter(subject != '4')
italian_gender <- italian_gender %>%
  filter(!subject %in% c('10', '38'))
english_gender <- english_gender %>%
  filter(!subject %in% c('18', '27'))

# Add a "language" column, and combine the three dataframes

french_gender$subject <- paste0("FR_", french_gender$subject)
french_gender$language <- "French"

italian_gender$subject <- paste0("IT_", italian_gender$subject)
italian_gender$language <- "Italian"

english_gender$subject <- paste0("EN_", english_gender$subject)
english_gender$language <- "English"

# Rename gender_listener to listener_gender in all three

names(french_gender)[names(french_gender) == "gender_listener"] <- "listener_gender"
names(italian_gender)[names(italian_gender) == "gender_listener"] <- "listener_gender"
names(english_gender)[names(english_gender) == "gender_listener"] <- "listener_gender"

# Keep only the French columns, in the French order

italian_gender <- italian_gender[, names(french_gender)]

# Check that all three now match

stopifnot(identical(names(french_gender), names(italian_gender)),
          identical(names(french_gender), names(english_gender)))

final_voice_ratings <- rbind(french_gender, italian_gender, english_gender)

# =========================================================================
# GENDER PROTOTYPICALITY TASK
# =========================================================================

# Re-scale response data to 0-1 (no squeezing: ZOIB keeps the exact 0s and 1s)
# The gender rating scale runs from 1 to 100 (not 0 to 100),
# so map 1 -> 0 and 100 -> 1 with (response - 1) / 99

stopifnot(min(final_voice_ratings$response, na.rm = TRUE) >= 1,
          max(final_voice_ratings$response, na.rm = TRUE) <= 100)

final_voice_ratings$gender_rate <- (final_voice_ratings$response - 1) / 99

# Set contrasts

final_voice_ratings$talker_gender <- as.factor(final_voice_ratings$talker_gender)
contrasts(final_voice_ratings$talker_gender) = c(-1, 1)
final_voice_ratings$voice_type <- as.factor(final_voice_ratings$voice_type)
contrasts(final_voice_ratings$voice_type) = c(-1, 1)
final_voice_ratings$language <- as.factor(final_voice_ratings$language)
# French as the reference level (language of the speakers who produced the stimuli)
final_voice_ratings$language <- relevel(final_voice_ratings$language, ref = "French")
contrasts(final_voice_ratings$language) <- contr.treatment(3)

# Model 1: zero-one-inflated beta

model1_formula <- bf(
  # mu: mean of the continuous (0-1) responses (logit link)
  gender_rate ~ talker_gender * voice_type * language + (1 + talker_gender | subject),
  # phi: precision of the continuous (0-1) responses (log link)
  phi ~ talker_gender * voice_type * language + (1 | subject),
  # zoi: probability of an endpoint response, 0 or 1 (alpha; logit link)
  zoi ~ talker_gender * voice_type * language + (1 | subject),
  # coi: probability that an endpoint response is 1 rather than 0 (gamma; logit link)
  coi ~ talker_gender * voice_type * language + (1 | subject)
)

zoib_priors <- c(
  prior(normal(0, 1.5), class = "b"),
  prior(normal(0, 1.5), class = "b", dpar = "phi"),
  prior(normal(0, 1.5), class = "b", dpar = "zoi"),
  prior(normal(0, 1.5), class = "b", dpar = "coi"),
  prior(exponential(1), class = "sd")
)

model1 <- brm(
  model1_formula,
  data = final_voice_ratings,
  family = zero_one_inflated_beta(),
  prior = zoib_priors,
  chains = 4, cores = 4, iter = 2000,
  seed = 123,
  file = "model1_zoib_phi_FRref")   # saves the fit so you don't have to refit

summary(model1)

# EXPERIMENT 1 - MODEL 2: SPEECH CATEGORISATION TASK
# Zero-one-inflated beta regression (brms) 
# The model is loaded from its saved .rds file (model2_zoib_phi.rds), not refitted.

# One-time package installation
# install.packages(c("posterior", "bayestestR"))

# Load the necessary libraries

library(dplyr)
library(ggplot2)
library(brms)
library(emmeans)
library(posterior)
library(bayestestR)

project_dir <- '/Users/pasquale.gmandara/Documents/GitHub/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Bayesian'
setwd(project_dir)   # the saved model files are here
data_dir <- file.path(project_dir, 'Dataframes', 'Experiment 1')

# Load the VAS task dataframes

french_vas <- read.csv(file.path(data_dir, 'french_vas.csv'))
italian_vas <- read.csv(file.path(data_dir, 'italian_vas.csv'))
english_vas <- read.csv(file.path(data_dir, 'english_vas.csv'))

# Plot the by-subject French VAS response data

french_vas$response <- as.numeric(french_vas$response)
french_vas$VOT <- as.numeric(french_vas$VOT)
french_vas$talker_gender <- as.factor(french_vas$talker_gender)
french_vas$CF0 <- as.factor(french_vas$CF0)
french_vas$subject <- as.factor(french_vas$subject)

p1 <- ggplot(french_vas,
             aes(x = VOT, y = response)) +
  geom_point() +
  facet_wrap(. ~ subject) +
  geom_smooth(method = 'loess', se = F) +
  ylab("VAS Score (0 = BE, 100 = PE)") +
  xlab("VOT")

# Exclude subject 4 as they did not complete the task as intended

french_vas <- french_vas %>%
  filter(subject != '4')

# Repeat for the Italian data

italian_vas$response <- as.numeric(italian_vas$response)
italian_vas$VOT <- as.numeric(italian_vas$VOT)
italian_vas$talker_gender <- as.factor(italian_vas$talker_gender)
italian_vas$CF0 <- as.factor(italian_vas$CF0)
italian_vas$subject <- as.factor(italian_vas$subject)

p2 <- ggplot(italian_vas,
             aes(x = VOT, y = response)) +
  geom_point() +
  facet_wrap(. ~ subject) +
  geom_smooth(method = 'loess', se = F) +
  ylab("VAS Score (0 = BE, 100 = PE)") +
  xlab("VOT")

# Exclude subjects 10 and 38

italian_vas <- italian_vas %>%
  filter(!subject %in% c('10', '38'))

# Repeat for the English data

english_vas$response <- as.numeric(english_vas$response)
english_vas$VOT <- as.numeric(english_vas$VOT)
english_vas$talker_gender <- as.factor(english_vas$talker_gender)
english_vas$CF0 <- as.factor(english_vas$CF0)
english_vas$subject <- as.factor(english_vas$subject)

p3 <- ggplot(english_vas,
             aes(x = VOT, y = response)) +
  geom_point() +
  facet_wrap(. ~ subject) +
  geom_smooth(method = 'loess', se = F) +
  ylab("VAS Score (0 = BE, 100 = PE)") +
  xlab("VOT")

# Exclude subjects 18 and 27

english_vas <- english_vas %>%
  filter(!subject %in% c('18', '27'))

# Add a "language" column, and combine the three VAS dataframes

french_vas$subject <- paste0("FR_", french_vas$subject)
french_vas$language <- "French"

italian_vas$subject <- paste0("IT_", italian_vas$subject)
italian_vas$language <- "Italian"

english_vas$subject <- paste0("EN_", english_vas$subject)
english_vas$language <- "English"

final_df <- rbind(french_vas, italian_vas, english_vas)

# Priors (same as Model 1)

zoib_priors <- c(
  prior(normal(0, 1.5), class = "b"),
  prior(normal(0, 1.5), class = "b", dpar = "phi"),
  prior(normal(0, 1.5), class = "b", dpar = "zoi"),
  prior(normal(0, 1.5), class = "b", dpar = "coi"),
  prior(exponential(1), class = "sd")
)
# =========================================================================
# VAS TASK
# =========================================================================

# Plot empirical data
# Set "French" as the baseline

final_df$language <- as.factor(final_df$language)
final_df$language <- relevel(final_df$language, ref = "French")

# Calculate mean response

average <- aggregate(
  response ~ VOT + talker_gender + language + CF0,
  data = final_df,
  FUN = mean)

# Calculate standard error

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
  ylab("VAS Score (0 = BE, 100 = PE)") +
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

# Re-scale response data (no squeezing) and set contrasts

final_df$vas_score <- final_df$response / 100

final_df$VOT <- as.numeric(scale(final_df$VOT))
final_df$talker_gender <- as.factor(final_df$talker_gender)
contrasts(final_df$talker_gender) = c(-1, 1)
final_df$CF0 <- as.factor(final_df$CF0)
contrasts(final_df$CF0) = c(-1, 1)
contrasts(final_df$language) <- contr.treatment(3)

# RESPONSE DISTRIBUTION CHECK
# How many responses fall in the interior (0, 1) vs exactly on the endpoints {0, 1}
# (all participants combined, after exclusions)

count_responses <- function(x, label) {
  x <- x[!is.na(x)]
  n     <- length(x)
  n0    <- sum(x == 0)
  n1    <- sum(x == 1)
  n_int <- sum(x > 0 & x < 1)
  # Every response should be in [0, 1]; stop if anything falls outside
  stopifnot(n0 + n1 + n_int == n)
  counts <- c(n0, n1, n0 + n1, n_int, n)
  data.frame(
    task     = label,
    category = c("exactly 0", "exactly 1", "endpoints {0, 1}", "interior (0, 1)", "total"),
    n        = counts,
    percent  = round(100 * counts / n, 2)
  )
}

response_counts <- count_responses(final_df$vas_score, "VAS task (Model 2)")

response_counts

# Per-listener endpoint use (VAS task)
by_subject <- final_df %>%
  group_by(language, subject) %>%
  summarise(prop_endpoints = mean(response %in% c(0, 100)), .groups = "drop")
summary(by_subject$prop_endpoints)
cat("Never at an endpoint:", sum(by_subject$prop_endpoints == 0),
    "| >= 95% at endpoints:", sum(by_subject$prop_endpoints >= 0.95),
    "| > 50%:", sum(by_subject$prop_endpoints > 0.5),
    "| < 10%:", sum(by_subject$prop_endpoints < 0.1), "\n")

# Model 2: zero-one-inflated beta
# Already fitted: brm() loads the saved fit from model2_zoib_phi.rds
# and does NOT refit (the formula below is the one that was fitted).

model2_formula <- bf(
  # mu: mean of the continuous (0-1) responses (logit link)
  vas_score ~ CF0 * VOT * talker_gender * language +
    (1 + CF0 + VOT + talker_gender | subject),
  # phi: precision of the continuous (0-1) responses (log link)
  phi ~ CF0 * VOT * talker_gender * language + (1 | subject),
  # zoi: probability of an endpoint response, 0 or 1 (alpha; logit link)
  zoi ~ CF0 * VOT * talker_gender * language + (1 | subject),
  # coi: probability that an endpoint response is 1 rather than 0 (gamma; logit link)
  coi ~ CF0 * VOT * talker_gender * language + (1 | subject)
)

model2 <- brm(
  model2_formula,
  data = final_df,
  family = zero_one_inflated_beta(),
  prior = zoib_priors,
  chains = 4, cores = 4, iter = 2000,
  init = 0,
  backend = "cmdstanr",
  threads = threading(2),
  seed = 123,
  file = "model2_zoib_phi")

summary(model2)