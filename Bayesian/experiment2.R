# EXPERIMENT 2 (formerly Experiment 3)
# Zero-one-inflated beta regression (brms)
# Same analysis as Experiment 1, without Language (one listener group)
# and without Experiment as a factor (experiments are compared visually only)

# Fits are saved (.rds), so running the script again only reloads them.
# Load the necessary libraries

library(dplyr)
library(ggplot2)
library(brms)
library(emmeans)
library(posterior)
library(bayestestR)

project_dir <- '/Users/pasquale.gmandara/Documents/GitHub/Cross-linguistic-Effects-of-Talker-Gender-on-the-Stop-Voicing-Perception/Bayesian'
setwd(project_dir)

# The data files still live in the old "Experiment 3" folder
data_dir <- file.path(project_dir, 'Dataframes', 'Experiment 3')

# Load the dataframes (rename it Experiment 2 as we only have two experiments in the manuscript)

exp2_vas    <- read.csv(file.path(data_dir, 'exp_3_vas.csv'))
exp2_gender <- read.csv(file.path(data_dir, 'exp_3_gender.csv'))

# Check the columns before anything else
str(exp2_vas)
str(exp2_gender)

# Plot the by-subject VAS response data

exp2_vas$response      <- as.numeric(exp2_vas$response)
exp2_vas$VOT           <- as.numeric(exp2_vas$VOT)
exp2_vas$talker_gender <- as.factor(exp2_vas$talker_gender)
exp2_vas$CF0           <- as.factor(exp2_vas$CF0)
exp2_vas$subject       <- as.factor(exp2_vas$subject)

p1 <- ggplot(exp2_vas,
             aes(x = VOT, y = response)) +
  geom_point() +
  facet_wrap(. ~ subject) +
  geom_smooth(method = 'loess', se = F) +
  ylab("VAS Score (0 = BE, 100 = PE)") +
  xlab("VOT")

# Exclude subjects 2 and 35 as they did not complete the task as intended

exp2_vas <- exp2_vas %>%
  filter(!subject %in% c('2', '35'))
exp2_gender <- exp2_gender %>%
  filter(!subject %in% c('2', '35'))

# In the gender file, the talker gender column is called "gender"

if (!"talker_gender" %in% names(exp2_gender)) {
  exp2_gender$talker_gender <- exp2_gender$gender
}

# Helper: rescale a response scale to 0-1 without squeezing.
# A scale whose lowest value is 0 (0-100) is divided by 100;
# a scale whose lowest value is 1 (1-100) is rescaled as (x - 1) / 99.
# Check the printed message against how the task was actually set up.

rescale_01 <- function(x, label) {
  lo <- min(x, na.rm = TRUE); hi <- max(x, na.rm = TRUE)
  stopifnot(lo >= 0, hi <= 100)
  if (lo == 0) {
    cat(label, ": range", lo, "-", hi, "-> treated as a 0-100 scale, divided by 100\n")
    x / 100
  } else {
    cat(label, ": range", lo, "-", hi, "-> treated as a 1-100 scale, (x - 1) / 99\n")
    (x - 1) / 99
  }
}

# =========================================================================
# GENDER PROTOTYPICALITY TASK
# =========================================================================

exp2_gender$response    <- as.numeric(exp2_gender$response)
exp2_gender$gender_rate <- rescale_01(exp2_gender$response, "Gender ratings")

# Set contrasts

exp2_gender$talker_gender <- as.factor(exp2_gender$talker_gender)
contrasts(exp2_gender$talker_gender) = c(-1, 1)
exp2_gender$subject <- as.factor(exp2_gender$subject)

# Model 1: zero-one-inflated beta

model1_formula <- bf(
  # mu: mean of the continuous (0-1) responses (logit link)
  gender_rate ~ talker_gender + (1 | subject),
  # phi: precision of the continuous (0-1) responses (log link)
  phi ~ talker_gender + (1 | subject),
  # zoi: probability of an endpoint response, 0 or 1 (alpha; logit link)
  zoi ~ talker_gender + (1 | subject),
  # coi: probability that an endpoint response is 1 rather than 0 (gamma; logit link)
  coi ~ talker_gender + (1 | subject)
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
  data = exp2_gender,
  family = zero_one_inflated_beta(),
  prior = zoib_priors,
  chains = 4, cores = 4, iter = 2000,
  seed = 123,
  file = "exp2_model1_zoib")   # saves the fit so you don't have to refit

summary(model1) 

# =========================================================================
# SPEECH CATEGORIZATION TASK 
# =========================================================================

# Plot empirical data

average <- aggregate(
  response ~ VOT + talker_gender + CF0,
  data = exp2_vas,
  FUN = mean)

SE <- aggregate(
  response ~ VOT + talker_gender + CF0,
  data = exp2_vas,
  FUN = function(x) sd(x) / sqrt(length(x)))

average$SE <- SE$response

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
    axis.title = element_text(size = 15),
    axis.text = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13),
    legend.position = "right")

# Analysis

# Re-scale response data (no squeezing) and set contrasts

exp2_vas$vas_score <- rescale_01(exp2_vas$response, "VAS responses")

exp2_vas$VOT <- as.numeric(scale(exp2_vas$VOT))
contrasts(exp2_vas$talker_gender) = c(-1, 1)
contrasts(exp2_vas$CF0) = c(-1, 1)

# RESPONSE DISTRIBUTION CHECK
# How many responses fall in the interior (0, 1) vs exactly on the endpoints {0, 1}
# (all participants combined, after exclusions)

count_responses <- function(x, label) {
  x <- x[!is.na(x)]
  n     <- length(x)
  n0    <- sum(x == 0)
  n1    <- sum(x == 1)
  n_int <- sum(x > 0 & x < 1)
  stopifnot(n0 + n1 + n_int == n)
  counts <- c(n0, n1, n0 + n1, n_int, n)
  data.frame(
    task     = label,
    category = c("exactly 0", "exactly 1", "endpoints {0, 1}", "interior (0, 1)", "total"),
    n        = counts,
    percent  = round(100 * counts / n, 2)
  )
}

response_counts <- rbind(
  count_responses(exp2_gender$gender_rate, "Gender prototypicality (Model 1)"),
  count_responses(exp2_vas$vas_score,      "VAS task (Model 2)")
)
response_counts

# Per-listener endpoint use (VAS task)
by_subject <- exp2_vas %>%
  group_by(subject) %>%
  summarise(prop_endpoints = mean(vas_score %in% c(0, 1)), .groups = "drop")
summary(by_subject$prop_endpoints)
cat("Never at an endpoint:", sum(by_subject$prop_endpoints == 0),
    "| >= 95% at endpoints:", sum(by_subject$prop_endpoints >= 0.95),
    "| > 50%:", sum(by_subject$prop_endpoints > 0.5),
    "| < 10%:", sum(by_subject$prop_endpoints < 0.1), "\n")

# Model 2: zero-one-inflated beta

model2_formula <- bf(
  # mu: mean of the continuous (0-1) responses (logit link)
  vas_score ~ CF0 * VOT * talker_gender +
    (1 + CF0 + VOT + talker_gender | subject),
  # phi: precision of the continuous (0-1) responses (log link)
  phi ~ CF0 * VOT * talker_gender + (1 | subject),
  # zoi: probability of an endpoint response, 0 or 1 (alpha; logit link)
  zoi ~ CF0 * VOT * talker_gender + (1 | subject),
  # coi: probability that an endpoint response is 1 rather than 0 (gamma; logit link)
  coi ~ CF0 * VOT * talker_gender + (1 | subject)
)

model2 <- brm(
  model2_formula,
  data = exp2_vas,
  family = zero_one_inflated_beta(),
  prior = zoib_priors,
  chains = 4, cores = 4, iter = 2000,
  init = 0,
  backend = "cmdstanr",
  threads = threading(2),
  seed = 123,
  file = "exp2_model2_zoib")

summary(model2)
