# Load packages
library(tidyverse)
library(dotwhisker)
library(plm)
library(broom)
library(ggpubr)
library(sandwich)
library(lmtest)
library(sjPlot)
library(sjmisc)
library(sjlabelled)
library(sandwich)
library(lmtest)
library(modelsummary)
library(fixest)

# Load lad score data by year
yearly_senti_data <- read_csv("yearly_senti_data.csv")

# Load model data
model_data <- read_csv("model_data.csv")

# Join data together and standardise variables
model_senti_data <- inner_join(yearly_senti_data, model_data) %>%
  drop_na %>%
  mutate(pop_under_35 = scale(pop_under_35),
         level_4 = scale(level_4_25_64),
         non_uk_born = scale(non_uk_born),
         pop_density = scale(pop_density),
         unemployment = scale(unemployment),
         depri_decile = scale(decile_inv),
         depri_quintile = scale(quintile_inv),
         nino_total_1 = scale(nino_total_1),
         nino_total_3 = scale(nino_total_3),
         nino_total_5 = scale(nino_total_5),
         nino_non_eu_1 = scale(nino_non_eu_1),
         nino_non_eu_3 = scale(nino_non_eu_3),
         nino_non_eu_5 = scale(nino_non_eu_5),
         nino_non_eu_14_1 = scale(nino_non_eu_14_1),
         nino_non_eu_14_3 = scale(nino_non_eu_14_3),
         nino_non_eu_14_5 = scale(nino_non_eu_14_5))

# Get summary of tweet count
summary(model_senti_data$count)

# Get lowest 10%, 20% and 25%
quantile(model_senti_data$count, 0.1)
quantile(model_senti_data$count, 0.2)
quantile(model_senti_data$count, 0.25)

# Exclude small tweet counts
model_senti_data <- model_senti_data %>%
  filter(count > 48)

### MODEL 1 ###
# Create first set of models
model_1a <- feols(mean_sentiment ~ pop_density | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_1b <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_1c <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born  + unemployment + depri_decile | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

### MODEL 2 and 3###
# Create first set of models
model_2a <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                  unemployment + depri_decile + nino_total_1 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_2b <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                  unemployment + depri_decile + nino_total_3 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_2c <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                  unemployment + depri_decile + nino_total_5 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

# Create first set of models
model_3a <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                  unemployment + depri_decile + nino_non_eu_14_1 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_3b <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                  unemployment + depri_decile + nino_non_eu_14_3 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)


model_3c <- feols(mean_sentiment ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_5 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)
