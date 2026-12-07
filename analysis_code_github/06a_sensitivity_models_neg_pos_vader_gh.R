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

### NEGATIVE ####

### MODEL 1 ###
# Create first set of models
model_1a <- feols(perc_neg ~ pop_density | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_1b <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_1c <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born  + unemployment + depri_decile | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

### MODEL 2 and 3###
# Create first set of models
model_2a <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_1 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_2b <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_3 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_2c <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_5 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

# Create first set of models
model_3a <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_1 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

model_3b <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_3 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)


model_3c <- feols(perc_neg ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_5 | year + region, 
                data = model_senti_data,
                weights = ~log(count),
                cluster ~LAD21NM)

###CREATE TABLE OF MODELS###

# Define models into a list
models <- list(
  "Model 1a" = model_1a,
  "Model 1b" = model_1b,
  "Model 1c" = model_1c,
  "Model 2a" = model_2a,
  "Model 2b" = model_2b,
  "Model 2c" = model_2c,
  "Model 3a" = model_3a,
  "Model 3b" = model_3b,
  "Model 3c" = model_3c)

# Coefficient map (filters and renames variables)
coef_map <- c(
  "pop_density" = "Population Density",
  "pop_under_35" = "Adults Aged Under 35 (%)",
  "level_4" = "Higher Education Qualifications (%)",
  "non_uk_born" = "Non-UK Born Residents (%)",
  "unemployment" = "Unemployment Rate",
  "depri_decile" = "Inverted Deprivation Decile",
  "nino_total_1" = "NI Reg. Total (% of Pop) - 1 Year",
  "nino_total_3" = "NI Reg. Total (% of Pop) - 3 Years",
  "nino_total_5" = "NI Reg. Total (% of Pop) - 5 Years",
  "nino_non_eu_14_1" = "NI Reg. Non EU-14 (% of Pop) - 1 Year",
  "nino_non_eu_14_3" = "NI Reg. Non EU-14 (% of Pop) - 3 Years",
  "nino_non_eu_14_5" = "NI RegNon EU-14 (% of Pop) - 5 Years"
)

### POSITIVE ####

### MODEL 1 ###
# Create first set of models
model_1a <- feols(perc_pos ~ pop_density | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_1b <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_1c <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + 
                    non_uk_born  + unemployment + depri_decile | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

### MODEL 2 and 3###
# Create first set of models
model_2a <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_1 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_2b <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_3 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_2c <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_total_5 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

# Create first set of models
model_3a <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_1 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)

model_3b <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_3 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)


model_3c <- feols(perc_pos ~ pop_density + pop_under_35 + level_4 + non_uk_born + 
                    unemployment + depri_decile + nino_non_eu_14_5 | year + region, 
                  data = model_senti_data,
                  weights = ~log(count),
                  cluster ~LAD21NM)
