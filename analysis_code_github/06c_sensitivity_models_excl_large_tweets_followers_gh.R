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

# Load tweet data
tweet_data <- read_csv("matched_tweets.csv") %>%
  mutate(
    senti_cat = case_when(
      compound <= -0.5 ~ "Strongly Negative",
      compound > -0.5 & compound <= -0.05 ~ "Weakly Negative",
      compound < 0.05 & compound > -0.05 ~ "Neutral",
      compound < 0.5 & compound >= 0.05 ~ "Weakly Positive",
      compound >= 0.5 ~ "Strongly Positive"
    )
  ) %>%
  filter(!is.na(senti_cat)) %>%
  mutate(user_id = paste(author_id, "_", user_created_at)) %>%
  group_by(user_id) %>%
  mutate(followers = max(followers_count),
         followers_mean = mean(followers_count),
         followers_medi = median(followers_count),
         tweets = max(tweet_count),
         tweets_mean = mean(tweet_count),
         tweets_medi = median(tweet_count),
         tweets_in_dataset = n(),
         LAD = first(LAD21NM)) %>%
  ungroup()

# Get summary for followers, tweets and tweets in dataset
users <- tweet_data %>%
  select(user_id, 
         followers,
         followers_mean,
         followers_medi,
         tweets,
         tweets_mean,
         tweets_medi,
         tweets_in_dataset,
         LAD21NM) %>%
  unique()

users_lad <- users %>%
  group_by(LAD21NM) %>%
  summarise(count = n())

summary(users_lad)

users_lad_year <- tweet_data %>%
  group_by(floor_date(created_at, "years"), LAD21NM) %>%
  summarise(user_count = n_distinct(user_id),
            tweet_count = n()) %>%
  filter(LAD21NM != "City of London")

summary(users_lad_year)

summary(users$followers)
quantile(users$followers, 0.68)

summary(users$tweets_medi)
quantile(users$tweets_medi, 0.9)

summary(users$tweets_in_dataset)
quantile(users$tweets_in_dataset, 0.95)

# Get new tweet dataset count
nrow(tweet_data %>%
       filter(followers < 1000,
              tweets_in_dataset < 5))

# Compute new yearly senti data 
yearly_senti_data <- tweet_data %>%
  filter(followers < 1000,
         tweets_in_dataset < 5) %>%
  mutate(year = floor_date(created_at, "year")) %>%
  mutate(year = substr(year, 1, 4)) %>%
  group_by(year, LAD21NM) %>%
  summarise(
    count = n(),
    strong_pos = sum(senti_cat == "Strongly Positive"),
    pos = sum(senti_cat == "Weakly Positive"),
    strong_neg = sum(senti_cat == "Strongly Negative"),
    neg = sum(senti_cat == "Weakly Negative"),
    neut = sum(senti_cat == "Neutral"),
    mean_sentiment = mean(compound)
  ) %>%
  ungroup() %>%
  mutate(perc_strong_pos = strong_pos / count) %>%
  mutate(perc_strong_neg = strong_neg / count) %>%
  mutate(perc_pos = (strong_pos + pos) / count) %>%
  mutate(perc_neg = (strong_neg + neg) / count) %>%
  mutate(perc_neut = neut / count) %>%
  mutate(year = as.double(year))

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
