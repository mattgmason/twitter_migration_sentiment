# Load packages
library(tidyverse)
library(tidytext)
library(vader)
library(lubridate)

# Read in collected tweets
all_tweets_raw <-
  read_csv("tweets.csv") %>%
  filter(created_at >= "2013-01-01") %>%
  filter(created_at < "2023-01-01")

# Remove users with too many tweets (likely bots, or organisations)
all_tweets <- all_tweets_raw %>%
  mutate(total_days = as.numeric(difftime(as.Date("2023-06-01"), as.Date(user_created_at), "days"))) %>%
  mutate(tweets_per_day = tweet_count / total_days) %>%
  filter(tweets_per_day <= 50) %>%
  select(-c(total_days, tweets_per_day))

# Get the text column
text <- all_tweets$tweet

# Remove mentions and urls, and replace & with and
text <- gsub("@\\w+", "", text)
text <- gsub("https?://.+", "", text)
text <- gsub("&amp;", "and", text)

# Remove spaces and newlines
text <- gsub("\n", " ", text)
text <- gsub("^\\s+", "", text)
text <- gsub("\\s+$", "", text)
text <- gsub("[ |\t]+", " ", text)

# Put cleaned text into dataframe with other tweet data
text_data <- tibble(data.frame(all_tweets, text))

# Ensure tweets contain the strings needed, when urls and mentions removed; also exclude some words that largely relate to things we don't want (e.g. bird migration)
all_tweets_cleaned <- text_data %>%
  filter(
    grepl(
      "immigrant|immigrants|immigration|migrant|migrants|migration|asylum seeker|asylum seekers|refugee|refugees|undocumented worker|undocumented workers|guest worker|guest workers|EU worker|EU workers|non-UK worker|non-UK workers|foreign worker|foreign workers|human smuggler|human smugglers|human smuggling|human trafficker|human traffickers|human trafficking|illegals|foreigner|foreigners|illegal alien|illegal aliens|illegal worker|illegal workers|muslim|muslims|islam|islamist|islamists",
      text,
      ignore.case = TRUE
    )
  ) %>%
  filter(
    !grepl(
      "bird|ornithology|#wildlife|#deer|#buck|#antlers|#nature|github|Azure|Microsoft|Ubuntu|Python|SQL|cloud|bigdata|big data|virtual machine|DevOps",
      text,
      ignore.case = TRUE
    ) |
      !grepl(
        "migration|migrant",
        text,
        ignore.case = TRUE
      )
  )

# Save cleaned tweet data
write_csv(all_tweets_cleaned, "all_tweets_cleaned.csv")

# Run VADER on cleaned and filtered data
vader_results <- vader_df(all_tweets_cleaned$text)

# Combine tweet data with VADER results data
all_tweets_vader <- cbind(all_tweets_cleaned %>% select(-text), vader_results)

# Save VADER results data
write_csv(all_tweets_vader, "all_vader_tweets_cleaned.csv")
