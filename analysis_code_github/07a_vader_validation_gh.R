# Load packages
library(tidyverse)
library(lubridate)
library(psych)
library(scales)

# Read in RoBERTa data
validation_data <- read_csv("roberta.csv") %>%
  mutate(vader_cat = case_when(compound_vader <= -0.05 ~ "Negative",
                               compound_vader >= 0.05 ~ "Positive",
                               .default = "Neutral"),
         roberta_cat = case_when(predicted_sentiment == 0 ~ "Negative",
                                 predicted_sentiment == 2 ~ "Positive",
                                 .default = "Neutral"),
         same = case_when(vader_cat == roberta_cat ~ 1,
                          .default = 0))

# Find how many match as a proprtion of the total
nrow(validation_data %>%
       filter(same == 1)) / 
  nrow(validation_data)

# Create table for comparison
validation_table <- validation_data %>%
  group_by(vader_cat, roberta_cat) %>%
  summarise(n = sum(n()), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = roberta_cat,
                     values_from = n,
                     values_fill = 0)

# COmpute Cohen's Kappa
kappa_matrix <- as.matrix(validation_table[,-1])
rownames(kappa_matrix) <- validation_table$vader_cat

cohen.kappa(kappa_matrix)

# Summarise data by week
validation_data_week <- validation_data %>%
  mutate(week = floor_date(created_at, unit = "weeks")) %>%
  group_by(week, vader_cat, roberta_cat) %>%
  summarise(count = n(), 
            .groups = "drop")

# Get proportions for each model
week_prop_senti_cat <- bind_rows(validation_data_week %>%
  group_by(week, vader_cat) %>%
  summarise(n = sum(count), .groups = "drop") %>%
  group_by(week) %>%
  mutate(prop = n / sum(n),
         model = "VADER") %>%
    rename(senti_cat = vader_cat),
  validation_data_week %>%
    group_by(week, roberta_cat) %>%
    summarise(n = sum(count), .groups = "drop") %>%
    group_by(week) %>%
    mutate(prop = n / sum(n),
           model = "RoBERTa") %>%
    rename(senti_cat = roberta_cat)
)

# Plot 
fig_1_weekly_comparison <- ggplot() +
  geom_smooth(data = week_prop_senti_cat, aes(x = as.Date(week), y = prop, colour = model), method = "loess", span = 0.5, se = TRUE, fullrange = TRUE) + 
  geom_point(data = week_prop_senti_cat, aes(x = as.Date(week), y = prop, shape = model), size = 0.5, alpha = 0.25) +
  facet_wrap(~senti_cat) +
  labs(x = "",
       y = "Percentage of Tweets") +
  scale_color_manual("", values = c("#43BF71FF", "#35608DFF")) +
  scale_shape_manual("", values = c(16, 17)) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_date(date_labels="%Y", date_breaks = "1 year") +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 7),
    axis.title.y= element_text(size = 7),
    axis.text.x = element_text(size = 5),
    axis.text.y = element_text(size = 7),
    legend.text = element_text(size = 7),
    strip.text = element_text(size = 7)
  )

# Arrange figure
ggarrange(fig_1_weekly_comparison,
          ncol = 1, nrow = 1,
          legend = "bottom")

# Aggregate sentiment scores by week
sentiment_agg_week <- left_join(left_join(validation_data_week %>%
                                            drop_na() %>%
                                mutate(score = case_when(
                                  vader_cat == "Negative" ~ -1,
                                  vader_cat == "Neutral"  ~ 0,
                                  vader_cat == "Positive" ~ 1)) %>%
                                group_by(week) %>%
                                summarise(vader_week_sentiment =
                                            sum(score * count) / sum(count),
                                          .groups = "drop"),
                             validation_data_week %>%
                               drop_na() %>%
                               mutate(score = case_when(
                                 roberta_cat == "Negative" ~ -1,
                                 roberta_cat == "Neutral"  ~ 0,
                                 roberta_cat == "Positive" ~ 1)) %>%
                               group_by(week) %>%
                               summarise(roberta_week_sentiment =
                                           sum(score * count) / sum(count),
                                         .groups = "drop"),
                             by = "week"),
                             validation_data %>%
                               drop_na() %>%
                               mutate(week = floor_date(created_at, unit = "weeks")) %>%
                               group_by(week) %>%
                               summarise(mean_vader_senti = mean(compound_vader),
                                         .groups = "drop"), 
                             by = "week")

# Plot
fig_2_agg_week <- ggplot() +
  geom_point(data = sentiment_agg_week, aes(x = vader_week_sentiment, y = roberta_week_sentiment), alpha = 0.2, size = 0.5) +
  geom_smooth(data = sentiment_agg_week, aes(x = vader_week_sentiment, y = roberta_week_sentiment), colour = "black", method = "lm") +
  scale_shape_manual("", values = c(16)) +
  xlab("VADER Week-Level Aggregated Categories") +
  ylab("RoBERTa Week-Level Aggregated Categories") +
  geom_text(aes(x = min(sentiment_agg_week$vader_week_sentiment) +
                  (max(sentiment_agg_week$vader_week_sentiment) - 
                     min(sentiment_agg_week$vader_week_sentiment))*0.2, 
                label = paste0("Correlation Coefficient = ", round(cor(sentiment_agg_week$vader_week_sentiment,
                                                                                  sentiment_agg_week$roberta_week_sentiment), 3)), 
                y = max(sentiment_agg_week$roberta_week_sentiment) -
                  (max(sentiment_agg_week$roberta_week_sentiment) - 
                     min(sentiment_agg_week$roberta_week_sentiment))*0.2), 
            colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

fig_2_agg_week_mean_senti <- ggplot() +
  geom_point(data = sentiment_agg_week, aes(x = mean_vader_senti, y = roberta_week_sentiment), alpha = 0.2, size = 0.5) +
  geom_smooth(data = sentiment_agg_week, aes(x = mean_vader_senti, y = roberta_week_sentiment), colour = "black", method = "lm") +
  scale_shape_manual("", values = c(16)) +
  xlab("VADER Week-Level Mean Sentiment") +
  ylab("RoBERTa Week-Level Aggregated Categories") +
  geom_text(aes(x = min(sentiment_agg_week$mean_vader_senti) +
                  (max(sentiment_agg_week$mean_vader_senti) - 
                     min(sentiment_agg_week$mean_vader_senti))*0.2, 
                label = paste0("Correlation Coefficient = ", round(cor(sentiment_agg_week$mean_vader_senti,
                                                                       sentiment_agg_week$roberta_week_sentiment), 3)), 
                y = max(sentiment_agg_week$roberta_week_sentiment) -
                  (max(sentiment_agg_week$roberta_week_sentiment) - 
                     min(sentiment_agg_week$roberta_week_sentiment))*0.2), 
            colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Arrange figure
ggarrange(fig_2_agg_week,
          fig_2_agg_week_mean_senti,
          ncol = 2, nrow = 1,
          legend = "right",
          labels = c("a", "b"))

# Summarise data by LAD
validation_data_lad <- validation_data %>%
  group_by(LAD21NM, vader_cat, roberta_cat) %>%
  summarise(count = n(), 
            .groups = "drop")

# Aggregate sentiment scores by LAD
sentiment_agg_lad <- left_join(validation_data_lad %>%
                                  mutate(score = case_when(
                                    vader_cat == "Negative" ~ -1,
                                    vader_cat == "Neutral"  ~ 0,
                                    vader_cat == "Positive" ~ 1)) %>%
                                  group_by(LAD21NM) %>%
                                  summarise(vader_lad_sentiment =
                                              sum(score * count) / sum(count),
                                            .groups = "drop"),
                                validation_data_lad %>%
                                  mutate(score = case_when(
                                    roberta_cat == "Negative" ~ -1,
                                    roberta_cat == "Neutral"  ~ 0,
                                    roberta_cat == "Positive" ~ 1)) %>%
                                  group_by(LAD21NM) %>%
                                  summarise(roberta_lad_sentiment =
                                              sum(score * count) / sum(count),
                                            .groups = "drop"),
                                by = "LAD21NM")

# Plot
fig_3_agg_lad <- ggplot() +
  geom_point(data = sentiment_agg_lad, aes(x = vader_lad_sentiment, y = roberta_lad_sentiment), alpha = 0.2, size = 0.5) +
  geom_smooth(data = sentiment_agg_lad, aes(x = vader_lad_sentiment, y = roberta_lad_sentiment), colour = "black", method = "lm") +
  scale_shape_manual("", values = c(16)) +
  xlab("VADER LAD-Level Sentiment") +
  ylab("RoBERTa LAD-Level Sentiment") +
  geom_text(aes(x = min(sentiment_agg_lad$vader_lad_sentiment) +
                  (max(sentiment_agg_lad$vader_lad_sentiment) - 
                     min(sentiment_agg_lad$vader_lad_sentiment))*0.2, 
                label = paste0("Correlation Coefficient = ", round(cor(sentiment_agg_lad$vader_lad_sentiment,
                                                                                  sentiment_agg_lad$roberta_lad_sentiment), 3)),
                y = max(sentiment_agg_lad$roberta_lad_sentiment) -
                  (max(sentiment_agg_lad$roberta_lad_sentiment) - 
                     min(sentiment_agg_lad$roberta_lad_sentiment))*0.2), 
            colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Arrange figure
ggarrange(fig_3_agg_lad,
          ncol = 1, nrow = 1,
          legend = "right")

# Summarise data by year and LAD
validation_data_year_lad <- validation_data %>%
  mutate(year = floor_date(created_at, unit = "years")) %>%
  group_by(year, LAD21NM, vader_cat, roberta_cat) %>%
  summarise(count = n(), 
            .groups = "drop")

# Aggregate sentiment scores by LAD
sentiment_agg_year_lad <- left_join(validation_data_year_lad %>%
                                 mutate(score = case_when(
                                   vader_cat == "Negative" ~ -1,
                                   vader_cat == "Neutral"  ~ 0,
                                   vader_cat == "Positive" ~ 1)) %>%
                                 group_by(year, LAD21NM) %>%
                                 summarise(vader_year_lad_sentiment =
                                             sum(score * count) / sum(count),
                                           .groups = "drop"),
                               validation_data_year_lad %>%
                                 mutate(score = case_when(
                                   roberta_cat == "Negative" ~ -1,
                                   roberta_cat == "Neutral"  ~ 0,
                                   roberta_cat == "Positive" ~ 1)) %>%
                                 group_by(year, LAD21NM) %>%
                                 summarise(roberta_year_lad_sentiment =
                                             sum(score * count) / sum(count),
                                           .groups = "drop"),
                               by = c("year", "LAD21NM"))

# Plot
fig_4_agg_year_lad <- ggplot() +
  geom_point(data = sentiment_agg_year_lad, aes(x = vader_year_lad_sentiment, y = roberta_year_lad_sentiment), alpha = 0.2, size = 0.5) +
  geom_smooth(data = sentiment_agg_year_lad, aes(x = vader_year_lad_sentiment, y = roberta_year_lad_sentiment), colour = "black", method = "lm") +
  scale_shape_manual("", values = c(16)) +
  xlab("VADER LAD-Year-Level Sentiment") +
  ylab("RoBERTa LAD-Year-Level Sentiment") +
  geom_text(aes(x = min(sentiment_agg_year_lad$vader_year_lad_sentiment) +
                  (max(sentiment_agg_year_lad$vader_year_lad_sentiment) - 
                     min(sentiment_agg_year_lad$vader_year_lad_sentiment))*0.2, 
                label = paste0("Correlation Coefficient = ", round(cor(sentiment_agg_year_lad$vader_year_lad_sentiment,
                                                                                  sentiment_agg_year_lad$roberta_year_lad_sentiment), 3)), 
                y = max(sentiment_agg_year_lad$roberta_year_lad_sentiment) -
                  (max(sentiment_agg_year_lad$roberta_year_lad_sentiment) - 
                     min(sentiment_agg_year_lad$roberta_year_lad_sentiment))*0.2), 
            colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 9),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Arrange figure
ggarrange(fig_4_agg_year_lad,
          ncol = 1, nrow = 1,
          legend = "right")
