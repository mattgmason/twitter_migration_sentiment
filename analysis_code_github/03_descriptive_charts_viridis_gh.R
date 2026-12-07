# Load packages
library(scales)
library(sf)
library(ggpubr)
library(tidyverse)
library(lubridate)
library(ggspatial)
library(viridis)
library(patchwork)

### TWEET CHARTS ###
# Read in analysis dataset and compute sentiment categories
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
  filter(!is.na(senti_cat))

### FIGURE 2 ####
# Get weekly data for chart 2a
weekly_senti_data <- tweet_data %>% 
  mutate(week = floor_date(as.Date(created_at), "week")) %>%
  group_by(week) %>%
  summarise(
    count = n(),
    strong_pos = sum(senti_cat == "Strongly Positive"),
    pos = sum(senti_cat == "Weakly Positive"),
    strong_neg = sum(senti_cat == "Strongly Negative"),
    neg = sum(senti_cat == "Weakly Negative"),
    neut = sum(senti_cat == "Neutral"),
    weekly_senti = mean(compound)
  ) %>%
  ungroup() %>%
  mutate(perc_strong_pos = strong_pos / count) %>%
  mutate(perc_strong_neg = strong_neg / count) %>%
  mutate(perc_pos = (strong_pos + pos) / count) %>%
  mutate(perc_neg = (strong_neg + neg) / count) %>%
  mutate(perc_neut = neut / count)

# Create line chart 2a
fig_2_weekly_senti <- ggplot(data = weekly_senti_data, aes(x = as.Date(week), y = weekly_senti)) +
  geom_point(alpha = 0) +
  geom_smooth(method = "loess", span = 0.5, se = TRUE, col = "black", fullrange = TRUE) +
  geom_hline(yintercept = 0, linetype = "longdash", col = "red") +
  xlab("") +
  ylab("Sentiment Score") +
  coord_cartesian(ylim=c(-0.1, 0.05)) +
  scale_x_date(date_labels="%Y", date_breaks = "1 year") +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 8),
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8)
  )

# Create dataset with categeories for sentiment for chart 2b
cat_week_data <- tweet_data %>% 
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
  mutate(week = floor_date(as.Date(created_at), "week")) %>%
  group_by(week, senti_cat) %>%
  summarise(count= n())

# Create stacked bar chart 2b
fig_2_cat_week <- ggplot(cat_week_data, aes(fill = factor(senti_cat, levels = c("Strongly Positive", "Weakly Positive", "Neutral", "Weakly Negative", "Strongly Negative")), y = count, x = as.Date(week))) + 
  geom_area(position = "fill", stat = "identity") +
  scale_fill_manual("", values = c("#BBDF27FF", "#43BF71FF", "#21908CFF", "#35608DFF", "#482576FF")) +
  scale_y_continuous(labels = percent_format(), expand = c(0, 0)) +
  scale_x_date(date_labels="%Y", date_breaks = "1 year", expand = c(0, 0)) +
  xlab("") +
  ylab("Percentage of Tweets") +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm"),
    legend.position = "bottom"
  )

# Arrange figures
(fig_2_weekly_senti + fig_2_cat_week)  +
  plot_annotation(tag_levels = 'a') +
  plot_layout(
    ncol = 2,
    guides = "collect"
  ) & theme(legend.position = 'bottom')

### FIGURE 3 ####
# Get weekly data by neutral and strong categories for figure 3a and 3b
weekly_neut_strong <- weekly_senti_data %>% select(week, perc_neut, perc_strong_neg, perc_strong_pos) %>%
  mutate("Neutral" = perc_neut) %>%
  mutate("Strongly Negative" = perc_strong_neg) %>%
  mutate("Strongly Positive" = perc_strong_pos) %>%
  gather(senti_cat, perc, Neutral:"Strongly Positive")

# Create line charts for fig 3a
fig_3_neutral <- ggplot() +
  geom_smooth(data = weekly_neut_strong %>% filter(senti_cat == "Neutral"), aes(x = as.Date(week), y = perc, colour = senti_cat), method = "loess", span = 0.5, se = TRUE) +
  geom_point(data = weekly_neut_strong %>% filter(senti_cat == "Neutral"), aes(x = as.Date(week), y = perc, shape = senti_cat), size = 0.3, alpha = 0.25) +
  scale_color_manual("", values = c("#21908CFF")) +
  scale_shape_manual("", values = c(16)) +
  xlab("") +
  ylab("Percentage of Tweets") +
  coord_cartesian(ylim=c(0.05, 0.3)) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_date(date_labels="%Y", date_breaks = "1 year") +
  geom_vline(xintercept = as.Date("2016-06-19"), linetype = "longdash", col = "black", linewidth = 0.3, alpha = 0.5) +
  geom_text(aes(x = as.Date("2016-08-25"), label = "Referendum on EU \n Membership (23 June 2016)", y = 0.077), colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Create line charts for fig 3b
fig_3_strong <- ggplot() +
  geom_smooth(data = weekly_neut_strong %>% filter(senti_cat != "Neutral"), aes(x = as.Date(week), y = perc, colour = senti_cat), method = "loess", span = 0.5, se = TRUE) +
  geom_point(data = weekly_neut_strong %>% filter(senti_cat != "Neutral"), aes(x = as.Date(week), y = perc, shape = senti_cat), size = 0.3, alpha = 0.25) +
  scale_color_manual("", values = c("#35608DFF", "#43BF71FF")) +
  scale_shape_manual("", values = c(16, 17)) +
  xlab("") +
  ylab("Percentage of Tweets") +
  coord_cartesian(ylim=c(0.05, 0.3)) +
  scale_y_continuous(labels = percent_format()) +
  scale_x_date(date_labels="%Y", date_breaks = "1 year") +
  geom_vline(xintercept = as.Date("2016-06-19"), linetype = "longdash", col = "black", linewidth = 0.3, alpha = 0.5) +
  geom_text(aes(x = as.Date("2016-08-25"), label = "Referendum on EU \n Membership (23 June 2016)", y = 0.077), colour = "black", angle = 0, size = 3) +
  theme_bw() + 
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Arrange figures
(fig_3_neutral + fig_3_strong)  +
  plot_annotation(tag_levels = 'a') +
  plot_layout(
    ncol = 2,
  ) & theme(legend.position = 'bottom')


### FIGURE 4 MAPS ####
# Load in region shapefile
uk_nuts1_shp <- st_read("regions.shp") %>%
  filter(nuts118nm != "Northern Ireland")

# Import inset boundaries
lad_inset <- read_sf("lad_inset.shp")

# Get total mean sentiment
total_senti <- tweet_data %>%
  group_by(LAD21NM) %>%
  summarize(count = n(),
            mean_sentiment = mean(compound, na.rm = TRUE)) %>%
  ungroup()

# Join to shapefile
total_senti_sf <- inner_join(lad_inset, total_senti, by = c("ons_name" = "LAD21NM")) %>%
  select(ons_name, mean_sentiment)

# Create map
total_senti_map <- ggplot() + 
  geom_sf(data = total_senti_sf, aes(fill = mean_sentiment), linewidth = 0.01) + scale_fill_stepsn(name = "Mean Tweet Sentiment", 
                                                                                                   colours = viridis(n = 11, option = "D"),
                                                                                                   breaks = c(-0.2, -0.1, -0.05, 0, 0.05, 0.1, 0.2),
                                                                                                   limits = c(-0.2, 0.2),
                                                                                                   labels = c("-0.2", "-0.1", "-0.05", "0", "0.05", "0.1", "0.2"),
                                                                                                   oob = scales::squish) +
  geom_sf(data = uk_nuts1_shp,
          fill = NA,
          colour = "white",
          linewidth = 0.05) +
  theme_void() + 
  theme(legend.key.width = unit(1, "cm"),
                       legend.title = element_text(size = 8, face = "bold"),
                       legend.text = element_text(size = 8))  + 
  annotate("text", x = 838845, y = 311936, label = "Greater London", size = 3)

# Arrange figure
ggarrange(total_senti_map,
          ncol = 1, nrow = 1,
          legend = "right")

