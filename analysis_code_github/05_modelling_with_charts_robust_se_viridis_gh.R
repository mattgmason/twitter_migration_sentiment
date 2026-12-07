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
library(patchwork)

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

model_1a_tidy <- tidy(model_1a) %>% mutate(model = "Model 1a")
model_1b_tidy <- tidy(model_1b) %>% mutate(model = "Model 1b")
model_1c_tidy <- tidy(model_1c) %>% mutate(model = "Model 1c")

# Bind models together and add p-value star column
models_1 <- bind_rows(model_1a_tidy, model_1b_tidy, model_1c_tidy) %>%
  arrange(desc(model)) %>%
  mutate(pval_star = case_when(
    p.value < 0.001 ~ "***p<0.001",
    p.value < 0.01 ~ "**p<0.01",
    p.value < 0.05 ~ "*p<0.05",
    .default = "Not Significant"
  ),
  pval_star = factor(
    pval_star,
    levels = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    )
  ))

models_1_filtered <- models_1 %>%
  filter(!grepl("factor\\(year\\)", term)) %>%         
  filter(!grepl("factor\\(region\\)", term))

# Dummy data to force all legend items to appear
dummy_shapes <- data.frame(
  term = models_1_filtered$term[1], 
  x = 999,
  y = 1,
  pval_star = factor(
    c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    ),
    levels = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    )
  )
)

# Create model plot
model_plot_1 <- dwplot(models_1_filtered,
                       vline = geom_vline(
                         xintercept = 0,
                         colour = "grey60",
                         linetype = 2,
                       ),
                       dot_args = list(aes(shape = pval_star)),
                       show_intercept = FALSE) %>% # plot line at zero _behind_coefs
  relabel_predictors(
    c(pop_density = "Population Density",
      pop_under_35 = "Adults Aged Under 35 (%)",
      level_4 = "Higher Education Qualifications (%)",
      non_uk_born = "Non-UK Born Residents (%)",
      unemployment = "Unemployment Rate (%)",
      depri_decile = "Inverted Deprivation Decile"
    )
  ) +
  geom_point(
    data = dummy_shapes,
    aes(x = x, y = y, shape = pval_star),
    inherit.aes = FALSE
  ) +
  scale_color_manual(name = "Models", 
                     values = c("#43BF71FF", "#21908CFF", "#35608DFF"),
                     labels = c("Model 1c: With Socioeconomic Factors",
                                "Model 1b: With Demographic Factors",
                                "Model 1a: Base Model - Population Density")) +
  scale_shape_manual(
    name = "Statistical Significance",
    values = c(
      "***p<0.001" = 15,
      "**p<0.01"   = 17,
      "*p<0.05"    = 16,
      "Not Significant" = 1
    ),
    breaks = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    ),
    na.translate = FALSE,
    drop = FALSE
  ) +
  theme_bw() + 
  xlim(-0.012, 0.022) + 
  xlab("Standardised Coefficients") + ylab("") +
  geom_vline(xintercept = 0,
             colour = "grey60",
             linetype = 2) +
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 8),
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm")
  )

# Arrange figure
ggarrange(model_plot_1,
          ncol = 1, nrow = 1,
          legend = "right")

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

model_2a_tidy <- tidy(model_2a) %>% mutate(model = "Model 2a")
model_2b_tidy <- tidy(model_2b) %>% mutate(model = "Model 2b")
model_2c_tidy <- tidy(model_2c) %>% mutate(model = "Model 2c")

# Bind models together and add p-value star column
models_2 <- bind_rows(model_2a_tidy, model_2b_tidy, model_2c_tidy) %>%
  arrange(desc(model)) %>%
  mutate(pval_star = case_when(
    p.value < 0.001 ~ "***p<0.001",
    p.value < 0.01 ~ "**p<0.01",
    p.value < 0.05 ~ "*p<0.05",
    .default = "Not Significant"
  ),
  pval_star = factor(
    pval_star,
    levels = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    )
  ))

models_2_filtered <- models_2 %>%
  filter(!grepl("factor\\(year\\)", term)) %>%         
  filter(!grepl("factor\\(region\\)", term))

# Create model plot
model_plot_2 <- dwplot(models_2_filtered,
                       vline = geom_vline(
                         xintercept = 0,
                         colour = "grey60",
                         linetype = 2
                       ),
                       dot_args = list(aes(shape = pval_star)),
                       show_intercept = FALSE) %>% # plot line at zero _behind_coefs
  relabel_predictors(
    c(pop_density = "Population Density",
      pop_under_35 = "Adults Aged Under 35 (%)",
      level_4 = "Higher Education Qualifications (%)",
      non_uk_born = "Non-UK Born Residents (%)",
      unemployment = "Unemployment Rate (%)",
      depri_decile = "Inverted Deprivation Decile",
      nino_total_1 = "Total NI Registrations",
      nino_total_3 = "Total NI Registrations",
      nino_total_5 = "Total NI Registrations"
    )
  ) +
  geom_point(
    data = dummy_shapes,
    aes(x = x, y = y, shape = pval_star),
    inherit.aes = FALSE
  ) +
  scale_color_manual(name = "Models", 
                     values = c("#43BF71FF", "#21908CFF", "#35608DFF"), 
                     labels = c("Model 2c and 3c: NI Registrations, Last 5 Years",
                                "Model 2b and 3b: NI Registrations, Last 3 Years",
                                "Model 2a and 3a: NI Registrations, Current Year")) +
  scale_shape_manual(
    name = "Statistical Significance",
    values = c(
      "***p<0.001" = 15,
      "**p<0.01"   = 17,
      "*p<0.05"    = 16,
      "Not Significant" = 1
    ),
    breaks = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    ),
    na.translate = FALSE,
    drop = FALSE
  ) + 
  theme_bw() + 
  xlim(-0.012, 0.022) + 
  xlab("Standardised Coefficients") + ylab("") +
  geom_vline(xintercept = 0,
             colour = "grey60",
             linetype = 2) +
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 7),
    axis.text.y = element_text(size = 8),
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm"),
    legend.position = "bottom",
    legend.direction = "vertical"
  ) +
  guides(
    shape = "none"
  )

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

model_3a_tidy <- tidy(model_3a) %>% mutate(model = "Model 3a")
model_3b_tidy <- tidy(model_3b) %>% mutate(model = "Model 3b")
model_3c_tidy <- tidy(model_3c) %>% mutate(model = "Model 3c")

# Bind models together and add p-value star column
models_3 <- bind_rows(model_3a_tidy, model_3b_tidy, model_3c_tidy) %>%
  arrange(desc(model)) %>%
  mutate(pval_star = case_when(
    p.value < 0.001 ~ "***p<0.001",
    p.value < 0.01 ~ "**p<0.01",
    p.value < 0.05 ~ "*p<0.05",
    .default = "Not Significant"
  ),
  pval_star = factor(
    pval_star,
    levels = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    )
  ))

models_3_filtered <- models_3 %>%
  filter(!grepl("factor\\(year\\)", term)) %>%         
  filter(!grepl("factor\\(region\\)", term))

# Create model plot
model_plot_3 <- dwplot(models_3_filtered,
                       vline = geom_vline(
                         xintercept = 0,
                         colour = "grey60",
                         linetype = 2
                       ),
                       dot_args = list(aes(shape = pval_star)),
                       show_intercept = FALSE) %>% # plot line at zero _behind_coefs
  relabel_predictors(
    c(pop_density = "Population Density",
      pop_under_35 = "Adults Aged Under 35 (%)",
      level_4 = "Higher Education Qualifications (%)",
      non_uk_born = "Non-UK Born Residents (%)",
      unemployment = "Unemployment Rate (%)",
      depri_decile = "Inverted Deprivation Decile",
      nino_non_eu_14_1 = "Non-EU-14 NI Registrations",
      nino_non_eu_14_3 = "Non-EU-14 NI Registrations",
      nino_non_eu_14_5 = "Non-EU-14 NI Registrations"
    )
  ) +
  geom_point(
    data = dummy_shapes,
    aes(x = x, y = y, shape = pval_star),
    inherit.aes = FALSE
  ) +
  scale_color_manual(name = "Models", 
                     values = c("#43BF71FF", "#21908CFF", "#35608DFF"),
                     labels = c("Model 2c and 3c: NI Registrations, Last 5 Years",
                                "Model 2b and 3b: NI Registrations, Last 3 Years",
                                "Model 2a and 3a: NI Registrations, Current Year")) +
  scale_shape_manual(
    name = "Statistical Significance",
    values = c(
      "***p<0.001" = 15,
      "**p<0.01"   = 17,
      "*p<0.05"    = 16,
      "Not Significant" = 1
    ),
    breaks = c(
      "***p<0.001",
      "**p<0.01",
      "*p<0.05",
      "Not Significant"
    ),
    na.translate = FALSE,
    drop = FALSE
  ) + 
  theme_bw() + 
  xlim(-0.012, 0.022) + 
  xlab("Standardised Coefficients") + ylab("") +
  geom_vline(xintercept = 0,
             colour = "grey60",
             linetype = 2) +
  theme(
    axis.title.x = element_text(size = 8),
    axis.title.y= element_text(size = 8),
    axis.text.x = element_text(size = 7),
    axis.text.y = element_text(size = 8),
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.3, "cm"),
    legend.position = "bottom",
    legend.direction = "vertical"
  ) +
  guides(
    colour = "none"
  )

# Arrange figure
(model_plot_2 + model_plot_3) +
  plot_annotation(tag_levels = 'a') +
  plot_layout(
    ncol = 2,
    guides = "collect"
  ) & theme(legend.position = 'bottom',
            legend.justification = "left",
            legend.box.just = "top")
