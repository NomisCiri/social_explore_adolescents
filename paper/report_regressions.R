## load packages @andrea implement pck_mgmt script
pacman::p_load(tidyverse,
               rjson,
               data.table,
               gghalves,
               here,
               lme4,
               lmerTest,
               broom.mixed,
               infer,
               ggthemes,
               sjPlot,
               bayestestR)

'%!in%' <- function(x,y)!('%in%'(x,y))

options(scipen = 999,digits = 4)

## function to extract coefficients
source("utils/extract_coefficients.R")

## function to calculate Bayes Factor
source("utils/calculate_BF.R")

## set custom theme
source("https://raw.githubusercontent.com/AndGrad/custom_themes_ggplot/main/theme_plot.R")


## load clen data data
all_data <- read_csv(file = paste0(here(), "/data/social/data_social_all_participants_08-2024.csv"))

all_data <- all_data %>% 
  mutate(demo_quality_f = as.factor(demo_quality),
         age_f = factor(group, levels = c("adults", "adolescents")),
         treatment= factor(
           ifelse(demo_quality_f == "best" & age_f == "adults", "adu_best",
                  ifelse(demo_quality_f == "medium" & age_f == "adults", "adu_medium",
                         ifelse(demo_quality_f == "worst" & age_f == "adults", "adu_worst",
                                ifelse(demo_quality_f == "best" & age_f == "adolescents", "ado_best",
                                       ifelse(demo_quality_f == "medium" & age_f == "adolescents", "ado_medium",
                                              ifelse(demo_quality_f == "worst" & age_f == "adolescents", "ado_worst", NA)))))))) ## mutate IVs into factors


## Social learning

## mean copy by group t_test
t_test_copy <- 
  all_data %>%
  group_by(uniqueID, round, gem_found, age_f, demo_quality_f) %>%
  filter(social_info_use == "copy") %>%
  count(social_info_use) %>% 
  ungroup() %>% 
  filter(n != 0) %>% 
  group_by(uniqueID) %>% 
  mutate(mean_copy = mean(n), na.rm = TRUE) %>% 
  select(age_f, uniqueID, mean_copy) %>% 
  distinct() %>% 
  t.test(mean_copy ~ age_f, data = ., alternative = "two.sided")

copy_summary <- all_data %>% 
  group_by(uniqueID, round, gem_found, age_f, demo_quality_f, treatment) %>%
  filter(social_info_use == "copy") %>%
  count(social_info_use) %>% 
  ungroup() %>% 
  filter(n!=0) %>% 
  select(treatment, n ) %>% 
  group_by(treatment) %>% 
  summarise(mean_copy = round(mean(n),2),
            sd = round(sd(n),2))

## load model fit file
load(file = paste0(here(),'/G_Analysis_bevioral_data_social/modelfits/copy_age_advisor_model.RData'))


table_social_learning <- bayestestR::describe_posterior(copy_age_advisor_model, ci = .95, rope_range = c(-.1, .1))
table_social_learning %>% 
  dplyr::select( -c("ROPE_CI", "ROPE_high", "ROPE_low","Rhat","ESS"))


BF_table_social_learning <- bayestestR::bayesfactor_parameters(copy_age_advisor_model,
                                                      effects = "fixed",
                                                      direction = "two-sided",
                                                      null = 0)

plot(BF_table_social_learning)

## differences in points scored by group

## just raw difference in points across conditions
# t_test_points <- all_data %>% 
#   ungroup() %>% 
#   group_by(uniqueID) %>% 
#   mutate(mean_points_player = mean(tot_points, na.rm = TRUE)) %>% 
#   select(mean_points_player, age_f, uniqueID) %>% 
#   distinct() %>% 
#   ungroup() %>% 
#   stats::t.test(mean_points_player ~ age_f, data = ., alternative = "two.sided")

## load model fit object 
base::load(paste0(here(),'/G_Analysis_bevioral_data_social/modelfits/points_age_trial_advisor_model.RData'))

table_points <- bayestestR::describe_posterior(points_age_trial_advisor_model, ci = .95, rope_range = c(-.1, .1))
table_points %>% 
  dplyr::select( -c("ROPE_CI", "ROPE_high", "ROPE_low","Rhat","ESS"))

tabb
BF_table_points <- bayestestR::bayesfactor_parameters(points_age_trial_advisor_model,
                                               effects = "fixed",
                                               direction = "two-sided",
                                               null = 0)
