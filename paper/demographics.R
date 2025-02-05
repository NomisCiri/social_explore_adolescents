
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


## DEMOGRAPHICS 
## demographics dataa
data_demographics <- read_csv(file = paste0(here(), "/data/social/data_social_all_participants_full_sample_demographics"))


## demographics before excluding participants

## adults gender and age
data_demographics %>% 
  select(group, gender, uniqueID) %>% 
  filter(group=="adults") %>% 
  distinct() %>% 
  group_by(gender) %>% 
  summarise(count = n())


data_demographics %>% 
  select(group, gender, uniqueID, age) %>% 
  filter(group=="adults") %>% 
  distinct() %>% 
  reframe( mean = mean(age, na.rm=TRUE),
           sd = sd(age, na.rm =TRUE),
           range = range(age, na.rm = TRUE))


## adolescents gender and age
data_demographics %>% 
  select(group, gender, uniqueID) %>% 
  filter(group=="adolescents") %>% 
  distinct() %>% 
  group_by(gender) %>% 
  summarise(count = n())


data_demographics %>% 
  select(group, gender, uniqueID, age) %>% 
  filter(group=="adolescents") %>% 
  distinct() %>% 
  reframe( mean = mean(age, na.rm=TRUE),
           sd = sd(age, na.rm =TRUE),
           range = range(age, na.rm = TRUE))


```

```{r}

## demographics after excluding participants

## adults gender and age
all_data %>% 
  select(group, gender, uniqueID) %>% 
  filter(group=="adults") %>% 
  distinct() %>% 
  group_by(gender) %>% 
  summarise(count = n())

all_data %>% 
  select(group, gender, uniqueID, age) %>% 
  filter(group=="adults") %>% 
  distinct() %>% 
  reframe( mean = mean(age, na.rm=TRUE),
           sd = sd(age, na.rm =TRUE),
           range = range(age, na.rm = TRUE))


## adolescents gender and age
all_data %>% 
  select(group, gender, uniqueID) %>% 
  filter(group=="adolescents") %>% 
  distinct() %>% 
  group_by(gender) %>% 
  summarise(count = n())



all_data %>% 
  select(group, uniqueID, age) %>% 
  dplyr::filter(group=="adolescents") %>% 
  distinct() %>%
  reframe( mean = mean(age, na.rm=TRUE),
           sd = sd(age, na.rm =TRUE),
           range = range(age, na.rm = TRUE))