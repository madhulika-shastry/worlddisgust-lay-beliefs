library(tidyverse)
library(readxl)
library(psych)
library(easystats)

source("world-disgust_lay-beliefs_functions-and-objects.R", local = T)

########## load data #########################

df_senses <- read.csv("world-disgust_lay-beliefs_data.csv")

########## wrangle dataframe #################

df_senses <- df_senses %>%
  
  ## create participant ID for each participant
  
  mutate(participant_id = row_number()) %>%
  
  ## rename variables to be more descriptive
  
  rename(completion_time_seconds = Duration__in_seconds_) %>%
  rename(sense_sight_efficacy = senseeff_1) %>%
  rename(sense_sound_efficacy = senseeff_2) %>%
  rename(sense_smell_efficacy = senseeff_3) %>%
  rename(sense_taste_efficacy = senseeff_4) %>%
  rename(sense_touch_efficacy = senseeff_5) %>%
  rename(sense_sight_likelihood = senselike_1) %>%
  rename(sense_sound_likelihood = senselike_2) %>%
  rename(sense_smell_likelihood = senselike_3) %>%
  rename(sense_taste_likelihood = senselike_4) %>%
  rename(sense_touch_likelihood = senselike_5) %>%
  
  ## filter data based on pre-registered criteria
  
  filter(is.na(age) | age > 17) %>%
  filter(attchk == 1) %>%
  filter(completion_time_seconds > 120) %>%
  filter(completion_time_seconds < 5000) %>%
  drop_na(sense_sight_efficacy) %>%
  drop_na(sense_sound_efficacy) %>%
  drop_na(sense_smell_efficacy) %>%
  drop_na(sense_taste_efficacy) %>%
  drop_na(sense_touch_efficacy) %>%
  drop_na(sense_sight_likelihood) %>%
  drop_na(sense_sound_likelihood) %>%
  drop_na(sense_smell_likelihood) %>%
  drop_na(sense_taste_likelihood) %>%
  drop_na(sense_touch_likelihood) %>%
  
  ## format demographic variables
  
  mutate(
    gender = dplyr::recode_factor(
      gender,
      "0" = "cis_woman",
      "1" = "cis_man",
      "2" = "trans_woman",
      "3" = "trans_man",
      "4" = "other",
      "5" = NULL,
      .missing = NULL
    )
  ) %>%
  mutate(
    gender_cis_only = dplyr::recode_factor(
      gender,
      "cis_woman" = "cis_woman",
      "cis_man" = "cis_man",
      "trans_woman" = NULL,
      "trans_man" = NULL,
      "other" = NULL,
      .missing = NULL
    )
  )   %>%
  mutate(
    gender_trinary = dplyr::recode_factor(
      gender,
      "cis_woman" = "cis_woman",
      "cis_man" = "cis_man",
      "trans_woman" = "other",
      "trans_man" = "other",
      "other" = "other",
      .missing = NULL
    )
  ) %>%
  mutate(education = factor(educate, ordered = T),
         education_binary = ifelse(education > 1, 1, 0),
         education_binary = factor(education_binary, levels = c(0,1), labels = c("primary", "more than primary"))) %>%
  mutate(education_linear = as.numeric(education))

# format education levels so they're universal across study sites

df_senses$education <- recode(df_senses$education, "1" = "1", "2" = "2", "3" = "3", "3.5" = "4", "4" = "4", "5" = "5", "20" = "2", "30" = "3", "50" = "5")


# filter out countries with less than 80 participants

sample_size_function_senses <- function(study_site){
  
  site <- paste0(study_site)
  
  filter(df_senses[which(df_senses$country == site), ], n() > 79) 
  
}

df_senses <- map_dfr(full_country_list, sample_size_function_senses)

########## create long dataframe ############################### 

# create long dataframe

df_senses_long <- df_senses %>%
  pivot_longer(
    matches(
      "sense_sight|sense_sound|sense_smell|sense_taste|sense_touch"),
    names_prefix = "sense_",
    names_to = c("sense_type", "use_type"),
    names_sep = "_",
    values_to = "sense_rating"
  ) %>%
  
  # convert variables to proper format
  
  mutate(sense_type = factor(sense_type, levels = c("sight", "sound", "touch", "smell", "taste")))


########## create country-level dataframe ########################

## create dataframe

nation_code_list <- c("AU", "AT", "BD", "BE", "BR", "CA", "CL", "CN", "CO", "HR", "CZ", "DK", 
                      "EC", "GB", "EE", "FI", "FR", "GE", "GR", "GT", "HU", "IS", "ID", "IR", 
                      "IE", "IL", "IT", "JP", "LV", "LB", "LT", "MY", "MX", "NL", "NG", "NO", 
                      "PK", "PE", "PH", "PL", "PT", "QA", "RO", "SA", "RS", "SG", "SK", "KR", 
                      "ES", "LK", "SE", "CH", "TH", "TR", "UG", "UA", "US", "VN")

df_senses_country <- df_senses %>%
  mutate(education_linear = as.numeric(education)) %>%
  group_by(country) %>%
  summarise(
    sense_sight_efficacy = mean(sense_sight_efficacy, na.rm = TRUE),
    sense_sound_efficacy = mean(sense_sound_efficacy, na.rm = TRUE),
    sense_touch_efficacy = mean(sense_touch_efficacy, na.rm = TRUE),
    sense_smell_efficacy = mean(sense_smell_efficacy, na.rm = TRUE),
    sense_taste_efficacy = mean(sense_taste_efficacy, na.rm = TRUE),
    sense_sight_likelihood = mean(sense_sight_likelihood, na.rm = TRUE),
    sense_sound_likelihood = mean(sense_sound_likelihood, na.rm = TRUE),
    sense_touch_likelihood = mean(sense_touch_likelihood, na.rm = TRUE),
    sense_smell_likelihood = mean(sense_smell_likelihood, na.rm = TRUE),
    sense_taste_likelihood = mean(sense_taste_likelihood, na.rm = TRUE),
    mean_age = mean(age, na.rm = T),
    mean_SES = mean(SES, na.rm = T),
    mean_education = mean(education_linear, na.rm = T),
    proportion_women = sum(as.character(gender_cis_only) == "cis_woman", na.rm = T) / n()
  )

df_senses_country <- add_moderator_variables(df_senses_country)

## create long dataframe

df_senses_country_long <- df_senses %>%
  mutate(education_linear = as.numeric(education)) %>%
  group_by(country) %>%
  summarise(
    sense_sight_efficacy = mean(sense_sight_efficacy, na.rm = TRUE),
    sense_sound_efficacy = mean(sense_sound_efficacy, na.rm = TRUE),
    sense_touch_efficacy = mean(sense_touch_efficacy, na.rm = TRUE),
    sense_smell_efficacy = mean(sense_smell_efficacy, na.rm = TRUE),
    sense_taste_efficacy = mean(sense_taste_efficacy, na.rm = TRUE),
    sense_sight_likelihood = mean(sense_sight_likelihood, na.rm = TRUE),
    sense_sound_likelihood = mean(sense_sound_likelihood, na.rm = TRUE),
    sense_touch_likelihood = mean(sense_touch_likelihood, na.rm = TRUE),
    sense_smell_likelihood = mean(sense_smell_likelihood, na.rm = TRUE),
    sense_taste_likelihood = mean(sense_taste_likelihood, na.rm = TRUE),
    mean_age = mean(age, na.rm = T),
    mean_SES = mean(SES, na.rm = T),
    mean_education = mean(education_linear, na.rm = T),
    proportion_women = sum(as.character(gender_cis_only) == "cis_woman", na.rm = T) / n()
  ) %>%
  pivot_longer(
    matches(
      "sense_sight|sense_sound|sense_smell|sense_taste|sense_touch"),
    names_prefix = "sense_",
    names_to = c("sense_type", "use_type"),
    names_sep = "_",
    values_to = "mean_sense_rating"
  ) %>%
  mutate(sense_type = factor(sense_type, levels = c("sight", "sound", "touch", "smell", "taste")))

df_senses_country_long <- add_moderator_variables(df_senses_country_long)

## wrangle linguistic proximity data

### linguistic proximity data

linDist <- 
  read_xlsx("2F Country Distance 1pml adj.xlsx") %>%
  select(-ISO) %>%
  as.matrix()

rownames(linDist) <- colnames(linDist)

linDist <- linDist[nation_code_list,nation_code_list]

diag(linDist) <- 0

linDist <- linDist / max(linDist)

linProx <- 1 - linDist

subregion_names <- c(
  "Australia/New Zealand",
  "Central America",
  "East Africa",
  "East Asia",
  "East Europe",
  "North America",
  "North Europe",
  "South America",
  "South Asia",
  "South East Asia",
  "South Europe",
  "West Africa",
  "West Asia",
  "West Europe"
)

############### principal component analysis on country-level variables ################# 

# prepare matrix for PCA

country_factor_matrix <- df_senses_country %>%
  select(c("HDI", "pathogen_prevalence", "log_density", "latitude_sqd")) %>%
  datawizard::standardise(.)

# test suitability of data for PCA

KMO(country_factor_matrix)

# determine # of components to extract

factor_number <-
  parameters::n_components(x = country_factor_matrix, rotation = "oblimin")
plot(factor_number)

# run PCA

component_analysis <-
  psych::pca(country_factor_matrix, nfactors = 1)

# extract scores

country_factor_scores <- factor.scores(country_factor_matrix, component_analysis, method="Thurstone")

country_factor_scores <- as.tibble(country_factor_scores$scores)

df_senses_country$country_factor <- country_factor_scores$PC1 

df_senses_country$country_factor <- datawizard::standardise(df_senses_country$country_factor)

# merge back into country-level dataframes

country_factor_join <- df_senses_country %>%
  select(c("country", "country_factor"))

df_senses_country_long <- left_join(df_senses_country_long, country_factor_join, by = "country")
df_senses_country <- left_join(df_senses_country, country_factor_join, by = "country")

