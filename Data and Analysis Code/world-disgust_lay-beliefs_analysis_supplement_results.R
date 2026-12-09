library(lme4)
library(lmerTest)
library(emmeans)
library(tidyverse)
library(interactions)
library(cmdstanr)
library(brms)
library(kableExtra)
library(loo)
library(gridExtra)
library(ggdist)
library(tidybayes)
library(easystats)
library(modelr)
library(ggdist)

source("world-disgust_lay-beliefs_functions-and-objects.R", local = T)
source("world-disgust_lay-beliefs_processing.R", local = T)
source("world-disgust_lay-beliefs_analysis_main_text_results.R", local = T)


# set_cmdstan_path("C:/cmdstan/cmdstan-2.35.0")

################ effects of demographic variables on sense type X rating type individual interactions ###################################

#### main model adjusting for demographic variables

### run model

sense_mode_interaction_full_controls <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type + gender_trinary + age + education_linear + SES + (1 | country/participant_id), 
                 data = df_senses_long)

### plot results

## extract simple effects and contrasts


individual_control_means <- emmeans(sense_mode_interaction_full_controls, specs = pairwise ~ sense_type | use_type, 
                            disable.pbkrtest = T,
                            lmerTest.limit = 192170)

individual_control_use_contrasts <- contrast(individual_control_means, method = "pairwise", by = "sense_type")
individual_control_sense_contrasts <- contrast(individual_control_means, method = "pairwise", by = "use_type")

individual_control_means_df <- summary(individual_control_means)$emmeans

individual_control_means_df <- individual_control_means_df %>% 
  mutate(across(c(lower.CL, upper.CL), as.numeric))

individual_control_means_filtered <- individual_control_means_df %>%
  filter(sense_type != "taste")

individual_control_use_contrasts <- contrast(individual_control_means, method = "pairwise", by = "sense_type")
individual_control_sense_contrasts <- contrast(individual_control_means, method = "pairwise", by = "use_type")

individual_control_use_contrasts <- summary(individual_control_use_contrasts)

individual_control_use_contrasts_df <- data.frame(sense_type = individual_control_use_contrasts$sense_type, difference = individual_control_use_contrasts$estimate) %>%
  mutate(difference = abs(difference)) %>%
  mutate(difference = round(difference, 2))

individual_control_use_contrasts_df_filtered <- individual_control_use_contrasts_df %>%
  filter(sense_type != "taste")

## plot

p.list = lapply(sort(unique(individual_control_means_filtered$sense_type)), function(i) {
  means_plot_controls <- ggplot(individual_control_means_filtered[individual_control_means_filtered$sense_type==i,], aes(x = use_type, y = emmean, color = use_type), position = position_dodge(width = 0.25), size = 2 ) +
    geom_point(position = position_dodge(width = 0.25), size = 2) + 
    geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL)) +
    scale_color_manual(values = c("#1b9e77", "#d95f02")) +
    scale_y_continuous(breaks = c(0, 1, 2, 3, 4, 5, 6, 7), limits = c(0,7), expand = c(0, 0)) + 
    facet_wrap(~sense_type) +
    coord_flip() +
    theme(legend.position = "none") + 
    theme(
      axis.text.x = element_blank(),  # No text on the x-axis
      axis.title.x = element_blank(),  # No text on the x-axis
      axis.title.y = element_blank(),  # No text on the y-axis
      axis.ticks.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank()
    )
  
  inset_plot_controls <- ggplot(individual_control_use_contrasts_df_filtered[individual_control_use_contrasts_df_filtered$sense_type==i,], aes(x = sense_type, y = difference)) +
    geom_col(fill = color_vector[i]) + 
    scale_y_continuous(limits = c(0,7), expand = c(0, 0)) + 
    coord_flip() +
    theme_minimal() +
    labs(x = NULL, y = NULL) +  # Remove axis labels
    theme(
      axis.text.x = element_blank(),  # No text on the x-axis
      axis.text.y = element_blank(),  # No text on the y-axis
      axis.ticks = element_blank(),   # No axis ticks
      panel.grid = element_blank(),   # No grid lines
      axis.title = element_blank(),   # No axis titles
      panel.border = element_blank(), # Remove border
      plot.background = element_blank(), # Transparent background
      panel.background = element_blank(),
      strip.background = element_blank(),
      strip.text.x = element_blank(), # Transparent panel background
      plot.margin = margin(t = 0,  # Top margin
                           r = 0,  # Right margin
                           b = 0,  # Bottom margin
                           l = 0)
    ) 
  
  means_plot_controls + annotation_custom(grob = ggplotGrob(inset_plot_controls), xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
  
})

means_plot_controls_taste <- ggplot(individual_control_means_df[individual_control_means_df$sense_type=="taste",], aes(x = use_type, y = emmean, color = use_type), position = position_dodge(width = 0.25), size = 2 ) +
  geom_point(position = position_dodge(width = 0.25), size = 2) + 
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL)) +
  scale_color_manual(values = c("#1b9e77", "#d95f02")) +
  scale_y_continuous(breaks = c(0, 1, 2, 3, 4, 5, 6, 7), limits = c(0,7), expand = c(0, 0)) + 
  facet_wrap(~sense_type) +
  coord_flip() +
  theme(legend.position = "bottom") + 
  theme(
    axis.title.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) + 
  labs(y = "Estimated Marginal Mean", color = "Rating Type")

inset_plot_controls_taste <- ggplot(individual_control_use_contrasts_df[individual_control_use_contrasts_df$sense_type=="taste",], aes(x = sense_type, y = difference)) +
  geom_col(fill = "#1b9e77") + 
  scale_y_continuous(limits = c(0,7), expand = c(0, 0)) + 
  coord_flip() +
  theme_minimal() +
  labs(x = NULL, y = NULL) +  # Remove axis labels
  theme(
    axis.text.x = element_blank(),  # No text on the x-axis
    axis.text.y = element_blank(),  # No text on the y-axis
    axis.ticks = element_blank(),   # No axis ticks
    panel.grid = element_blank(),   # No grid lines
    axis.title = element_blank(),   # No axis titles
    panel.border = element_blank(), # Remove border
    plot.background = element_blank(), # Transparent background
    panel.background = element_blank(),
    strip.background = element_blank(),
    strip.text.x = element_blank(), # Transparent panel background
    plot.margin = margin(t = 0,  # Top margin
                         r = 0,  # Right margin
                         b = 0,  # Bottom margin
                         l = 0)
  ) 


taste_plot_controls <- means_plot_controls_taste + annotation_custom(grob = ggplotGrob(inset_plot_controls_taste), xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)

sense_plots_controls <- do.call(grid.arrange, c(p.list, nrow=4))

grid.arrange(sense_plots_controls, taste_plot_controls, heights = c(2.35, 1))

#### interactions between sense type, use type, and demographic variables


sense_mode_interaction_education <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type * education_linear + (1 | country/participant_id), 
                 data = df_senses_long)


sense_mode_interaction_age <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type * age + (1 | country/participant_id), 
                 data = df_senses_long)

sense_mode_interaction_SES <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type * SES + (1 | country/participant_id), 
                 data = df_senses_long)

sense_mode_interaction_gender <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type * gender_trinary + (1 | country/participant_id), 
                 data = df_senses_long)


education_plot <- interact_plot(
  sense_mode_interaction_education,
  pred = education_linear,
  modx = sense_type,
  mod2 = use_type,
  geom = "line",
  interval = T,
  colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
  y.label = "Predicted Sense Rating",
  x.label = "Education",
  legend.main = "Sense Type",
  mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)

education_slopes <-
  emtrends(
    sense_mode_interaction_education,
    ~ sense_type * use_type,
    var = "education_linear",
    disable.pbkrtest = T,
    lmerTest.limit = 338568
  )


SES_plot <- interact_plot(
  sense_mode_interaction_SES,
  pred = SES,
  modx = sense_type,
  mod2 = use_type,
  geom = "line",
  interval = T,
  colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
  y.label = "Predicted Sense Rating",
  x.label = "SES",
  legend.main = "Sense Type",
  mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)

SES_slopes <-
  emtrends(
    sense_mode_interaction_SES,
    ~ sense_type * use_type,
    var = "SES",
    disable.pbkrtest = T,
    lmerTest.limit = 338568
  )

age_plot <- interact_plot(
  sense_mode_interaction_age,
  pred = age,
  modx = sense_type,
  mod2 = use_type,
  geom = "line",
  interval = T,
  colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
  y.label = "Predicted Sense Rating",
  x.label = "Age",
  legend.main = "Sense Type",
  mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)

age_slopes <-
  emtrends(
    sense_mode_interaction_age,
    ~ sense_type * use_type,
    var = "age",
    disable.pbkrtest = T,
    lmerTest.limit = 338568
  )

gender_plot <- cat_plot(
  sense_mode_interaction_gender,
  pred = sense_type,
  modx = use_type,
  mod2 = gender_trinary,
  interval = T,
  mod2.labels = c("Women", "Men", "Other"),
  y.label = "Estimated Marginal Mean",
  x.label = "Sense Type",
  legend.main = "Rating Type",
  colors = c("#1b9e77", "#d95f02") 
) + 
  coord_flip()

gender_means <-
  emmeans(
    sense_mode_interaction_gender,
    ~ sense_type * use_type * gender_trinary,
    disable.pbkrtest = T,
    lmerTest.limit = 338568
  )

gender_pairs <- pairs(gender_means, simple = "each")

################ sense type X rating type interactions individual study sites ###################################

study_site_model_function <- function(study_site) {
  
  site <- paste0(study_site)
  
  # Run the linear mixed-effects model
  sense_mode_interaction <- lmer(sense_rating ~ sense_type * use_type + (1 | participant_id), data = df_senses_long %>% filter(country == site))
  
  # Extract the estimated marginal means
  emm <- emmeans(sense_mode_interaction, ~ sense_type | use_type, 
                 disable.pbkrtest = TRUE,
                 lmerTest.limit = 192170)
  
  # Convert estimated means to dataframe
  emm_df <- as.data.frame(summary(emm))
  
  # Create the desired dataframe format
  results <- tibble(
    Country = study_site,
    "Sight Efficacy" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[1], emm_df$lower.CL[1], emm_df$upper.CL[1]),
    "Sound Efficacy" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[2], emm_df$lower.CL[2], emm_df$upper.CL[2]),
    "Touch Efficacy" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[3], emm_df$lower.CL[3], emm_df$upper.CL[3]),
    "Smell Efficacy" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[4], emm_df$lower.CL[4], emm_df$upper.CL[4]),
    "Taste Efficacy" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[5], emm_df$lower.CL[5], emm_df$upper.CL[5]),
    "Sight Likelihood" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[6], emm_df$lower.CL[6], emm_df$upper.CL[6]),
    "Sound Likelihood" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[7], emm_df$lower.CL[7], emm_df$upper.CL[7]),
    "Touch Likelihood" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[8], emm_df$lower.CL[8], emm_df$upper.CL[8]),
    "Smell Likelihood" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[9], emm_df$lower.CL[9], emm_df$upper.CL[9]),
    "Taste Likelihood" = sprintf("%.2f [%.2f, %.2f]", emm_df$emmean[10], emm_df$lower.CL[10], emm_df$upper.CL[10])
  )
  
  return(results)
}


study_site_models_df <- map_dfr(senses_country_list, study_site_model_function)


study_site_models_df %>%
  kbl(format = "html") %>%
  kable_styling(full_width = F, position = "center") %>%
  column_spec(1, bold = TRUE)
################ individual socioecological factor variable analyses ###################################

country_hdi_interaction <- brm(mean_sense_rating ~ sense_type * use_type * HDI + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                               data = df_senses_country_long,                         
                               chains = 14,
                               seed = 21,
                               cores = 14,
                               iter = 3000,
                               backend = "cmdstanr",
                               # pre-specified covariance matrix must be passed to brms via data2 argument
                               data2 = list(linProx = linProx),
                               # regularising priors
                               prior = c(prior(normal(0, 1), class = Intercept),
                                         prior(normal(0, 1), class = b),
                                         prior(exponential(2), class = sdgp),
                                         prior(exponential(2), class = sd),
                                         prior(exponential(2), class = sigma)))

summary(country_hdi_interaction)

country_hdi_interaction_plot <- interact_plot(country_hdi_interaction,
                                              data = df_senses_country_long,
                                              pred = HDI,
                                              modx = sense_type,
                                              mod2 = use_type,
                                              geom = "line",
                                              interval = T,
                                              colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
                                              plot.points = T,
                                              partial.residuals = T,
                                              y.label = "Predicted Sense Rating at Study Site Level",
                                              x.label = "HDI",
                                              legend.main = "Sense Type",
                                              mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)


country_pathogen_interaction <- brm(mean_sense_rating ~ sense_type * use_type * pathogen_prevalence + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                    data = df_senses_country_long,                         
                                    chains = 14,
                                    seed = 21,
                                    cores = 14,
                                    iter = 4000,
                                    backend = "cmdstanr",
                                    # pre-specified covariance matrix must be passed to brms via data2 argument
                                    data2 = list(linProx = linProx),
                                    # regularising priors
                                    prior = c(prior(normal(0, 1), class = Intercept),
                                              prior(normal(0, 1), class = b),
                                              prior(exponential(2), class = sdgp),
                                              prior(exponential(2), class = sd),
                                              prior(exponential(2), class = sigma)))


summary(country_pathogen_interaction)

country_pathogen_interaction_plot <- interact_plot(country_pathogen_interaction,
                                                   data = df_senses_country_long,
                                                   pred = pathogen_prevalence,
                                                   modx = sense_type,
                                                   mod2 = use_type,
                                                   geom = "line",
                                                   interval = T,
                                                   colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
                                                   plot.points = T,
                                                   partial.residuals = T,
                                                   y.label = "Predicted Sense Rating at Study Site Level",
                                                   x.label = "Pathogen Prevalence",
                                                   legend.main = "Sense Type",
                                                   mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)


country_density_interaction <- brm(mean_sense_rating ~ sense_type * use_type * log_density + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                   data = df_senses_country_long,                         
                                   chains = 14,
                                   seed = 21,
                                   cores = 14,
                                   iter = 3000,
                                   backend = "cmdstanr",
                                   # pre-specified covariance matrix must be passed to brms via data2 argument
                                   data2 = list(linProx = linProx),
                                   # regularising priors
                                   prior = c(prior(normal(0, 1), class = Intercept),
                                             prior(normal(0, 1), class = b),
                                             prior(exponential(2), class = sdgp),
                                             prior(exponential(2), class = sd),
                                             prior(exponential(2), class = sigma)))


summary(country_density_interaction)

country_density_interaction_plot <- interact_plot(country_density_interaction,
                                                  data = df_senses_country_long,
                                                  pred = log_density,
                                                  modx = sense_type,
                                                  mod2 = use_type,
                                                  geom = "line",
                                                  interval = T,
                                                  colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
                                                  plot.points = T,
                                                  partial.residuals = T,
                                                  y.label = "Predicted Sense Rating at Study Site Level",
                                                  x.label = "Log Density",
                                                  legend.main = "Sense Type",
                                                  mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)



country_latitude_interaction <- brm(mean_sense_rating ~ sense_type * use_type * latitude_sqd + global_region + longitude + (1 | gr(iso2, cov = linProx)), # geospatial control for longitude only
                                    data = df_senses_country_long,                         
                                    chains = 14,
                                    seed = 21,
                                    cores = 14,
                                    iter = 3000,
                                    backend = "cmdstanr",
                                    # pre-specified covariance matrix must be passed to brms via data2 argument
                                    data2 = list(linProx = linProx),
                                    # regularising priors
                                    prior = c(prior(normal(0, 1), class = Intercept),
                                              prior(normal(0, 1), class = b),
                                              prior(exponential(2), class = sd)))


summary(country_latitude_interaction)

country_latitude_interaction_plot <- interact_plot(country_latitude_interaction,
                                                   data = df_senses_country_long,
                                                   pred = latitude_sqd,
                                                   modx = sense_type,
                                                   mod2 = use_type,
                                                   geom = "line",
                                                   interval = T,
                                                   colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
                                                   plot.points = T,
                                                   partial.residuals = T,
                                                   y.label = "Predicted Sense Rating at Study Site Level",
                                                   x.label = "Squared Latitude",
                                                   legend.main = "Sense Type",
                                                   mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)

grid.arrange(country_latitude_interaction_plot, country_density_interaction_plot, country_pathogen_interaction_plot, country_hdi_interaction_plot)

# leave one out cross validation with model using socioecological component

country_variable_ic <-
  loo(
    country_hdi_interaction,
    country_pathogen_interaction,
    country_density_interaction,
    country_latitude_interaction,
    country_factor_interaction_control,
    cores = 14
  )


################ comparing full country-level model with decomposed models ###################################

# information criteria comparison

## model without interaction

country_factor_baseline <-
  brm(
    mean_sense_rating ~ sense_type * use_type + country_factor + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)),
    data = df_senses_country_long,
    seed = 21,
    chains = 14,
    cores = 14, # need to adjust for machine
    iter = 3000,
    backend = "cmdstanr",
    stan_model_args = list(stanc_options = list("O1")),
    data2 = list(linProx = linProx),
    prior = c(
      prior(normal(0, 1), class = Intercept),
      prior(normal(0, 1), class = b),
      prior(exponential(2), class = sdgp),
      prior(exponential(2), class = sd),
      prior(exponential(2), class = sigma)
    )
  )

## model without socioecological factor

country_baseline <-
  brm(
    mean_sense_rating ~ sense_type * use_type + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)),
    data = df_senses_country_long,
    seed = 21,
    chains = 14,
    cores = 14, # need to adjust for machine
    iter = 3000,
    backend = "cmdstanr",
    data2 = list(linProx = linProx),
    prior = c(
      prior(normal(0, 1), class = Intercept),
      prior(normal(0, 1), class = b),
      prior(exponential(2), class = sdgp),
      prior(exponential(2), class = sd),
      prior(exponential(2), class = sigma)
    )
  )

## conduct leave one out cross validation

country_factor_ic <-
  loo(
    country_factor_interaction_control,
    country_factor_baseline,
    country_baseline,
    cores = 14  # need to adjust for machine
  )

################ country-level demographic moderators ###################################

## note that sri lanka is excluded from these analyses because maximum achieved education level did not vary across participants ## 

country_baseline_sample_moderators <- brm(mean_sense_rating ~ sense_type * use_type + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                          data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                                          chains = 14,
                                          seed = 21,
                                          cores = 14,  # need to adjust for machine
                                          iter = 3000,
                                          backend = "cmdstanr",
                                          # pre-specified covariance matrix must be passed to brms via data2 argument
                                          data2 = list(linProx = linProx),
                                          # regularising priors
                                          prior = c(prior(normal(0, 1), class = Intercept),
                                                    prior(normal(0, 1), class = b),
                                                    prior(exponential(2), class = sdgp),
                                                    prior(exponential(2), class = sd),
                                                    prior(exponential(2), class = sigma)))

country_ses_interaction <- brm(mean_sense_rating ~ sense_type * use_type * mean_SES + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                               data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                               chains = 14,
                               seed = 21,
                               cores = 14,  # need to adjust for machine
                               iter = 3000,
                               backend = "cmdstanr",
                               # pre-specified covariance matrix must be passed to brms via data2 argument
                               data2 = list(linProx = linProx),
                               # regularising priors
                               prior = c(prior(normal(0, 1), class = Intercept),
                                         prior(normal(0, 1), class = b),
                                         prior(exponential(2), class = sdgp),
                                         prior(exponential(2), class = sd),
                                         prior(exponential(2), class = sigma)))


summary(country_ses_interaction)

country_ses_interaction_plot <- interact_plot(country_ses_interaction,
                                              data = df_senses_country_long,
                                              pred = mean_SES,
                                              modx = sense_type,
                                              mod2 = use_type,
                                              geom = "line",
                                              interval = T
)

country_age_interaction <- brm(mean_sense_rating ~ sense_type * use_type * mean_age + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                               data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                               chains = 14,
                               seed = 21,
                               cores = 14,  # need to adjust for machine
                               iter = 3000,
                               backend = "cmdstanr",
                               # pre-specified covariance matrix must be passed to brms via data2 argument
                               data2 = list(linProx = linProx),
                               # regularising priors
                               prior = c(prior(normal(0, 1), class = Intercept),
                                         prior(normal(0, 1), class = b),
                                         prior(exponential(2), class = sdgp),
                                         prior(exponential(2), class = sd),
                                         prior(exponential(2), class = sigma)))


summary(country_age_interaction)

country_age_interaction_plot <- interact_plot(country_age_interaction,
                                              data = df_senses_country_long,
                                              pred = mean_age,
                                              modx = sense_type,
                                              mod2 = use_type,
                                              geom = "line",
                                              interval = T
)

country_student_interaction <- brm(mean_sense_rating ~ sense_type * use_type * sample_type + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                   data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                                   chains = 14,
                                   seed = 21,
                                   cores = 14,  # need to adjust for machine
                                   iter = 3000,
                                   backend = "cmdstanr",
                                   # pre-specified covariance matrix must be passed to brms via data2 argument
                                   data2 = list(linProx = linProx),
                                   # regularising priors
                                   prior = c(prior(normal(0, 1), class = Intercept),
                                             prior(normal(0, 1), class = b),
                                             prior(exponential(2), class = sdgp),
                                             prior(exponential(2), class = sd),
                                             prior(exponential(2), class = sigma)))


summary(country_student_interaction)

country_student_interaction_plot <- cat_plot(country_student_interaction,
                                             data = df_senses_country_long,
                                             pred = sense_type,
                                             modx = use_type,
                                             mod2 = sample_type,
                                             geom = "line"
)

country_gender_interaction <- brm(mean_sense_rating ~ sense_type * use_type * proportion_women + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                  data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                                  chains = 14,
                                  seed = 21,
                                  cores = 14,  # need to adjust for machine
                                  iter = 3000,
                                  backend = "cmdstanr", 
                                  # pre-specified covariance matrix must be passed to brms via data2 argument
                                  data2 = list(linProx = linProx),
                                  # regularising priors
                                  prior = c(prior(normal(0, 1), class = Intercept),
                                            prior(normal(0, 1), class = b),
                                            prior(exponential(2), class = sdgp),
                                            prior(exponential(2), class = sd),
                                            prior(exponential(2), class = sigma)))


summary(country_gender_interaction)

country_gender_interaction_plot <- interact_plot(country_gender_interaction,
                                                 data = df_senses_country_long,
                                                 pred = proportion_women,
                                                 modx = sense_type,
                                                 mod2 = use_type,
                                                 geom = "line",
                                                 interval = T
)

country_education_interaction <- brm(mean_sense_rating ~ sense_type * use_type * mean_education + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)), 
                                     data = df_senses_country_long %>% filter(country != "sri_lanka"),                         
                                     chains = 14,
                                     seed = 21,
                                     cores = 14,  # need to adjust for machine
                                     iter = 3000,
                                     backend = "cmdstanr", 
                                     # pre-specified covariance matrix must be passed to brms via data2 argument
                                     data2 = list(linProx = linProx),
                                     # regularising priors
                                     prior = c(prior(normal(0, 1), class = Intercept),
                                               prior(normal(0, 1), class = b),
                                               prior(exponential(2), class = sdgp),
                                               prior(exponential(2), class = sd),
                                               prior(exponential(2), class = sigma)))


summary(country_education_interaction)

country_education_interaction_plot <- interact_plot(country_education_interaction,
                                                    data = df_senses_country_long,
                                                    pred = mean_education,
                                                    modx = sense_type,
                                                    mod2 = use_type,
                                                    geom = "line",
                                                    interval = T
)

sample_variable_ic <-
  loo(
    country_ses_interaction,
    country_age_interaction,
    country_student_interaction,
    country_gender_interaction,
    country_education_interaction,
    country_baseline_sample_moderators,
    cores = 14
  )

