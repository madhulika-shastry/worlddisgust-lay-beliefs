library(lme4)
library(lmerTest)
library(emmeans)
library(tidyverse)
library(interactions)
library(cmdstanr)
library(brms)
library(kableExtra)
library(ggpubr)
library(gridExtra)
library(ggdist)
library(lazyeval)
library(tidybayes)
library(easystats)
library(modelr)
library(synchrony)
library(ggdist)
library(scales)
library(viridis)


source("world-disgust_lay-beliefs_functions-and-objects.R", local = T)
source("world-disgust_lay-beliefs_processing.R", local = T)

# set_cmdstan_path("C:/cmdstan/cmdstan-2.35.0")



#################### individual-level model in pooled sample ################ 

# run model

sense_mode_interaction <- 
  lmerTest::lmer(sense_rating ~ sense_type * use_type + (1 | country/participant_id), 
                 data = df_senses_long)

# obtain simple effects and pairwise comparisons 

individual_means <- emmeans(sense_mode_interaction, specs = pairwise ~ sense_type | use_type, 
               disable.pbkrtest = T,
               lmerTest.limit = 192170)

individual_use_contrasts <- contrast(individual_means, method = "pairwise", by = "sense_type")
individual_sense_contrasts <- contrast(individual_means, method = "pairwise", by = "use_type")

# plot results

## create dataframes for plotting

individual_means_df <- summary(individual_means)$emmeans

individual_means_df <- individual_means_df %>% 
  mutate(across(c(lower.CL, upper.CL), as.numeric))

individual_means_filtered <- individual_means_df %>%
  filter(sense_type != "taste")

individual_use_contrasts <- contrast(individual_means, method = "pairwise", by = "sense_type")
individual_sense_contrasts <- contrast(individual_means, method = "pairwise", by = "use_type")

individual_use_contrasts <- summary(individual_use_contrasts)

individual_use_contrasts_df <- data.frame(sense_type = individual_use_contrasts$sense_type, difference = individual_use_contrasts$estimate) %>%
  mutate(difference = abs(difference)) %>%
  mutate(difference = round(difference, 2))

individual_use_contrasts_df_filtered <- individual_use_contrasts_df %>%
  filter(sense_type != "taste")

## prepare color scheme

colors <- c("#d95f02", "#d95f02", "#1b9e77", "#1b9e77")

sense_types <- sort(unique(individual_means_filtered$sense_type))
color_vector <- setNames(colors, sense_types)

## create plot (Figure 2)

p.list = lapply(sort(unique(individual_means_filtered$sense_type)), function(i) {
  means_plot <- ggplot(individual_means_filtered[individual_means_filtered$sense_type==i,], aes(x = use_type, y = emmean, color = use_type), position = position_dodge(width = 0.25), size = 2 ) +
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
  
  inset_plot <- ggplot(individual_use_contrasts_df_filtered[individual_use_contrasts_df_filtered$sense_type==i,], aes(x = sense_type, y = difference)) +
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
  
  means_plot + annotation_custom(grob = ggplotGrob(inset_plot), xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
  
})

means_plot_taste <- ggplot(individual_means_df[individual_means_df$sense_type=="taste",], aes(x = use_type, y = emmean, color = use_type), position = position_dodge(width = 0.25), size = 2 ) +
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

inset_plot_taste <- ggplot(individual_use_contrasts_df[individual_use_contrasts_df$sense_type=="taste",], aes(x = sense_type, y = difference)) +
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


taste_plot <- means_plot_taste + annotation_custom(grob = ggplotGrob(inset_plot_taste), xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)

sense_plots <- do.call(grid.arrange, c(p.list, nrow=4))

grid.arrange(sense_plots, taste_plot, heights = c(2.35, 1))

ggsave("figure_2.png", dpi = 3000, width = 6, height = 6.25)


#################### mapping sense ranking patterns across study sites #################

######### plot ranking data

### efficacy 

# create data processing function

bump_function_country_efficacy  <-
  function(study_site) {
    site <- paste0(study_site)
    
    means_data <- df_senses[which(df_senses$country == site), ] %>%
      summarise(
        mean_sight = mean(sense_sight_efficacy, na.rm = T),
        mean_sound = mean(sense_sound_efficacy, na.rm = T),
        mean_smell = mean(sense_smell_efficacy, na.rm = T),
        mean_taste = mean(sense_taste_efficacy, na.rm = T),
        mean_touch = mean(sense_touch_efficacy, na.rm = T),
      ) %>%
      pivot_longer(
        matches(
          "mean_"),
        names_prefix = "mean_",
        names_to = "sense_type",
        values_to = "sense_mean"
      ) %>%
      mutate(country = study_site)
    
    means_data$sense_rank = rank(means_data$sense_mean)
    
    means_data
    
    
  }

# create and wrangle dataframe

bump_df_efficacy <- map_dfr(senses_country_list, bump_function_country_efficacy )


bump_df_efficacy[,"sense_rank"] <- 
  abs(
    bump_df_efficacy[,"sense_rank"] -6
  )


### function to determine whether order is typical or atypical

check_order <- function(data) {
  expected_ranks <- c("sight" = 1, "sound" = 2, "touch" = 3, "smell" = 4, "taste" = 5)
  all(data$sense_rank == expected_ranks[data$sense_type])
}

# Apply the function to each country
bump_df_efficacy <- bump_df_efficacy %>%
  group_by(country) %>%
  mutate(order_type = ifelse(check_order(cur_data()), "typical", "atypical")) %>%
  ungroup()

# set factors and their levels

bump_df_efficacy <- bump_df_efficacy %>%
  mutate(sense_type = factor(sense_type, levels = c("sight", "sound", "touch", "smell", "taste"))) %>%
  mutate(country = as.factor(country)) %>%
  mutate(
    order_numeric = as.numeric(factor(paste(if_else(order_type == "typical", 1, 2), country)))
  ) %>%
  mutate(
    country = fct_reorder(country, order_numeric)
  )  %>%
    mutate(
    country = fct_rev(country)
  )

# reorder country name vector for labels

efficacy_reordered_countries <- levels(bump_df_efficacy$country)

senses_country_labels_efficacy <- senses_country_list_plots[match(efficacy_reordered_countries, names(senses_country_list_plots))]


### prepare plot

min_diff <- min(diff(sort(unique(bump_df_efficacy$sense_rank))))
offset <- min_diff * 0.07  # Adjust the factor 0.1 as needed


line_data <- bump_df_efficacy %>%
  group_by(country) %>%
  arrange(country, sense_rank) %>%
  mutate(sense_rank_start = sense_rank + offset,  # Adjust the start point
         next_sense_rank_end = lead(sense_rank) - offset,  # Adjust the end point
         next_country = lead(country)) %>%
  filter(country == next_country) %>%
  ungroup()

### Create plot

efficacy_rank_plot <- ggplot() +
  geom_point(data = bump_df_efficacy, aes(x = sense_rank, y = country, color = sense_type), size = 4, alpha = .7) +
  geom_segment(data = line_data, aes(x = sense_rank_start, xend = next_sense_rank_end, y = country, yend = country, color = order_type), 
               size = 3, alpha = 0.3, lineend = "round") +
  scale_color_manual(values = c("typical" = "#4477aa", "atypical" = "grey", "sight" = "#bb5566", "sound" = "#ffa600", "touch" = "#007f7f", "smell" = "#6c2a9a", "taste" = "#556b2f"), breaks = c("sight", "sound", "touch", "smell", "taste")) +
  scale_x_reverse(breaks = 1:nrow(bump_df_efficacy)) +
  theme_classic() +
  labs(color = "Sense Type", y = "Country", x = "Sense Rank", title = "Efficacy Rankings") +
  scale_y_discrete(labels = senses_country_labels_efficacy) +
  theme(axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        legend.position = "none")



### likelihood 

# create data processing function

bump_function_country_likelihood  <-
  function(study_site) {
    site <- paste0(study_site)
    
    means_data <- df_senses[which(df_senses$country == site), ] %>%
      summarise(
        mean_sight = mean(sense_sight_likelihood, na.rm = T),
        mean_sound = mean(sense_sound_likelihood, na.rm = T),
        mean_smell = mean(sense_smell_likelihood, na.rm = T),
        mean_taste = mean(sense_taste_likelihood, na.rm = T),
        mean_touch = mean(sense_touch_likelihood, na.rm = T),
      ) %>%
      pivot_longer(
        matches(
          "mean_"),
        names_prefix = "mean_",
        names_to = "sense_type",
        values_to = "sense_mean"
      ) %>%
      mutate(country = study_site)
    
    means_data$sense_rank = rank(means_data$sense_mean)
    
    means_data
    
    
  }

# create and wrangle dataframe

bump_df_likelihood <- map_dfr(senses_country_list, bump_function_country_likelihood )

bump_df_likelihood[,"sense_rank"] <- 
  abs(
    bump_df_likelihood[,"sense_rank"] -6
  )

bump_df_likelihood <- bump_df_likelihood %>%
  group_by(country) %>%
  mutate(order_type = ifelse(check_order(cur_data()), "typical", "atypical")) %>%
  ungroup()

# set factors and their levels

bump_df_likelihood <- bump_df_likelihood %>%
  mutate(sense_type = factor(sense_type, levels = c("sight", "sound", "touch", "smell", "taste"))) %>%
  mutate(country = as.factor(country)) %>%
  mutate(
    order_numeric = as.numeric(factor(paste(if_else(order_type == "typical", 1, 2), country)))
  ) %>%
  mutate(
    country = fct_reorder(country, order_numeric)
  )  %>%
  mutate(
    country = fct_rev(country)
  )

# reorder country name vector for labels

likelihood_reordered_countries <- levels(bump_df_likelihood$country)

senses_country_labels_likelihood <- senses_country_list_plots[match(likelihood_reordered_countries, names(senses_country_list_plots))]

### prepare plot

min_diff <- min(diff(sort(unique(bump_df_likelihood$sense_rank))))
offset <- min_diff * 0.07  # Adjust the factor 0.1 as needed

line_data <- bump_df_likelihood %>%
  group_by(country) %>%
  arrange(country, sense_rank) %>%
  mutate(sense_rank_start = sense_rank + offset,  # Adjust the start point
         next_sense_rank_end = lead(sense_rank) - offset,  # Adjust the end point
         next_country = lead(country)) %>%
  filter(country == next_country) %>%
  ungroup()

### create plot

likelihood_rank_plot <- ggplot() +
  geom_point(data = bump_df_likelihood, aes(x = sense_rank, y = country, color = sense_type), size = 4, alpha = .7) +
  geom_segment(data = line_data, aes(x = sense_rank_start, xend = next_sense_rank_end, y = country, yend = country, color = order_type), 
               size = 3, alpha = 0.3, lineend = "round") +
  scale_color_manual(values = c("typical" = "#4477aa", "atypical" = "grey", "sight" = "#bb5566", "sound" = "#ffa600", "touch" = "#007f7f", "smell" = "#6c2a9a", "taste" = "#556b2f"), breaks = c("sight", "sound", "touch", "smell", "taste")) +
  scale_x_reverse(breaks = 1:nrow(bump_df_likelihood)) +
  theme_classic() +
  labs(color = "Sense Type", y = "Country", x = "Sense Rank", title = "Likelihood Rankings") +
  scale_y_discrete(labels = senses_country_labels_likelihood) +
  theme(axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        legend.position = "none")

### Facet plots together (figure 3)

ggarrange(efficacy_rank_plot, likelihood_rank_plot,
          common.legend = T, legend = "bottom",
          label.x = 4
) 

ggsave("figure_3.png", dpi = 3000, width = 14, height = 9.5, limitsize = F)


############## Calculate Kendal's W

bump_df_efficacy_wide <- bump_df_efficacy %>%
  select(-c("sense_mean", "order_type", "order_numeric")) %>%
  pivot_wider(
    names_from = country,
    values_from = sense_rank
  ) %>%
  select(-"sense_type")

bump_df_likelihood_wide <- bump_df_likelihood %>%
  select(-c("sense_mean", "order_type", "order_numeric")) %>%
  pivot_wider(
    names_from = country,
    values_from = sense_rank
  ) %>%
  select(-"sense_type")

kendall.w(bump_df_efficacy_wide)
kendall.w(bump_df_likelihood_wide)

#################### country-level model with ecological variable ################ 

# run model 

country_factor_interaction_control <-
  brm(
    mean_sense_rating ~ sense_type * use_type * country_factor + global_region + gp(latitude, longitude) + (1 | gr(iso2, cov = linProx)),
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

# obtain coefficients

model_parameters(country_factor_interaction_control)

# plot interaction (Figure 4)

country_factor_interaction_control_plot <- interact_plot(country_factor_interaction_control,
                                                         data = df_senses_country_long,
                                                         pred = country_factor,
                                                         modx = sense_type,
                                                         mod2 = use_type,
                                                         geom = "line",
                                                         interval = T,
                                                         colors = c("#bb5566", "#ffa600", "#007f7f", "#6c2a9a", "#556b2f"),
                                                         plot.points = T,
                                                         partial.residuals = T,
                                                         y.label = "Predicted Sense Rating at Study Site Level",
                                                         x.label = "Geospatial Flourishing Index",
                                                         legend.main = "Sense Type",
                                                         mod2.labels = c("Efficacy Ratings", "Likelihood Ratings")
)

ggsave("figure_4.png", dpi = 3000, width = 9, height = 4.75)

# obtain simple slopes and pairwise contrasts

country_slopes_all <- emtrends(country_factor_interaction_control, ~sense_type * use_type, var = "country_factor")
country_slopes_sense <- emtrends(country_factor_interaction_control, ~sense_type, var = "country_factor")
country_slopes_use <- emtrends(country_factor_interaction_control, ~use_type, var = "country_factor")

country_factor_pairwise_all <- contrast(country_slopes_all, method = "pairwise")
country_factor_pairwise_sense <- contrast(country_slopes_sense, method = "pairwise")
country_factor_pairwise_use <- contrast(country_slopes_use, method = "pairwise")

# create plot of posterior distributions for simple slopes (Figure S4)

posterior_df <- country_slopes_all %>%
  gather_emmeans_draws()

posterior_df$interaction_levels <- paste(posterior_df$sense_type, posterior_df$use_type)

posterior_df %>%
  ggplot(aes(x = .value, y = interaction_levels)) +
  stat_slabinterval(aes(fill = interaction_levels, fill_ramp = after_stat(level)), .width = c(.66, .95)) + 
  scale_fill_ramp_discrete(na.translate = F) + 
  scale_fill_manual(values = c("#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa", "#ccddaa"), guide = "none") +  
  labs(x = "Simple Slopes and Highest Posterior Density Intervals for Geospatial Flourishing Index", 
       y = "Sense Type - Rating Type Combination",
       fill_ramp = "Interval") + 
  theme_bw() + 
  geom_vline(xintercept = 0, color = "indianred", linetype = "dashed") +
  theme(legend.position = "bottom")


# create table of pairwise comparisons (Table S5)

country_factor_pairwise_all_df <- as.data.frame(country_factor_pairwise_all) %>%
  rename(
    "Pairwise Comparison" = contrast,
    "Estimate" = estimate,
    "Lower HPD" = lower.HPD,
    "Upper HPD" = upper.HPD
  )

country_factor_pairwise_table <- country_factor_pairwise_all_df %>%
  kbl(digits = c(0, 2, 2, 2), format = "html", col.names = c("Pairwise Comparison", "Estimate", "Lower HPD", "Upper HPD")) %>%
  kable_styling(full_width = F, position = "center") %>%
  column_spec(1, bold = TRUE) %>%
  footnote(general = "HPD = Highest Posterior Density.")

# probe reversals between sound and touch ratings

## obtain simple effects and pairwise comparisons for sense ratings across socio-ecological factor

country_means_all <- emmeans(country_factor_interaction_control, ~sense_type * use_type | country_factor,
                     at = list(country_factor = c(-2,-1,0,1,2)))

country_means_contrasts <- contrast(country_means_all, method = "pairwise", by = "country_factor")

## create table for contrasts of interest

country_means_contrasts <- summary(country_means_contrasts)

sound_touch_eff_contrasts <- country_means_contrasts[
  country_means_contrasts$contrast == "sound efficacy - touch efficacy",]

sound_touch_like_contrasts <- country_means_contrasts[
  country_means_contrasts$contrast == "sound likelihood - touch likelihood",]

sound_touch_eff_contrasts_df <- as.data.frame(sound_touch_eff_contrasts) %>%
  rename(
    "Pairwise Comparison" = contrast,
    "Socio-Ecological Factor Score" = country_factor,
    "Estimate" = estimate,
    "Lower HPD" = lower.HPD,
    "Upper HPD" = upper.HPD
  )

sound_touch_like_contrasts_df <- as.data.frame(sound_touch_like_contrasts) %>%
  rename(
    "Pairwise Comparison" = contrast,
    "Socio-Ecological Factor Score" = country_factor,
    "Estimate" = estimate,
    "Lower HPD" = lower.HPD,
    "Upper HPD" = upper.HPD
  )

sound_touch_contrasts_df <- bind_rows(sound_touch_eff_contrasts_df, sound_touch_like_contrasts_df)

sound_touch_contrasts_df %>%
  kbl(digits = c(0, 2, 2, 2, 2), format = "html", col.names = c("Pairwise Comparison", "Global Flourishing Index Score", "Estimate", "Lower HPD", "Upper HPD")) %>%
  kable_styling(full_width = F, position = "center") %>%
  column_spec(1, bold = TRUE)

#################### mapping mean ratings across study sites ################ 

### Plot means across study sites (Figure 5)

## create function 

dumbbell_function_with_axis <-
  function(sense_efficacy,
           sense_likelihood) {
    sense <- gsub('sense_', '', sense_efficacy)
    sense <- gsub('_efficacy', '', sense)
    
    df_dumbbell <- df_senses %>%
      group_by(country) %>%
      summarise_(
        mean_efficacy = interp( ~ mean(v_1), v_1 = as.name(sense_efficacy)),
        mean_likelihood = interp( ~ mean(v_2), v_2 = as.name(sense_likelihood))
      ) %>%
      mutate(difference = mean_efficacy - mean_likelihood) %>%
      pivot_longer(
        matches("mean"),
        names_prefix = "mean_",
        names_to = "use_type",
        values_to = "sense_rating"
      )
    
    df_dumbbell$country <- str_to_title(df_dumbbell$country)
    
    df_dumbbell$country <- recode(
      df_dumbbell$country,
      "Us" = "USA",
      "Czech_republic" = "Czech Republic",
      "Saudi_arabia" = "Saudi Arabia",
      "South_korea" = "South Korea",
      "Sri_lanka" = "Sri Lanka"
    )
    
    
    efficacy <- df_dumbbell %>%
      filter(use_type == "efficacy")
    
    
    likelihood <- df_dumbbell %>%
      filter(use_type == "likelihood")
    
    
    
    stats_efficacy <- df_senses %>%
      summarise_(mean_sense_rating = interp( ~ mean(v_3), v_3 = as.name(sense_efficacy)),
                 use_type = "efficacy")
    
    stats_likelihood <- df_senses %>%
      summarise_(mean_sense_rating = interp( ~ mean(v_4), v_4 = as.name(sense_likelihood)),
                 use_type = "likelihood")
    
    stats <- bind_rows(stats_efficacy, stats_likelihood)
    
    x_min <- min(df_dumbbell$sense_rating, na.rm = T) - .1
    x_max <- max(df_dumbbell$sense_rating, na.rm = T) + .1  
    
    diff <- df_dumbbell %>%
      filter(use_type == "likelihood") %>%
      mutate(x_pos = x_max + .1) %>%
      mutate(across(2, round, 2))
    
    
    ggplot(df_dumbbell) +
      
      geom_vline(
        xintercept = stats_efficacy$mean_sense_rating,
        linetype = "solid",
        size = 1,
        alpha = .8,
        color = "#1b9e77"
      ) +
      
      geom_vline(
        xintercept = stats_likelihood$mean_sense_rating,
        color = "#d95f02",
        linetype = "solid",
        size = 1,
        alpha = .8
      ) +
      
      #add point range
      geom_segment(
        data = efficacy,
        aes(
          x = sense_rating,
          y = country,
          yend = likelihood$country,
          xend = likelihood$sense_rating
        ),
        color = "#63666A",
        size = 3,
        alpha = .2
      ) +
      #add points
      geom_point(
        aes(
          x = sense_rating,
          y = country,
          color = use_type
        ),
        size = 2.75,
        show.legend = T
      ) +
      
      #color points
      scale_color_manual(values = c("#1b9e77", "#d95f02")) +
      
      coord_cartesian(xlim = c(x_min, x_max)) + 
      
      scale_x_continuous(breaks = seq(from = floor(x_min), to = ceiling(x_max), by = 0.5)) + 
      
      facet_grid(country ~ ., scales = "free", switch = "y") +
      
      ggtitle(sense) +
      labs(colour = "Rating Type") +
      
      
      theme_minimal() +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_line(color = "#4a4e4d"),
        text = element_text(color = "#4a4e4d"),
        strip.text.y.left  = element_text(angle = 0),
        panel.background = element_rect(fill = "white", color = "white"),
        strip.background = element_rect(fill = "white", color = "white"),
        strip.text = element_text(color = "#4a4e4d"),
        plot.background = element_rect(fill = "white", color = "white"),
        panel.spacing = unit(0, "lines"),
        plot.margin = margin(0, 0, 0, 0, "cm")
      ) + 
      geom_vline(xintercept = x_max, color = "grey", size = 0.5) + 
      geom_vline(xintercept = x_min, color = "grey", size = 0.5)
    
    
  }

dumbbell_function_no_axis <-
  function(sense_efficacy,
           sense_likelihood) {
    sense <- gsub('sense_', '', sense_efficacy)
    sense <- gsub('_efficacy', '', sense)
    
    df_dumbbell <- df_senses %>%
      group_by(country) %>%
      summarise_(
        mean_efficacy = interp( ~ mean(v_1), v_1 = as.name(sense_efficacy)),
        mean_likelihood = interp( ~ mean(v_2), v_2 = as.name(sense_likelihood))
      ) %>%
      mutate(difference = mean_efficacy - mean_likelihood) %>%
      pivot_longer(
        matches("mean"),
        names_prefix = "mean_",
        names_to = "use_type",
        values_to = "sense_rating"
      )
    
    df_dumbbell$country <- str_to_title(df_dumbbell$country)
    
    df_dumbbell$country <- recode(
      df_dumbbell$country,
      "Us" = "USA",
      "Czech_republic" = "Czech Republic",
      "Saudi_arabia" = "Saudi Arabia",
      "South_korea" = "South Korea",
      "Sri_lanka" = "Sri Lanka"
    )
    
    
    efficacy <- df_dumbbell %>%
      filter(use_type == "efficacy")
    
    
    likelihood <- df_dumbbell %>%
      filter(use_type == "likelihood")
    
    
    
    stats_efficacy <- df_senses %>%
      summarise_(mean_sense_rating = interp( ~ mean(v_3), v_3 = as.name(sense_efficacy)),
                 use_type = "efficacy")
    
    stats_likelihood <- df_senses %>%
      summarise_(mean_sense_rating = interp( ~ mean(v_4), v_4 = as.name(sense_likelihood)),
                 use_type = "likelihood")
    
    stats <- bind_rows(stats_efficacy, stats_likelihood)
    
    x_min <- min(df_dumbbell$sense_rating, na.rm = T) - .1
    x_max <- max(df_dumbbell$sense_rating, na.rm = T) + .1  
    
    diff <- df_dumbbell %>%
      filter(use_type == "likelihood") %>%
      mutate(x_pos = x_max + .1) %>%
      mutate(across(2, round, 2))
    
    
    ggplot(df_dumbbell) +
      
      geom_vline(
        xintercept = stats_efficacy$mean_sense_rating,
        linetype = "solid",
        size = 1,
        alpha = .8,
        color = "#1b9e77"
      ) +
      
      geom_vline(
        xintercept = stats_likelihood$mean_sense_rating,
        color = "#d95f02",
        linetype = "solid",
        size = 1,
        alpha = .8
      ) +
      
      #add point range
      geom_segment(
        data = efficacy,
        aes(
          x = sense_rating,
          y = country,
          yend = likelihood$country,
          xend = likelihood$sense_rating
        ),
        color = "#63666A",
        size = 3,
        alpha = .2
      ) +
      #add points
      geom_point(
        aes(
          x = sense_rating,
          y = country,
          color = use_type
        ),
        size = 2.75,
        show.legend = T
      ) +
      
      #color points
      scale_color_manual(values = c("#1b9e77", "#d95f02")) +
      
      coord_cartesian(xlim = c(x_min, x_max)) + 
      
      scale_x_continuous(breaks = seq(from = floor(x_min), to = ceiling(x_max), by = 0.5)) +
      
      facet_grid(country ~ ., scales = "free", switch = "y") +
      
      ggtitle(sense) +
      labs(colour = "Rating Type") +
      
      
      theme_minimal() +
      theme(
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        strip.text.y = element_blank(),
        strip.text.y.left = element_blank(),
        axis.ticks.x = element_line(color = "#4a4e4d"),
        text = element_text(color = "#4a4e4d"),
        panel.background = element_rect(fill = "white", color = "white"),
        strip.background = element_rect(fill = "white", color = "white"),
        strip.text = element_text(color = "#4a4e4d"),
        plot.background = element_rect(fill = "white", color = "white"),
        panel.spacing = unit(0, "lines"),
        plot.margin = margin(0, 0, 0, 0, "cm")
      ) + 
      geom_vline(xintercept = x_max, color = "grey", size = 0.5)
    
  }


db_sight <- dumbbell_function_with_axis("sense_sight_efficacy", "sense_sight_likelihood") + 
  ggtitle("Sight Ratings")

db_sound <- dumbbell_function_no_axis("sense_sound_efficacy", "sense_sound_likelihood") + 
  ggtitle("Sound Ratings")

db_touch <- dumbbell_function_no_axis("sense_touch_efficacy", "sense_touch_likelihood") + 
  ggtitle("Touch Ratings")

db_smell <- dumbbell_function_no_axis("sense_smell_efficacy", "sense_smell_likelihood") + 
  ggtitle("Smell Ratings")

db_taste <- dumbbell_function_no_axis("sense_taste_efficacy", "sense_taste_likelihood") + 
  ggtitle("Taste Ratings")

########## Facet plots together

combined_db <- ggarrange(
  db_sight,
  db_sound,
  db_touch,
  db_smell,
  db_taste,
  common.legend = T,
  legend = "bottom",
  nrow = 1,
  widths = c(1.25, 1, 1, 1, 1)
) 

combined_db <- annotate_figure(combined_db,
                               bottom = text_grob("Mean Sense Rating", size = 16, hjust = .5))

ggsave("figure_5.png", dpi = 3000, width = 9, height = 6.5)

###################### Mean ratings heat map ###############

full_sample_means <- df_senses_country_long %>%
  group_by(sense_type, use_type) %>%
  summarize(mean_sense_rating = mean(mean_sense_rating, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(country = "z_all_countries")

df_heatmap <- df_senses_country_long %>%
  select(c("sense_type", "use_type", "country", "mean_sense_rating"))

df_heatmap <- bind_rows(full_sample_means, df_heatmap) 

df_heatmap <- df_heatmap %>%
  mutate(country = fct_rev(country))

mean_difference_df <- df_heatmap %>%
  spread(key = use_type, value = mean_sense_rating) %>%
  mutate(mean_diff = efficacy - likelihood) %>%
  select(country, sense_type, mean_diff) %>%
  mutate(type = "Efficacy-Likelihood Comparison")


means_plot <- ggplot(df_heatmap,
                     aes(x = sense_type, y = country, fill = mean_sense_rating)) +
  geom_tile(color = "white") +
  geom_tile(
    data = df_heatmap %>% filter(country == "z_all_countries"),
    color = "black",
    size = 1
  ) +
  scale_fill_viridis(name = "Mean Rating", option = "viridis", breaks = breaks_pretty(n = 7)) +
  scale_y_discrete(labels = senses_country_global_vector_rev) +
  facet_wrap( ~ use_type, scales = "free_x", labeller = as_labeller(
    c(
      "efficacy" = "Efficacy Ratings",
      "likelihood" = "Likelihood Ratings"
    )
  )) +
  theme_minimal() +
  labs(x = "Sense Type",
       y = "Country") +
  theme(
    axis.text.y = element_text(
      color = ifelse(
        levels(df_heatmap$country) == "z_all_countries",
        "red",
        "black"
      ),
      size = 11
    ),
    legend.position = "bottom",
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 14),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    axis.text.x = element_text(size = 14),
    strip.text.x = element_text(size = 14),
    panel.grid.major.y = element_blank(), 
    panel.border = element_rect(color = NA, fill = NA),
    plot.margin = margin(r = 0)
    ) +
  guides(fill = guide_colorbar(barwidth = 15, barheight = 1))



mean_difference_plot <- ggplot(mean_difference_df, aes(x = sense_type, y = country, fill = mean_diff)) +
  geom_tile(color = "white") +
  geom_tile(data = mean_difference_df %>% filter(country == "z_all_countries"), color = "black", size = 1) +
  scale_fill_viridis(name = "Mean Difference", option = "plasma", breaks = breaks_pretty(n = 7)) +
  scale_y_discrete(labels = senses_country_global_vector_rev) +
  theme_minimal() +
  facet_grid(
    ~ type,
    scales = "free"
  ) + 
  labs(x = "Sense Type", y = "Country") +
  theme(
    legend.position = "bottom",
    axis.title.x = element_blank(),
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 14),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_blank(),
    strip.text.x = element_text(size = 14),
    axis.title.y = element_blank(),
    panel.grid.major.y = element_blank(), 
    axis.ticks.y = element_blank(),
    panel.border = element_rect(color = NA, fill = NA),
    plot.margin = margin(l = 0)
    ) +
  guides(fill = guide_colorbar(barwidth = 15, barheight = 1))


grid.arrange(means_plot, mean_difference_plot, nrow = 1, widths = c(2.5,1))
