# Yankee Fork restoration effectiveness: mBACI sensitivity analysis
library(tidyverse)
library(here)
library(lme4)
library(emmeans)
library(pbkrtest)

# 1. Import analysis-ready data --------------------------------------------
Capacity_mBACI <- read_csv(here('data', 'Capacity_mBACI.csv'),
  col_types = cols(Site_abb = col_character(), Treatment_Site = col_character()),
  show_col_types = FALSE) %>%
  filter(!is.na(value)) %>%
  mutate(treat_control = factor(treat_control, levels = c('Control', 'Treatment')),
         pre_post = factor(pre_post, levels = c('pre-restoration', 'post-restoration')))

# 2. Summarize restoration effects -----------------------------------------
# Use the same difference-in-differences contrast as the primary analysis.
summarize_model <- function(model, data, structure) {
  mixed <- inherits(model, 'merMod')
  emm <- if (mixed) {
    emmeans(model, ~ treat_control * pre_post, lmer.df = 'kenward-roger')
  } else {
    emmeans(model, ~ treat_control * pre_post)
  }
  grid <- as.data.frame(emm)
  weights <- ifelse(grid$treat_control == 'Treatment', 1, -1) *
    ifelse(grid$pre_post == 'post-restoration', 1, -1)
  effect <- contrast(emm, method = list(BACI_Effect = weights), adjust = 'none')
  result <- as.data.frame(summary(effect, infer = c(TRUE, TRUE)))
  vc <- if (mixed) VarCorr(model) else list()
  tibble(Project = unique(data$Project), Treatment_Site = unique(data$Treatment_Site),
         species = unique(data$species), lifestage = unique(data$lifestage),
         metric = unique(data$metric), Random_Effects = structure,
         n = nobs(model), T_effect = result$estimate, SE = result$SE,
         df = result$df, t_value = result$t.ratio,
         lower_CL = result$lower.CL, upper_CL = result$upper.CL,
         P_value = result$p.value,
         Site_Variance = if ('Site_abb' %in% names(vc)) as.numeric(vc$Site_abb) else NA_real_,
         Year_Variance = if ('Year' %in% names(vc)) as.numeric(vc$Year) else NA_real_,
         Residual_Variance = sigma(model)^2,
         singular_fit = if (mixed) isSingular(model) else NA)
}

# 3. Site 1709: Chinook juvenile winter ------------------------------------
data_1709_winter <- Capacity_mBACI %>%
  filter(Treatment_Site == '1709', species == 'Chinook', lifestage == 'Juvenile Winter')

full_1709_winter <- lmer(value ~ treat_control * pre_post +
  (1 | Site_abb) + (1 | Year), data = data_1709_winter, REML = TRUE)
reduced_1709_winter <- lmer(value ~ treat_control * pre_post +
  (1 | Year), data = data_1709_winter, REML = TRUE)

sensitivity_1709_winter <- bind_rows(
  summarize_model(full_1709_winter, data_1709_winter, 'Site + Year'),
  summarize_model(reduced_1709_winter, data_1709_winter, 'Year only'))

# 4. Site 1709: Chinook spawning -------------------------------------------
data_1709_redds <- Capacity_mBACI %>%
  filter(Treatment_Site == '1709', species == 'Chinook', lifestage == 'Redds')

full_1709_redds <- lmer(value ~ treat_control * pre_post +
  (1 | Site_abb) + (1 | Year), data = data_1709_redds, REML = TRUE)
reduced_1709_redds <- lmer(value ~ treat_control * pre_post +
  (1 | Site_abb), data = data_1709_redds, REML = TRUE)
lm_1709_redds <- lm(value ~ treat_control * pre_post, data = data_1709_redds)

sensitivity_1709_redds <- bind_rows(
  summarize_model(full_1709_redds, data_1709_redds, 'Site + Year'),
  summarize_model(reduced_1709_redds, data_1709_redds, 'Site only'),
  summarize_model(lm_1709_redds, data_1709_redds, 'None (LM)'))

# 5. Site 2166: Chinook spawning -------------------------------------------
data_2166_redds <- Capacity_mBACI %>%
  filter(Treatment_Site == '2166', species == 'Chinook', lifestage == 'Redds')

full_2166_redds <- lmer(value ~ treat_control * pre_post +
  (1 | Site_abb) + (1 | Year), data = data_2166_redds, REML = TRUE)
reduced_2166_redds <- lmer(value ~ treat_control * pre_post +
  (1 | Site_abb), data = data_2166_redds, REML = TRUE)

sensitivity_2166_redds <- bind_rows(
  summarize_model(full_2166_redds, data_2166_redds, 'Site + Year'),
  summarize_model(reduced_2166_redds, data_2166_redds, 'Site only'))

# 6. Combine and export results --------------------------------------------
mBACI_sensitivity_results <- bind_rows(sensitivity_1709_winter,
  sensitivity_1709_redds, sensitivity_2166_redds)

output_dir <- here('outputs', 'tables')
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(mBACI_sensitivity_results,
          file.path(output_dir, 'mBACI_sensitivity_results.csv'))
print(mBACI_sensitivity_results, n = Inf, width = Inf)
