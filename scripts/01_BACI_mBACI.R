# Yankee Fork restoration effectiveness: BACI and mBACI
library(tidyverse)
library(here)
library(lme4)
library(emmeans)
library(pbkrtest)

# 1. Import analysis-ready data --------------------------------------------
read_capacity <- function(file) {
  read_csv(here('data', file), col_types = cols(
    Site_abb = col_character(), Treatment_Site = col_character()
  ), show_col_types = FALSE) %>%
    filter(!is.na(value)) %>%
    mutate(treat_control = factor(treat_control, levels = c('Control', 'Treatment')),
           pre_post = factor(pre_post, levels = c('pre-restoration', 'post-restoration')))
}

Capacity_BACI <- read_capacity('Capacity_BACI.csv')
Capacity_mBACI <- read_capacity('Capacity_mBACI.csv')

# 2. Model functions -------------------------------------------------------
# Each function receives data for one species and life stage at one site.
fit_baci <- function(data) {
  additive <- lm(value ~ treat_control + pre_post, data = data)
  interaction <- lm(value ~ treat_control * pre_post, data = data)
  test <- anova(additive, interaction)
  term <- 'treat_controlTreatment:pre_postpost-restoration'
  ci <- confint(interaction, term)
  tibble(n = nobs(interaction),
         Res_Df = test$Res.Df[2], RSS = test$RSS[2],
         Sum_of_Sq = test$`Sum of Sq`[2], F_value = test$F[2],
         T_effect = unname(coef(interaction)[term]),
         SE = coef(summary(interaction))[term, 'Std. Error'],
         lower_CL = ci[1, 1], upper_CL = ci[1, 2],
         P_value = test$`Pr(>F)`[2])
}

fit_mbaci <- function(data) {
  model <- lmer(value ~ treat_control * pre_post +
                  (1 | Site_abb) + (1 | Year), data = data, REML = TRUE)
  emm <- emmeans(model, ~ treat_control * pre_post,
                 lmer.df = 'kenward-roger')
  # Treatment change minus control change; positive = increased capacity.
  # Construct weights from the actual marginal means grid.
  grid <- as.data.frame(emm)
  weights <- ifelse(grid$treat_control == 'Treatment', 1, -1) *
    ifelse(grid$pre_post == 'post-restoration', 1, -1)
  effect <- contrast(emm, method = list(BACI_Effect = weights), adjust = 'none')
  result <- as.data.frame(summary(effect, infer = c(TRUE, TRUE)))
  tibble(n = nobs(model), T_effect = result$estimate, SE = result$SE,
         df = result$df, t_value = result$t.ratio,
         lower_CL = result$lower.CL, upper_CL = result$upper.CL,
         P_value = result$p.value,
         Site_Variance = as.numeric(VarCorr(model)$Site_abb),
         Year_Variance = as.numeric(VarCorr(model)$Year),
         Residual_Variance = sigma(model)^2,
         singular_fit = isSingular(model),
         convergence_message = paste(model@optinfo$conv$lme4$messages, collapse = '; '),
         optimizer_code = model@optinfo$conv$opt)
}

# 3. BACI ------------------------------------------------------------------
# Site 1196
baci_1196 <- Capacity_BACI %>%
  filter(Treatment_Site == '1196') %>%
  group_by(Project, Treatment_Site, species, lifestage, metric) %>%
  group_modify(~ fit_baci(.x)) %>% ungroup()

# Site 595
baci_595 <- Capacity_BACI %>%
  filter(Treatment_Site == '595') %>%
  group_by(Project, Treatment_Site, species, lifestage, metric) %>%
  group_modify(~ fit_baci(.x)) %>% ungroup()

# Site 851
baci_851 <- Capacity_BACI %>%
  filter(Treatment_Site == '851') %>%
  group_by(Project, Treatment_Site, species, lifestage, metric) %>%
  group_modify(~ fit_baci(.x)) %>% ungroup()

# 4. mBACI -----------------------------------------------------------------
# Site 1709
mbaci_1709 <- Capacity_mBACI %>%
  filter(Treatment_Site == '1709') %>%
  group_by(Project, Treatment_Site, species, lifestage, metric) %>%
  group_modify(~ fit_mbaci(.x)) %>% ungroup()

# Site 2166
mbaci_2166 <- Capacity_mBACI %>%
  filter(Treatment_Site == '2166') %>%
  group_by(Project, Treatment_Site, species, lifestage, metric) %>%
  group_modify(~ fit_mbaci(.x)) %>% ungroup()

# 5. Combine and export results --------------------------------------------
BACI_results <- bind_rows(baci_1196, baci_595, baci_851)
mBACI_results <- bind_rows(mbaci_1709, mbaci_2166)

output_dir <- here('outputs', 'tables')
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(BACI_results, file.path(output_dir, 'BACI_results.csv'))
write_csv(mBACI_results, file.path(output_dir, 'mBACI_results.csv'))

# Review results
print(BACI_results, n = Inf)
print(mBACI_results, n = Inf)
