# Yankee Fork restoration effectiveness: model diagnostics
library(tidyverse)
library(here)
library(lme4)

# 1. Import data -----------------------------------------------------------
read_capacity <- function(file) {
  read_csv(here('data', file), col_types = cols(
    Site_abb = col_character(), Treatment_Site = col_character()
  ), show_col_types = FALSE) %>%
    filter(!is.na(value)) %>%
    mutate(treat_control = factor(treat_control, levels = c('Control', 'Treatment')),
           pre_post = factor(pre_post, levels = c('pre-restoration', 'post-restoration')))
}

capacity <- bind_rows(
  read_capacity('Capacity_BACI.csv') %>% mutate(Model_Type = 'BACI'),
  read_capacity('Capacity_mBACI.csv') %>% mutate(Model_Type = 'mBACI')
)

figure_dir <- here('outputs', 'figures', 'diagnostics')
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

# 2. Model functions (same specifications as script 01) ---------------------
fit_model <- function(data, type) {
  if (type == 'BACI') {
    lm(value ~ treat_control * pre_post, data = data)
  } else {
    lmer(value ~ treat_control * pre_post + (1 | Site_abb) + (1 | Year),
         data = data, REML = TRUE)
  }
}

# 3. Fit models and collect residuals ---------------------------------------
models <- capacity %>%
  group_by(Model_Type, Project, Treatment_Site, species, lifestage, metric) %>%
  nest() %>% ungroup() %>%
  mutate(model = map2(data, Model_Type, fit_model),
         diagnostics = map2(data, model, function(d, m) {
           d %>% mutate(Fitted = as.numeric(fitted(m)),
                        Residual = as.numeric(residuals(m)))
         }))

residual_data <- models %>% select(-data, -model) %>% unnest(diagnostics)

# 4. Diagnostic plots: one PDF per treatment site --------------------------
# Conditional residuals for mBACI; ordinary residuals for BACI.
# Free scales accommodate different species and capacity units.
for (site in unique(residual_data$Treatment_Site)) {
  d <- residual_data %>% filter(Treatment_Site == site)
  facet <- facet_wrap(vars(species, lifestage), scales = 'free', ncol = 3)
  p1 <- ggplot(d, aes(Fitted, Residual, colour = treat_control)) +
    geom_hline(yintercept = 0, linetype = 2) + geom_point() + facet +
    labs(title = paste('Site', site, '- residuals vs fitted'), colour = NULL) + theme_bw()
  p2 <- ggplot(d, aes(sample = Residual)) + stat_qq() + stat_qq_line() + facet +
    labs(title = paste('Site', site, '- normal Q-Q plots'),
         x = 'Theoretical quantiles', y = 'Sample quantiles') + theme_bw()
  p3 <- ggplot(d, aes(Year, Residual, group = Site_abb, colour = treat_control)) +
    geom_hline(yintercept = 0, linetype = 2) + geom_line() + geom_point() + facet +
    labs(title = paste('Site', site, '- residuals through time'), colour = NULL) + theme_bw()
  pdf(file.path(figure_dir, paste0('Diagnostics_', site, '.pdf')), width = 11, height = 7)
  print(p1)
  print(p2)
  print(p3)
  dev.off()
}

