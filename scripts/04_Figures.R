# Yankee Fork restoration effectiveness: manuscript figures
# Run 01_BACI_mBACI.R before this script.

library(tidyverse)
library(here)
library(ggh4x) # Independent panel scales with shared row/column strips

# 1. Import data and model results -----------------------------------------

read_data <- function(folder, file) {
  read_csv(
    here(folder, file),
    col_types = cols(
      Treatment_Site = col_character(),
      .default = col_guess()
    ),
    show_col_types = FALSE
  )
}

# Site_abb must remain character even when all identifiers are numeric.

read_capacity <- function(file) {
  read_csv(
    here('data', file),
    col_types = cols(
      Treatment_Site = col_character(),
      Site_abb = col_character()
    ),
    show_col_types = FALSE
  )
}

site_order <- c('1196', '595', '851', '1709', '2166')

# Manuscript site abbreviations.

site_abbreviations <- c(
  '1196' = 'LB',
  '595'  = 'MB',
  '851'  = 'UB',
  '1709' = 'WF',
  '2166' = 'UP',
  '1503' = 'YFC1',
  '725'  = 'YFC2',
  '213'  = 'YFC3',
  '777'  = 'YFC4'
)

life_order <- c('Juvenile Summer', 'Juvenile Winter', 'Redds')
life_labels <- c('Summer rearing', 'Winter rearing', 'Spawning')

format_data <- function(d) {
  d %>%
    mutate(
      Treatment_Site = factor(Treatment_Site, levels = site_order),
      species = factor(species, levels = c('Chinook', 'Steelhead')),
      lifestage = factor(
        lifestage,
        levels = life_order,
        labels = life_labels
      )
    )
}

capacity <- bind_rows(
  read_capacity('Capacity_BACI.csv'),
  read_capacity('Capacity_mBACI.csv')
) %>%
  format_data()

results <- bind_rows(
  read_data('outputs/tables', 'BACI_results.csv') %>%
    mutate(Model = 'BACI'),
  read_data('outputs/tables', 'mBACI_results.csv') %>%
    mutate(Model = 'mBACI')
) %>%
  format_data()

stopifnot(
  nrow(results) == 30,
  !anyNA(results$Treatment_Site),
  !anyNA(results$lifestage),
  !anyNA(results$species),
  !anyDuplicated(results[c('Treatment_Site', 'species', 'lifestage')])
)


# 2. Shared style ---------------------------------------------

fig_dir <- here('outputs', 'figures')

dir.create(
  fig_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

col_species <- c(
  Chinook = '#0072B2',
  Steelhead = '#D55E00'
)

theme_journal <- theme_classic(
  base_size = 10,
  base_family = 'sans'
) +
  theme(
    axis.text = element_text(size = 9, colour = 'black'),
    axis.title = element_text(size = 10),
    strip.background = element_blank(),
    strip.text = element_text(size = 10),
    legend.position = 'bottom',
    legend.title = element_blank(),
    legend.margin = margin(0, 0, 0, 0),
    legend.box.spacing = grid::unit(1, 'mm'),
    panel.spacing = grid::unit(5, 'mm'),
    plot.tag = element_text(size = 11),
    plot.margin = margin(5, 6, 5, 5)
  )

save_figure <- function(p, name, width = 7.25, height = 5) {
  
  if (grepl('^figS[0-9]+$', name)) {
    fig_dir <- file.path(fig_dir, 'supplemental')
    dir.create(
      fig_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
  
  ggsave(
    file.path(fig_dir, paste0(name, '.pdf')),
    p,
    device = grDevices::cairo_pdf,
    width = width,
    height = height,
    units = 'in',
    bg = 'white'
  )
  
  ggsave(
    file.path(fig_dir, paste0(name, '.tiff')),
    p,
    device = 'tiff',
    width = width,
    height = height,
    units = 'in',
    dpi = 600,
    compression = 'lzw',
    bg = 'white'
  )
}


# 3. Figure 2: restoration effects ----------------------------------------

results <- results %>%
  mutate(
    significant = P_value < 0.05,
    site_label = factor(
      Treatment_Site,
      levels = rev(site_order)
    ),
    panel = factor(
      lifestage,
      levels = life_labels,
      labels = c(
        'Summer rearing (fish/m)',
        'Winter rearing (fish/m)',
        'Spawning (redds/km)'
      )
    ),
    y = as.numeric(site_label) +
      if_else(species == 'Chinook', 0.15, -0.15)
  )

anchors <- results %>%
  filter(metric == 'per_m') %>%
  summarise(
    lo = min(lower_CL, 0),
    hi = max(upper_CL, 0)
  ) %>%
  crossing(panel = levels(results$panel)[1:2]) %>%
  pivot_longer(c(lo, hi), values_to = 'x') %>%
  mutate(
    panel = factor(panel, levels = levels(results$panel)),
    y = 3
  )

fig2_tags <- tibble(
  panel = factor(
    levels(results$panel),
    levels = levels(results$panel)
  ),
  tag = LETTERS[1:3]
)

fig2 <- ggplot(results, aes(T_effect, y, colour = species)) +
  
  geom_blank(
    data = anchors,
    aes(x, y),
    inherit.aes = FALSE
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = 'dashed',
    linewidth = 0.35,
    colour = 'grey50'
  ) +
  
  geom_segment(
    aes(
      x = lower_CL,
      xend = upper_CL,
      yend = y
    ),
    linewidth = 0.45
  ) +
  
  geom_point(
    aes(
      shape = species,
      fill = if_else(
        significant,
        as.character(species),
        'Not significant'
      )
    ),
    size = 2.2,
    stroke = 0.65
  ) +
  
  geom_text(
    data = fig2_tags,
    aes(x = -Inf, y = Inf, label = tag),
    inherit.aes = FALSE,
    hjust = -0.35,
    vjust = 1.2,
    size = 3.2,
    fontface = 'bold'
  ) +
  
  facet_wrap(
    ~ panel,
    nrow = 1,
    scales = 'free_x'
  ) +
  
  scale_y_continuous(
    breaks = 1:5,
    labels = unname(
      site_abbreviations[levels(results$site_label)]
    ),
    limits = c(0.6, 5.65)
  ) +
  
  scale_x_continuous(
    breaks = function(limits) {
      step <- if (diff(limits) > 7) 2 else 1
      
      seq(
        ceiling(limits[1] / step) * step,
        floor(limits[2] / step) * step,
        by = step
      )
    }
  ) +
  
  scale_colour_manual(values = col_species) +
  
  scale_shape_manual(
    values = c(Chinook = 21, Steelhead = 24)
  ) +
  
  scale_fill_manual(
    values = c(col_species, 'Not significant' = 'white'),
    guide = 'none'
  ) +
  
  guides(
    colour = guide_legend(
      override.aes = list(fill = unname(col_species))
    )
  ) +
  
  labs(
    x = 'Estimated restoration effect',
    y = 'Treatment site'
  ) +
  
  theme_journal +
  
  theme(
    strip.text = element_text(size = 10, face = 'bold')
  )

save_figure(fig2, 'fig2', height = 3.8)


# 4. Supplementary figures S1-S5: capacity through time -------------------

capacity <- capacity %>%
  mutate(
    treat_control = factor(
      treat_control,
      levels = c('Control', 'Treatment')
    ),
    stage_label = factor(
      lifestage,
      levels = life_labels,
      labels = c(
        'Summer rearing\n(fish/m)',
        'Winter rearing\n(fish/m)',
        'Spawning\n(redds/km)'
      )
    )
  )

plot_time <- function(site, number) {
  
  d <- capacity %>%
    filter(
      Treatment_Site == site,
      !is.na(value)
    )
  
  stopifnot(
    nrow(d) > 0,
    n_distinct(d$First_Post_Year) == 1,
    all(d$value >= 0)
  )
  
  anchors <- d %>%
    group_by(stage_label) %>%
    summarise(
      top = max(value),
      Year = min(Year),
      .groups = 'drop'
    ) %>%
    crossing(
      species = factor(
        c('Chinook', 'Steelhead'),
        levels = c('Chinook', 'Steelhead')
      )
    ) %>%
    pivot_longer(top, values_to = 'value') %>%
    select(-name)
  
  anchors <- bind_rows(
    anchors,
    mutate(anchors, value = 0)
  )
  
  tags <- d %>%
    distinct(species, stage_label) %>%
    arrange(species, stage_label) %>%
    mutate(tag = LETTERS[row_number()])
  
  p <- ggplot(
    d,
    aes(
      Year,
      value,
      group = Site_abb,
      colour = treat_control,
      shape = treat_control,
      linetype = treat_control
    )
  ) +
    
    geom_blank(
      data = anchors,
      aes(Year, value),
      inherit.aes = FALSE
    ) +
    
    geom_vline(
      xintercept = unique(d$First_Post_Year) - 0.5,
      linetype = 'dotted',
      colour = 'black',
      linewidth = 0.45
    ) +
    
    geom_line(linewidth = 0.45) +
    
    geom_point(size = 1.4) +
    
    geom_text(
      data = tags,
      aes(x = -Inf, y = Inf, label = tag),
      inherit.aes = FALSE,
      hjust = -0.35,
      vjust = 1.2,
      size = 3.2,
      fontface = 'bold'
    ) +
    
    ggh4x::facet_grid2(
      rows = vars(species),
      cols = vars(stage_label),
      scales = 'free_y',
      independent = 'y',
      axes = 'all',
      remove_labels = 'none',
      switch = 'y'
    ) +
    
    scale_colour_manual(
      values = c(
        Control = 'grey40',
        Treatment = '#0072B2'
      )
    ) +
    
    scale_shape_manual(
      values = c(Control = 1, Treatment = 16)
    ) +
    
    scale_linetype_manual(
      values = c(
        Control = 'dashed',
        Treatment = 'solid'
      )
    ) +
    
    scale_x_continuous(
      breaks = seq(
        min(d$Year),
        max(d$Year),
        by = 3
      )
    ) +
    
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    
    labs(
      title = unname(site_abbreviations[site]),
      x = 'Year',
      y = 'Modeled habitat capacity'
    ) +
    
    theme_journal +
    
    theme(
      plot.title = element_text(
        size = 11,
        face = 'bold',
        hjust = 0,
        margin = margin(b = 4)
      ),
      plot.title.position = 'plot',
      panel.spacing = grid::unit(3, 'mm'),
      strip.placement = 'outside',
      strip.text.x = element_text(size = 10),
      strip.text.y.left = element_text(
        size = 10,
        angle = 90
      ),
      strip.switch.pad.grid = grid::unit(1, 'mm')
    )
  
  save_figure(
    p,
    paste0('figS', number),
    height = 5.2
  )
  
  p
}

figS1 <- plot_time('1196', 1)
figS2 <- plot_time('595', 2)
figS3 <- plot_time('851', 3)
figS4 <- plot_time('1709', 4)
figS5 <- plot_time('2166', 5)


# 5. Manuscript results table ----------------------------------------------

write_csv(
  results %>%
    select(
      Project,
      Treatment_Site,
      Model,
      species,
      lifestage,
      metric,
      n,
      T_effect,
      SE,
      lower_CL,
      upper_CL,
      P_value
    ),
  here(
    'outputs',
    'tables',
    'manuscript_restoration_effects.csv'
  )
)

# Table S1: descriptive habitat capacity statistics ------------------------

capacity_summary <- capacity %>%
  select(Site_abb, Year, species, lifestage, metric, value) %>%
  filter(!is.na(value)) %>%
  distinct()

stopifnot(
  !anyDuplicated(
    capacity_summary[c("Site_abb", "Year", "species", "lifestage")]
  ),
  nrow(capacity_summary) == 360
)

table_S1 <- capacity_summary %>%
  group_by(species, lifestage, metric) %>%
  summarise(
    n = n(),
    Median = median(value),
    Q25 = quantile(value, 0.25),
    Q75 = quantile(value, 0.75),
    Min = min(value),
    Max = max(value),
    .groups = "drop"
  ) %>%
  arrange(species, lifestage)

write_csv(
  table_S1,
  here("outputs", "tables", "Table_S1.csv")
)

print(table_S1)


# 6. Figure 3: physical habitat responses ---------------------------------
# Descriptive changes in mean habitat conditions at treatment sites.
# Change = post-restoration mean - pre-restoration mean.
# Each habitat survey is represented once, regardless of species/life stage.
# Color intensity is scaled independently within each habitat metric.

habitat_info <- tribble(
  ~Variable,          ~Category,                   ~Label,                                     ~Digits,
  "Sin",              "Channel morphology",        "Sinuosity",                                2,
  "WetBraid",         "Channel morphology",        "Wetted braidedness",                       2,
  
  "CU_Freq",          "Channel unit composition",  "Channel unit frequency (units/100 m)",    2,
  "FstNT_Freq",       "Channel unit composition",  "Fast-water non-turbulent (units/100 m)",  2,
  "FstTurb_Freq",     "Channel unit composition",  "Fast-water turbulent (units/100 m)",      2,
  
  "DpthThlwg_Avg",    "Depth",                     "Mean thalweg depth (m)",                   2,
  "PoolResidDpth",    "Depth",                     "Residual pool depth (m)",                  2,
  
  "FishCovSome",      "Fish cover and large wood", "Total fish cover (%)",                     1,
  "FishCovLW",        "Fish cover and large wood", "Large wood cover (%)",                     1,
  "LWFreq_Wet",       "Fish cover and large wood", "Large wood frequency (pieces/100 m)",      1,
  
  "SubEstBldr",       "Substrate composition",     "Boulder (%)",                              1,
  "SubEstCandBldr",   "Substrate composition",     "Cobble and boulder (%)",                   1,
  "SubEstCbl",        "Substrate composition",     "Cobble (%)",                               1,
  "SubEstGrvl",       "Substrate composition",     "Gravel (%)",                               1,
  "SubEstSandFines",  "Substrate composition",     "Sand and fines (%)",                       1
)

habitat_data <- capacity %>%
  filter(treat_control == "Treatment") %>%
  select(
    Project,
    Treatment_Site,
    Site_abb,
    Year,
    pre_post,
    all_of(habitat_info$Variable)
  ) %>%
  distinct()

# Confirm that each treatment site-year occurs only once.

stopifnot(
  !anyDuplicated(habitat_data[c("Treatment_Site", "Year")])
)

# Calculate mean pre- and post-restoration habitat conditions.

habitat_changes <- habitat_data %>%
  pivot_longer(
    cols = all_of(habitat_info$Variable),
    names_to = "Variable",
    values_to = "Habitat_Value"
  ) %>%
  mutate(
    Period = recode(
      as.character(pre_post),
      "pre-restoration" = "Pre",
      "post-restoration" = "Post"
    )
  ) %>%
  group_by(
    Project,
    Treatment_Site,
    Variable,
    Period
  ) %>%
  summarise(
    Mean = if (all(is.na(Habitat_Value))) {
      NA_real_
    } else {
      mean(Habitat_Value, na.rm = TRUE)
    },
    N = sum(!is.na(Habitat_Value)),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Period,
    values_from = c(Mean, N)
  ) %>%
  mutate(
    Change = Mean_Post - Mean_Pre
  ) %>%
  left_join(
    habitat_info,
    by = "Variable"
  )

habitat_changes %>%
  arrange(
    match(
      as.character(Treatment_Site),
      as.character(site_order)
    ),
    match(Variable, habitat_info$Variable)
  ) %>%
  select(
    Project,
    Treatment_Site,
    Category,
    Variable,
    Label,
    N_Pre,
    N_Post,
    Mean_Pre,
    Mean_Post,
    Change
  ) %>%
  write_csv(
    here("outputs", "tables", "habitat_changes.csv")
  )

format_change <- function(x, digits) {
  
  if (is.na(x)) return("NA")
  
  if (x == 0) {
    return(sprintf("%.*f", digits, 0))
  }
  
  while (round(x, digits) == 0 && digits < 5) {
    digits <- digits + 1
  }
  
  if (round(x, digits) == 0) {
    return(sprintf("%+.1e", x))
  }
  
  sprintf("%+.*f", digits, x)
}

habitat_plot <- habitat_changes %>%
  group_by(Variable) %>%
  mutate(
    Max_Change = max(
      c(0, abs(Change)),
      na.rm = TRUE
    ),
    Scaled_Change = case_when(
      is.na(Change) ~ NA_real_,
      Max_Change == 0 ~ 0,
      TRUE ~ Change / Max_Change
    )
  ) %>%
  ungroup() %>%
  mutate(
    Treatment_Site = as.character(Treatment_Site),
    Cell_Label = map2_chr(
      Change,
      Digits,
      format_change
    )
  )

col_decrease <- "#C58A60"
col_neutral  <- "#F2F2F2"
col_increase <- "#69A5AA"
col_missing  <- "#D9D9D9"

habitat_rows <- map_dfr(
  unique(habitat_info$Category),
  function(category) {
    
    bind_rows(
      tibble(
        Category = category,
        Variable = NA_character_,
        Label = category,
        Heading = TRUE
      ),
      
      habitat_info %>%
        filter(Category == category) %>%
        select(Category, Variable, Label) %>%
        mutate(Heading = FALSE)
    )
  }
) %>%
  mutate(
    Row_Height = if_else(Heading, 0.65, 1),
    Row = -(cumsum(Row_Height) - Row_Height / 2)
  )

cell_width <- 0.65

site_positions <- tibble(
  Treatment_Site = as.character(site_order),
  Site_Label = unname(site_abbreviations[site_order]),
  Column = seq_along(site_order) * cell_width
)

habitat_plot <- habitat_plot %>%
  left_join(
    habitat_rows %>%
      filter(!Heading) %>%
      select(Variable, Row),
    by = "Variable"
  ) %>%
  left_join(
    site_positions,
    by = "Treatment_Site"
  )

metric_labels <- habitat_rows %>%
  filter(!Heading)

category_labels <- habitat_rows %>%
  filter(Heading)

panel_left <- cell_width / 2

panel_right <- max(site_positions$Column) +
  cell_width / 2

panel_center <- mean(c(panel_left, panel_right))

label_right <- panel_left - 0.10
label_left  <- -2.55

first_metric <- max(metric_labels$Row)
last_metric  <- min(metric_labels$Row)

site_positions <- site_positions %>%
  mutate(
    Label_Row = first_metric + 0.78
  )

legend_width  <- (panel_right - panel_left) * 0.76
legend_height <- 0.32

legend_left  <- panel_center - legend_width / 2
legend_right <- panel_center + legend_width / 2

legend_row <- last_metric - 1.05

legend_data <- tibble(
  Scaled_Change = seq(
    -1,
    1,
    length.out = 300
  ),
  Column = seq(
    legend_left + legend_width / 600,
    legend_right - legend_width / 600,
    length.out = 300
  ),
  Row = legend_row
)

legend_labels <- tibble(
  Column = c(
    legend_left,
    panel_center,
    legend_right
  ),
  Row = legend_row - 0.55,
  Label = c(
    "Decrease",
    "No change",
    "Increase"
  )
)

x_limits <- c(
  label_left,
  panel_right + 0.05
)

y_limits <- c(
  legend_row - 0.85,
  first_metric + 1.75
)

fig3 <- ggplot() +
  
  geom_tile(
    data = habitat_plot,
    aes(
      x = Column,
      y = Row,
      fill = Scaled_Change
    ),
    colour = "white",
    linewidth = 0.55,
    width = cell_width * 0.98,
    height = 0.98
  ) +
  
  geom_text(
    data = habitat_plot,
    aes(
      x = Column,
      y = Row,
      label = Cell_Label
    ),
    size = 3,
    family = "sans",
    colour = "black"
  ) +
  
  geom_text(
    data = metric_labels,
    aes(
      y = Row,
      label = Label
    ),
    x = label_right,
    hjust = 1,
    size = 3,
    family = "sans",
    colour = "black"
  ) +
  
  geom_text(
    data = category_labels,
    aes(
      y = Row,
      label = Label
    ),
    x = label_right,
    hjust = 1,
    size = 3.2,
    fontface = "bold",
    family = "sans",
    colour = "black"
  ) +
  
  geom_text(
    data = site_positions,
    aes(
      x = Column,
      y = Label_Row,
      label = Site_Label
    ),
    size = 3.3,
    family = "sans",
    colour = "black"
  ) +
  
  annotate(
    "text",
    x = panel_center,
    y = first_metric + 1.35,
    label = "Treatment site",
    size = 3.3,
    family = "sans",
    colour = "black"
  ) +
  
  geom_tile(
    data = legend_data,
    aes(
      x = Column,
      y = Row,
      fill = Scaled_Change
    ),
    width = legend_width / 300 * 1.01,
    height = legend_height,
    colour = NA
  ) +
  
  geom_text(
    data = legend_labels,
    aes(
      x = Column,
      y = Row,
      label = Label
    ),
    size = 3,
    family = "sans",
    colour = "black"
  ) +
  
  scale_fill_gradient2(
    low = col_decrease,
    mid = col_neutral,
    high = col_increase,
    midpoint = 0,
    limits = c(-1, 1),
    na.value = col_missing,
    guide = "none"
  ) +
  
  scale_x_continuous(
    breaks = NULL,
    limits = x_limits,
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    breaks = NULL,
    limits = y_limits,
    expand = expansion(mult = 0)
  ) +
  
  labs(
    x = NULL,
    y = NULL,
    fill = NULL
  ) +
  
  coord_cartesian(clip = "off") +
  
  theme_journal +
  
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    
    panel.grid = element_blank(),
    panel.background = element_blank(),
    panel.border = element_blank(),
    
    legend.position = "none",
    
    plot.margin = margin(5, 5, 5, 5)
  )

fig3

save_figure(
  fig3,
  "fig3",
  width = 5.25,
  height = 5.75
)