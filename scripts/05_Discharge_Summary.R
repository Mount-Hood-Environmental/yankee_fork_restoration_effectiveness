library(dataRetrieval)
library(dplyr)
library(lubridate)

survey_years <- c(2013:2020, 2022, 2024)

discharge <- readNWISdv(
  siteNumbers = "13296000",
  parameterCd = "00060",
  startDate = "2013-07-01",
  endDate = "2024-08-31"
)

aug_discharge <- discharge %>%
  filter(
    month(Date) == 8,
    year(Date) %in% survey_years
  ) %>%
  mutate(
    Year = year(Date),
    Q_m3s = X_00060_00003 * 0.028316846592
  ) %>%
  group_by(Year) %>%
  summarise(
    n_days = sum(!is.na(Q_m3s)),
    Mean_Q = mean(Q_m3s, na.rm = TRUE),
    Median_Q = median(Q_m3s, na.rm = TRUE),
    Min_Q = min(Q_m3s, na.rm = TRUE),
    Max_Q = max(Q_m3s, na.rm = TRUE),
    .groups = "drop"
  )

aug_discharge

# Summary across monitoring years

aug_discharge %>%
  filter(n_days == 31) %>%
  summarise(
    Min_Aug_Mean = min(Mean_Q),
    Median_Aug_Mean = median(Mean_Q),
    Max_Aug_Mean = max(Mean_Q),
    Lowest_Year = Year[which.min(Mean_Q)],
    Highest_Year = Year[which.max(Mean_Q)]
  )