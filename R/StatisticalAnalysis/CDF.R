# Library
{
  library(dplyr)
  library(ggplot2)
  library(tidyr)
  library(plotly)      # Interactive / 3D plots
  library(ggeffects)   # Model predictions
  library(purrr)       # Functional programming / model iteration
  library(broom)       # Tidy model outputs
  library(openair)     # Pollution roses / wind analyses
}

# Read data ---------------------------------------------------------------
dataset <- read.csv("Data/FinalDataset/DatasetV03.csv")


# CDF source-wind indicator -----------------------------------------------

dataset <- dataset %>%
  mutate(
    CDFWind = case_when(
      is.na(wind_direction) ~ NA_character_,
      
      wind_direction >= 335 |
        wind_direction <= 25 ~ "CDF",
      
      TRUE ~ "Other"
    ),
    
    CDFWind = factor(
      CDFWind,
      levels = c("Other", "CDF")
    )
  )

# PCB concentrations during Idle -----------------------------------------

cdf_idle <- dataset %>%
  filter(activity == "Idle") %>%
  select(
    date,
    CDFWind,
    wind_direction,
    wind_speed,
    air_temp,
    
    matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    )
  ) %>%
  pivot_longer(
    cols = matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    ),
    names_to = c("PCB", "location"),
    names_pattern = "^(PCB(?:8|15|18\\.30|20\\.28|31))_(South|HS)$",
    values_to = "concentration"
  ) %>%
  mutate(
    PCB = factor(
      PCB,
      levels = c(
        "PCB8",
        "PCB15",
        "PCB18.30",
        "PCB20.28",
        "PCB31"
      )
    ),
    
    location = factor(
      location,
      levels = c("South", "HS")
    ),
    
    air_temp_C = air_temp - 273.15
  ) %>%
  filter(
    !is.na(concentration),
    concentration > 0,
    !is.na(CDFWind)
  )

cdf_idle %>%
  count(
    PCB,
    location,
    CDFWind
  ) %>%
  print(n = Inf)

plot.cdf.idle <- ggplot(
  cdf_idle,
  aes(
    x = CDFWind,
    y = concentration,
    fill = CDFWind
  )
) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = NA,
    alpha = 0.65
  ) +
  geom_jitter(
    aes(color = CDFWind),
    width = 0.12,
    alpha = 0.35,
    size = 1.2
  ) +
  facet_grid(
    PCB ~ location,
    scales = "free_y"
  ) +
  scale_y_log10() +
  scale_fill_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  scale_color_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  labs(
    x = "Wind direction relative to CDF",
    y = "PCB concentration (pg/m³)",
    title = "PCB concentrations during Idle",
    subtitle = "CDF winds: 335°–25°",
    fill = "Wind classification",
    color = "Wind classification"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom"
  )

plot.cdf.idle

# CDF wind comparison during Idle -----------------------------------------

cdf_idle_summary <- cdf_idle %>%
  group_by(
    PCB,
    location,
    CDFWind
  ) %>%
  summarise(
    n = n(),
    mean = mean(concentration, na.rm = TRUE),
    median = median(concentration, na.rm = TRUE),
    Q1 = quantile(concentration, 0.25, na.rm = TRUE),
    Q3 = quantile(concentration, 0.75, na.rm = TRUE),
    SD = sd(concentration, na.rm = TRUE),
    min = min(concentration, na.rm = TRUE),
    max = max(concentration, na.rm = TRUE),
    .groups = "drop"
  )

cdf_idle_summary %>%
  print(n = Inf)

# Meteorological comparison during Idle
# Restricted to PCB sampling days

cdf_idle_met <- cdf_idle %>%
  filter(PCB == "PCB8") %>%
  group_by(
    location,
    CDFWind
  ) %>%
  summarise(
    n = n(),
    
    mean_temp_C = mean(
      air_temp_C,
      na.rm = TRUE
    ),
    
    median_temp_C = median(
      air_temp_C,
      na.rm = TRUE
    ),
    
    mean_wind_speed = mean(
      wind_speed,
      na.rm = TRUE
    ),
    
    median_wind_speed = median(
      wind_speed,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

cdf_idle_met

# CDF wind analysis: All activities ---------------------------------------

cdf_all <- dataset %>%
  select(
    date,
    activity,
    CDFWind,
    wind_direction,
    wind_speed,
    air_temp,

    matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    )
  ) %>%
  pivot_longer(
    cols = matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    ),
    names_to = c("PCB", "location"),
    names_pattern = "^(PCB(?:8|15|18\\.30|20\\.28|31))_(South|HS)$",
    values_to = "concentration"
  ) %>%
  mutate(
    PCB = factor(
      PCB,
      levels = c(
        "PCB8",
        "PCB15",
        "PCB18.30",
        "PCB20.28",
        "PCB31"
      )
    ),

    location = factor(
      location,
      levels = c("South", "HS")
    ),

    activity = factor(
      activity,
      levels = c(
        "Idle",
        "Construction",
        "Dredging"
      )
    ),

    CDFWind = factor(
      CDFWind,
      levels = c("Other", "CDF")
    ),

    air_temp_C = air_temp - 273.15
  ) %>%
  filter(
    !is.na(concentration),
    concentration > 0,
    !is.na(CDFWind)
  )


# CDF wind analysis: All activities ---------------------------------------

cdf_all <- dataset %>%
  select(
    date,
    activity,
    CDFWind,
    wind_direction,
    wind_speed,
    air_temp,
    
    matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    )
  ) %>%
  pivot_longer(
    cols = matches(
      "^PCB(8|15|18\\.30|20\\.28|31)_(South|HS)$"
    ),
    names_to = c("PCB", "location"),
    names_pattern = "^(PCB(?:8|15|18\\.30|20\\.28|31))_(South|HS)$",
    values_to = "concentration"
  ) %>%
  mutate(
    PCB = factor(
      PCB,
      levels = c(
        "PCB8",
        "PCB15",
        "PCB18.30",
        "PCB20.28",
        "PCB31"
      )
    ),
    
    location = factor(
      location,
      levels = c("South", "HS")
    ),
    
    activity = factor(
      activity,
      levels = c(
        "Idle",
        "Construction",
        "Dredging"
      )
    ),
    
    CDFWind = factor(
      CDFWind,
      levels = c("Other", "CDF")
    ),
    
    air_temp_C = air_temp - 273.15
  ) %>%
  filter(
    !is.na(concentration),
    concentration > 0,
    !is.na(CDFWind)
  )

cdf_all %>%
  count(
    PCB,
    location,
    activity,
    CDFWind
  ) %>%
  print(n = Inf)

# PCB concentrations by activity and CDF wind -----------------------------

plot.cdf.activity <- ggplot(
  cdf_all,
  aes(
    x = activity,
    y = concentration,
    fill = CDFWind
  )
) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.65
  ) +
  geom_point(
    aes(color = CDFWind),
    position = position_jitterdodge(
      jitter.width = 0.10,
      dodge.width = 0.8
    ),
    alpha = 0.35,
    size = 1.2
  ) +
  facet_grid(
    PCB ~ location,
    scales = "free_y"
  ) +
  scale_y_log10() +
  scale_fill_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  scale_color_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  labs(
    x = "Activity",
    y = "PCB concentration (pg/m³)",
    fill = "Wind direction",
    color = "Wind direction",
    title = "PCB concentrations by activity and CDF wind",
    subtitle = "CDF-aligned winds: 335°–25°"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom"
  )

plot.cdf.activity


# Check activity periods -----------------------------------------------

dataset %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y")
  ) %>%
  group_by(activity) %>%
  summarise(
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# First dredging date --------------------------------------------------

dredging_start <- dataset %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y")
  ) %>%
  filter(activity == "Dredging") %>%
  summarise(first_date = min(date, na.rm = TRUE)) %>%
  pull(first_date)

dredging_start

# CDF stages -----------------------------------------------------------

dataset <- dataset %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y"),
    
    CDFStage = case_when(
      date < as.Date("2003-07-01") ~
        "PreCDF",
      
      date <= as.Date("2011-09-30") ~
        "CDFConstruction",
      
      date < dredging_start ~
        "CompletedCDF",
      
      date >= dredging_start ~
        "SedimentPresent",
      
      TRUE ~ NA_character_
    ),
    
    CDFStage = factor(
      CDFStage,
      levels = c(
        "PreCDF",
        "CDFConstruction",
        "CompletedCDF",
        "SedimentPresent"
      )
    )
  )

dataset %>%
  count(CDFStage, activity)

# Add CDF stage to Idle PCB dataset

cdf_idle_stage <- cdf_idle %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y")
  ) %>%
  left_join(
    dataset %>%
      select(date, CDFStage) %>%
      distinct(),
    by = "date"
  )

cdf_idle_stage %>%
  count(CDFStage)

cdf_idle_stage %>%
  filter(PCB == "PCB8") %>%
  count(
    location,
    CDFStage,
    CDFWind
  ) %>%
  print(n = Inf)

# CDF stages during Idle --------------------------------------------------

plot.cdf.stages <- ggplot(
  cdf_idle_stage,
  aes(
    x = CDFStage,
    y = concentration,
    color = CDFWind
  )
) +
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.12,
      dodge.width = 0.7
    ),
    alpha = 0.50,
    size = 1.5
  ) +
  facet_grid(
    PCB ~ location,
    scales = "free_y"
  ) +
  scale_y_log10() +
  scale_color_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  labs(
    x = "CDF development stage",
    y = "PCB concentration (pg/m³)",
    color = "Wind direction",
    title = "PCB concentrations during Idle across CDF development stages",
    subtitle = "CDF-aligned winds: 335°–25°"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 35,
      hjust = 1
    )
  )

plot.cdf.stages

# Select PCB --------------------------------------------------------------

PCB <- "PCB8"

# PCB <- "PCB15"
# PCB <- "PCB18.30"
# PCB <- "PCB20.28"
# PCB <- "PCB31"

# CDF stages during Idle --------------------------------------------------

plot.cdf.stages.PCB <- cdf_idle_stage %>%
  filter(PCB == .env$PCB) %>%
  ggplot(
    aes(
      x = CDFStage,
      y = concentration,
      fill = CDFWind
    )
  ) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.65
  ) +
  geom_point(
    aes(color = CDFWind),
    position = position_jitterdodge(
      jitter.width = 0.10,
      dodge.width = 0.8
    ),
    alpha = 0.45,
    size = 1.5
  ) +
  facet_wrap(
    ~ location,
    nrow = 1
  ) +
  scale_y_log10() +
  scale_fill_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  scale_color_manual(
    values = c(
      "Other" = "#4E79A7",
      "CDF" = "#E15759"
    )
  ) +
  labs(
    x = "CDF development stage",
    y = paste0(PCB, " concentration (pg/m³)"),
    fill = "Wind direction",
    color = "Wind direction",
    title = paste0(
      PCB,
      " concentrations during Idle across CDF stages"
    ),
    subtitle = "CDF-aligned winds: 335°–25°"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

plot.cdf.stages.PCB

cdf_idle_stage %>%
  filter(PCB == "PCB8") %>%
  group_by(
    location,
    CDFStage,
    CDFWind
  ) %>%
  summarise(
    n = n(),
    median = median(concentration, na.rm = TRUE),
    Q1 = quantile(concentration, 0.25, na.rm = TRUE),
    Q3 = quantile(concentration, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = CDFWind,
    values_from = c(n, median, Q1, Q3)
  ) %>%
  mutate(
    median_ratio = median_CDF / median_Other
  )

# South / HS concentration ratio during Idle -------------------------------

PCB <- "PCB8"

cdf_ratio_dat <- dataset %>%
  filter(activity == "Idle") %>%
  transmute(
    date,
    CDFStage,
    CDFWind,

    South = .data[[paste0(PCB, "_South")]],
    HS = .data[[paste0(PCB, "_HS")]]
  ) %>%
  filter(
    !is.na(South),
    !is.na(HS),
    South > 0,
    HS > 0,
    !is.na(CDFStage),
    !is.na(CDFWind)
  ) %>%
  mutate(
    concentration_ratio = South / HS
  )

# South / HS concentration ratio during Idle -------------------------------

PCB <- "PCB8"

cdf_ratio_dat <- dataset %>%
  filter(activity == "Idle") %>%
  transmute(
    date,
    CDFStage,
    CDFWind,
    
    South = .data[[paste0(PCB, "_South")]],
    HS = .data[[paste0(PCB, "_HS")]]
  ) %>%
  filter(
    !is.na(South),
    !is.na(HS),
    South > 0,
    HS > 0,
    !is.na(CDFStage),
    !is.na(CDFWind)
  ) %>%
  mutate(
    concentration_ratio = South / HS
  )

plot.cdf.ratio <- ggplot(
  cdf_ratio_dat,
  aes(
    x = CDFStage,
    y = concentration_ratio,
    fill = CDFWind
  )
) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.65
  ) +
  geom_point(
    aes(color = CDFWind),
    position = position_jitterdodge(
      jitter.width = 0.10,
      dodge.width = 0.8
    ),
    alpha = 0.40,
    size = 1.5
  ) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  scale_y_log10() +
  labs(
    x = "CDF development stage",
    y = paste0(PCB, " South / HS concentration ratio"),
    fill = "Wind direction",
    color = "Wind direction",
    title = paste0(
      PCB,
      ": South/HS concentration ratio during Idle"
    ),
    subtitle = "CDF-aligned winds: 335°–25°"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

plot.cdf.ratio

cdf_ratio_summary <- cdf_ratio_dat %>%
  group_by(
    CDFStage,
    CDFWind
  ) %>%
  summarise(
    n = n(),
    median_ratio = median(concentration_ratio),
    Q1 = quantile(concentration_ratio, 0.25),
    Q3 = quantile(concentration_ratio, 0.75),
    mean_ratio = mean(concentration_ratio),
    .groups = "drop"
  )

cdf_ratio_summary
