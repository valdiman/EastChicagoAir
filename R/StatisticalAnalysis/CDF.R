

# Library
{
  library(dplyr)
  library(ggplot2)
  library(tidyr)
  library(geosphere)
}

# Read data ---------------------------------------------------------------
dataset <- read.csv("Data/FinalDataset/DatasetV03.csv")

# CDF wind-direction bearings ---------------------------------------------
# Monitoring locations
south <- c(-87.487138, 41.647095)
hs    <- c(-87.487700, 41.641241)

# CDF boundary coordinates
CDF_SW <- c(-87.487990, 41.648207)
CDF_SE <- c(-87.481823, 41.648165)
CDF_NW <- c(-87.487620, 41.656211)
CDF_NE <- c(-87.481812, 41.654470)

# Calculate bearings (0-360 degrees)
cdf_bearings <- data.frame(
  Corner = c("SW", "SE", "NW", "NE"),
  South = c(
    bearing(south, CDF_SW),
    bearing(south, CDF_SE),
    bearing(south, CDF_NW),
    bearing(south, CDF_NE)
  ) %% 360,
  HS = c(
    bearing(hs, CDF_SW),
    bearing(hs, CDF_SE),
    bearing(hs, CDF_NW),
    bearing(hs, CDF_NE)
  ) %% 360
)

cdf_bearings

# CDF SOURCE-WIND INDICATORS ----------------------------------------------
# South: Winds from 330.11°–360° and 0°–74.97° are classified as "Yes".
# HS: Winds from 358.21°–360° and 0°–32.48° are classified as "Yes".
# All other wind directions are classified as "No".
# Missing wind directions remain NA.

dataset <- dataset %>%
  mutate(
    CDFWind_South = case_when(
      is.na(wind_direction) ~ NA_character_,
      wind_direction >= 330.11 | wind_direction <= 74.97 ~ "Yes",
      TRUE ~ "No"),
    CDFWind_HS = case_when(
      is.na(wind_direction) ~ NA_character_,
      wind_direction >= 358.21 | wind_direction <= 32.48 ~ "Yes",
      TRUE ~ "No"),
    CDFWind_South = factor(
      CDFWind_South,
      levels = c("No", "Yes")),
    CDFWind_HS = factor(
      CDFWind_HS,
      levels = c("No", "Yes"))
  )

# CDF Status --------------------------------------------------------------
# Pre-Construction: Before original CDF construction.
# CDFConstruction: Original CDF construction period.
# Pre-Operation: CDF completed, before sediment disposal.
# Operation: Contaminated sediment present in the CDF.
# Operation+CDFWallConstruction: CDF operation during wall construction.

dataset <- dataset %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y"),
    CDFStatus = case_when(
      is.na(date) ~ NA_character_,
      date < as.Date("2003-07-01") ~ "Pre-Construction",
      date <= as.Date("2011-09-30") ~ "CDFConstruction",
      date < as.Date("2012-09-19") ~ "Pre-Operation",
      between(date, as.Date("2021-07-01"),
              as.Date("2024-06-17")) & activity == "Construction" ~
        "Operation+CDFWallConstruction", TRUE ~ "Operation"),
    CDFStatus = factor(
      CDFStatus,
      levels = c(
        "Pre-Construction",
        "CDFConstruction",
        "Pre-Operation",
        "Operation",
        "Operation+CDFWallConstruction")))

# Check classification -----------------------------------------------------
dataset %>%
  count(CDFStatus, activity)

# CDF analysis ------------------------------------------------------------
# Select PCB
PCB <- "PCB31"

# PCB <- "PCB15"
# PCB <- "PCB18.30"
# PCB <- "PCB20.28"
# PCB <- "PCB31"

# CDF analysis during Idle ------------------------------------------------
cdf_idle <- dataset %>%
  filter(activity == "Idle") %>%
  select(
    date,
    activity,
    CDFStatus,
    CDFWind_South,
    CDFWind_HS,
    all_of(c(
      paste0(PCB, "_South"),
      paste0(PCB, "_HS")))
  ) %>%
  pivot_longer(
    cols = all_of(c(
      paste0(PCB, "_South"),
      paste0(PCB, "_HS"))),
    names_to = "location",
    values_to = "concentration"
  ) %>%
  mutate(
    location = if_else(
      endsWith(location, "_South"),
      "South",
      "HS"),
    CDFWind = case_when(
      location == "South" ~ as.character(CDFWind_South),
      location == "HS" ~ as.character(CDFWind_HS)),
    location = factor(
      location,
      levels = c("South", "HS")),
    CDFWind = factor(
      CDFWind,
      levels = c("No", "Yes"))
  ) %>%
  filter(
    !is.na(concentration),
    concentration > 0,
    !is.na(CDFWind),
    !is.na(CDFStatus)
  )

# Check sample sizes -------------------------------------------------------
cdf_idle %>%
  count(
    location,
    CDFStatus,
    CDFWind
  ) %>%
  print(n = Inf)

# PCB concentrations during Idle by CDF status ----------------------------
plot.cdf.idle <- ggplot(
  cdf_idle,
  aes(x = CDFStatus, y = concentration, fill = CDFWind)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.65) +
  geom_point(
    aes(color = CDFWind),
    position = position_jitterdodge(
      jitter.width = 0.10,
      dodge.width = 0.8),
    alpha = 0.40,
    size = 1.5) +
  facet_wrap(~ location, nrow = 1) +
  scale_y_log10() +
  labs(
    x = "CDF status",
    y = paste0(PCB, " concentration (pg/m³)"),
    fill = "CDF wind",
    color = "CDF wind",
    title = paste0(PCB, " concentrations during Idle across CDF stages"),
    subtitle = paste0(
      "CDF-aligned winds: South (330.11°–74.97°); ",
      "HS (358.21°–32.48°)")) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1))

plot.cdf.idle

# save plot
ggsave("Output/Plots/CDF/Idle_PCB31.png", plot = plot.cdf.idle, width = 10,
       height = 5, dpi = 500)

# PRELIMINARY FINDINGS: CDF WIND ANALYSIS DURING IDLE ----------------------
# PCB8, PCB15, PCB18.30, PCB20.28, and PCB31
#
# CDF-aligned wind sectors:
# South: 330.11°-360° and 0°-74.97°.
# HS: 358.21°-360° and 0°-32.48°.
#
# 1. At South, all five PCB groups show higher median concentrations
#    under CDF-aligned winds during Operation (CDF/No ratios: 2.17-2.68).
#
# 2. At HS, directional associations during Idle are generally weaker,
#    with PCB18.30 showing the largest difference (ratio = 1.46).
#
# 3. Higher concentrations under CDF-aligned winds are also observed
#    during earlier CDF stages, indicating that the directional
#    association was not exclusive to the period after sediment disposal.
#
# 4. Pre-Construction and Pre-Operation have relatively few observations
#    under CDF-aligned winds, limiting interpretation of these stages.
#
# 5. During Operation, Idle represents periods without recorded active
#    dredging or construction, although contaminated sediment was
#    already present in the CDF.
#
# 6. The stronger directional association at South is consistent with
#    a potential contribution from sources located in the CDF direction.
#
# 7. However, CDF-aligned winds do not establish that emissions
#    originated from the CDF. Other upwind sources, meteorological
#    conditions, and temporal changes may contribute.
#
# These findings are descriptive and exploratory, not causal evidence.

# CDF analysis: Idle vs Dredging during Operation --------------------------
cdf_operation <- dataset %>%
  filter(
    CDFStatus == "Operation",
    activity %in% c("Idle", "Dredging")
  ) %>%
  select(
    date,
    activity,
    CDFStatus,
    CDFWind_South,
    CDFWind_HS,
    all_of(c(
      paste0(PCB, "_South"),
      paste0(PCB, "_HS")))
  ) %>%
  pivot_longer(
    cols = all_of(c(
      paste0(PCB, "_South"),
      paste0(PCB, "_HS")
    )),
    names_to = "location",
    values_to = "concentration"
  ) %>%
  mutate(
    location = if_else(
      endsWith(location, "_South"),
      "South",
      "HS"),
    CDFWind = case_when(
      location == "South" ~ as.character(CDFWind_South),
      location == "HS" ~ as.character(CDFWind_HS)),
    location = factor(
      location,
      levels = c("South", "HS")),
    CDFWind = factor(
      CDFWind,
      levels = c("No", "Yes")),
    activity = factor(
      activity,
      levels = c("Idle", "Dredging"))
  ) %>%
  filter(
    !is.na(concentration),
    concentration > 0,
    !is.na(CDFWind))

# Check sample sizes
cdf_operation %>%
  count(location, activity, CDFWind) %>%
  print(n = Inf)

# PCB concentrations during CDF Operation ---------------------------------
# Compare Idle and Dredging under CDF-aligned and other winds.
plot.cdf.operation <- ggplot(
  cdf_operation,
  aes(x = activity, y = concentration, fill = CDFWind)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.65,
    outlier.shape = NA,
    alpha = 0.65) +
  geom_point(aes(color = CDFWind),
             position = position_jitterdodge(jitter.width = 0.10,
                                             dodge.width = 0.8),
             alpha = 0.40, size = 1.5) +
  facet_wrap(~ location, nrow = 1) +
  scale_y_log10() +
  scale_fill_manual(
    values = c(
      "No" = "#E15759",
      "Yes" = "#4ECDC4")) +
  scale_color_manual(
    values = c(
      "No" = "#E15759",
      "Yes" = "#4ECDC4")) +
  labs(
    x = "Activity",
    y = paste0(PCB, " concentration (pg/m³)"),
    fill = "CDF wind",
    color = "CDF wind",
    title = paste0(PCB, " concentrations during CDF Operation"),
    subtitle = paste0(
      "CDF-aligned winds: South (330.11°–74.97°); ",
      "HS (358.21°–32.48°)")) +
  theme_bw(base_size = 13) +
  theme(legend.position = "bottom")

plot.cdf.operation

# save plot
ggsave("Output/Plots/CDF/Operaction_PCB31.png", plot = plot.cdf.operation,
       width = 10, height = 5, dpi = 500)

# PCB concentrations during CDF Operation --------------------------------
# Summary by location, activity, and CDF wind direction.
cdf_operation %>%
  group_by(
    location,
    activity,
    CDFWind
  ) %>%
  summarise(
    n = n(),
    median = median(concentration),
    Q1 = quantile(concentration, 0.25),
    Q3 = quantile(concentration, 0.75),
    mean = mean(concentration),
    .groups = "drop"
  ) %>%
  print(n = Inf)

# PRELIMINARY FINDINGS: CDF OPERATION (IDLE VS DREDGING) -------------------
# PCB8, PCB15, PCB18.30, PCB20.28, and PCB31
#
# CDF-aligned wind sectors:
# South: 330.11°-360° and 0°-74.97°.
# HS: 358.21°-360° and 0°-32.48°.
#
# 1. At South, all five PCB groups show higher median concentrations
#    under CDF-aligned winds during Idle (CDF/No ratios: 2.17-2.68).
#
# 2. During Dredging, South also shows higher median concentrations
#    under CDF-aligned winds (ratios: 1.58-2.42).
#
# 3. At HS, CDF-wind associations during Idle are generally weak,
#    except for PCB18.30 (ratio = 1.46).
#
# 4. During Dredging, all five PCB groups at HS show higher median
#    concentrations under CDF-aligned winds (ratios: 1.73-2.41).
#
# 5. At South, median concentrations during Idle under CDF-aligned
#    winds approach or slightly exceed those observed during
#    Dredging under other wind directions for several PCB groups.
#
# 6. The revised geographical wind sectors preserve the main
#    directional associations observed in the initial analysis.
#
# 7. These patterns suggest potential contributions from sources
#    located in the CDF direction, particularly at South, but do
#    not establish that the CDF is the source of measured PCBs.
#
# 8. Other upwind sources, meteorological conditions, temporal
#    changes, and dredging/disposal activities may contribute.
#
# These findings are descriptive and exploratory, not causal evidence.





