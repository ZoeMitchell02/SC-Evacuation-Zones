# 03_tables.R

# Author: Zoe Mitchell
# Created: Aug 15, 2025
# Last modified: Aug 15, 2025
# Purpose: This script generates tables comparing the race, income, and age
# composition of each evacuation zone to the county average.


# Get exposed people in the evacuation order zone

all_points_evac_order <- get_exposed_points_in_zone(
  all_points_county = all_points_county,
  zone_union = evac_orders_union,
  pm25_points = pm25_points,
  county_with_fire = county_with_fire
)

# Join evacuation order zones with demographic data

all_age_evac_order <- inner_join(all_points_evac_order, grid_race_sex_sf, by = c("pm25_grid_x", "pm25_grid_y"))
all_income_evac_order <- inner_join(all_points_evac_order, grid_race_income_sf, by = c("pm25_grid_x", "pm25_grid_y"))

# Summarize race and income demographics

race_demographics_order <- summarize_race_demographics(all_age_evac_order)
income_demographics_order <- summarize_income_demographics(all_income_evac_order)


# Get exposed people in the evacuation warning zone

all_points_evac_warning <- get_exposed_points_in_zone(
  all_points_county = all_points_county,
  zone_union = evac_warnings_union,
  pm25_points = pm25_points,
  county_with_fire = county_with_fire
)

# Join evacuation warning zones with demographic data

all_age_evac_warning <- inner_join(all_points_evac_warning, grid_race_sex_sf, by = c("pm25_grid_x", "pm25_grid_y"))
all_income_evac_warning <- inner_join(all_points_evac_warning, grid_race_income_sf, by = c("pm25_grid_x", "pm25_grid_y"))


# Summarize race and income demographics

race_demographics_warning <- summarize_race_demographics(all_age_evac_warning)
income_demographics_warning <- summarize_income_demographics(all_income_evac_warning)


# Generate all_rows_warning data frame

all_rows_warning <- bind_rows(
  data.frame(
    total_pop = NA,
    variable = "Total Exposed Population",
    value = race_demographics_warning$total_pop[1],
    pct = 100
  ),
  race_demographics_warning,
  income_demographics_warning
) %>%
  dplyr::select(-total_pop)


# Generate all_rows_order data frame

all_rows_order <- bind_rows(
  data.frame(
    total_pop = NA,
    variable = "Total Exposed Population",
    value = race_demographics_order$total_pop[1],
    pct = 100
  ),
  race_demographics_order,
  income_demographics_order
) %>%
  dplyr::select(-total_pop)

colnames(all_rows_order) <- c("Group", "Population", "Percent")
colnames(all_rows_warning) <- c("Group", "Population", "Percent")


# cleans group labels for consistency in table output. For example, "White"
# becomes "Non-Hispanic White"
all_rows_warning <- clean_group_labels(all_rows_warning)
all_rows_natl <- clean_group_labels(all_rows_natl)
all_rows_state <- clean_group_labels(all_rows_state)
all_rows_county <- clean_group_labels(all_rows_county)

# The following code generates LaTeX tables comparing socioeconomic
# characteristics of populations within warning perimeters to national, state,
# and county baselines.

# National comparison table

all_rows_xtable_warning_natl <- left_join(all_rows_warning, all_rows_natl, by = "Group") %>%
  mutate(Difference_Natl = Percent - Natl_Percent)

# Determine label prefix and file name

label_prefix <- if (length(warning_list) > 1) {
  "combined_warnings"
} else {
  warning_list
}

# Print LaTeX table

print(
  xtable::xtable(
    all_rows_xtable_warning_natl,
    caption = paste0("Socioeconomic Characteristics - Warning Perimeter vs. National Baseline - ", label_prefix, " - ", end_date),
    label = paste0("tab:", label_prefix, "_warning_natl")
  ),
  file = paste0(table_loc, label_prefix, "_warning_natl_", end_date, ".tex"),
  caption.placement = "top",
  booktabs = TRUE,
  include.rownames = FALSE,
  add.to.row = addtorow
)


# State comparison table

all_rows_xtable_warning_state <- left_join(all_rows_warning, all_rows_state, by = "Group") %>%
  mutate(Difference_State = Percent - State_Percent)

print(
  xtable::xtable(
    all_rows_xtable_warning_state,
    caption = paste0("Socioeconomic Characteristics - Warning Perimeter vs. State Baseline - ", label_prefix, " - ", end_date),
    label = paste0("tab:", label_prefix, "_warning_state")
  ),
  file = paste0(table_loc, label_prefix, "_warning_state_", end_date, ".tex"),
  caption.placement = "top",
  booktabs = TRUE,
  include.rownames = FALSE,
  add.to.row = addtorow
)

# County comparison table

all_rows_xtable_warning_county <- left_join(all_rows_warning, all_rows_county, by = "Group") %>%
  mutate(Difference_County = Percent - County_Percent)

# Print LaTeX table for county baseline comparison

print(
  xtable::xtable(
    all_rows_xtable_warning_county,
    caption = paste0("Socioeconomic Characteristics - Warning Perimeter vs. County Baseline - ", label_prefix, " - ", end_date),
    label = paste0("tab:", label_prefix, "_warning_county")
  ),
  file = paste0(table_loc, label_prefix, "_warning_county_", end_date, ".tex"),
  caption.placement = "top",
  booktabs = TRUE,
  include.rownames = FALSE,
  add.to.row = addtorow
)




####### ZONES #######


pacman::p_load(dplyr, xtable)

# Function: summarize by Zone
summarize_zone <- function(df, zone_letter, output_dir) {
  
  # Subset to the Zone of interest
  df_zone <- df %>% filter(Zone_ == zone_letter)
  
  # --- Summaries ---
  # Zone-level numbers and shares
  zone_summary <- df_zone %>%
    group_by(race_fact_simp) %>%
    summarise(n_zone = sum(noisy_n, na.rm = TRUE), .groups = "drop")
  
  zone_summary <- zone_summary %>%
    mutate(share_zone = n_zone / sum(n_zone))
  
  # County-level numbers and shares (all of Horry)
  county_summary <- df %>%
    group_by(race_fact_simp) %>%
    summarise(n_county = sum(noisy_n, na.rm = TRUE), .groups = "drop")
  
  county_summary <- county_summary %>%
    mutate(share_county = n_county / sum(n_county))
  
  # --- Merge zone + county summaries ---
  final_tab <- zone_summary %>%
    left_join(county_summary, by = "race_fact_simp") %>%
    select(
      Race = race_fact_simp,
      `Number in Zone` = n_zone,
      `Share in Zone` = share_zone,
      `Number in County` = n_county,
      `Share in County` = share_county
    )
  
  # --- Format shares as percentages (optional) ---
  final_tab <- final_tab %>%
    mutate(
      `Share in Zone` = scales::percent(`Share in Zone`, accuracy = 0.1),
      `Share in County` = scales::percent(`Share in County`, accuracy = 0.1)
    )
  
  # --- Export as LaTeX ---
  file_name <- paste0(output_dir, "/zone_", zone_letter, "_race_table.tex")
  print(
    xtable(final_tab, caption = paste("Race Distribution in Zone", zone_letter)),
    include.rownames = FALSE,
    file = file_name
  )
}

# --- Run for each zone ---
output_dir <- "output_dir"   # replace with your actual folder path

for (z in c("A", "B", "C")) {
  summarize_zone(horry_race_sex_age, z, output_dir)
}

result <- st_join(x, y)
