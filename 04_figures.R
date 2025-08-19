# 04_figures.R

# Author: Zoe Mitchell
# Created: Aug 15, 2025
# Last modified: Aug 15, 2025
# Purpose: This script generates race-income distribution plots comparing each evacuation zone to the county.

# Set desired palette

race_inc_dist_colors <- c(
  "Evacuation Zone"  = "#0D2B45",   # dark navy
  "Non-Evacuation Zone" = "#9BC6E2"    # light blue
)


# 1) Build plot_data: fraction-by-decile within each race, for evac==1 vs evac==0
make_plot_data_horry <- function(x, drop_decile0 = TRUE) {
  df <- x %>% st_drop_geometry() %>%
    transmute(
      race_fact_simp,
      decile_inc = as.integer(decile_inc),
      evac       = as.integer(evac),
      pop        = as.numeric(noisy_n_postproc)
    ) %>%
    filter(!is.na(race_fact_simp), !is.na(decile_inc), !is.na(evac), !is.na(pop))

  if (drop_decile0) df <- df %>% filter(decile_inc >= 1)

  df <- df %>%
    mutate(group = ifelse(evac == 1, "Evacuation Zone", "Non-Evacuation Zone"))

  # totals by group × race
  totals <- df %>%
    group_by(group, race_fact_simp) %>%
    summarise(total_pop = sum(pop, na.rm = TRUE), .groups = "drop")

  # counts by group × race × decile (complete to 1:10 so empty deciles show as 0)
  counts <- df %>%
    group_by(group, race_fact_simp, decile_inc) %>%
    summarise(n = sum(pop, na.rm = TRUE), .groups = "drop") %>%
    complete(group, race_fact_simp, decile_inc = 1:10, fill = list(n = 0))

  counts %>%
    left_join(totals, by = c("group", "race_fact_simp")) %>%
    mutate(frac = ifelse(total_pop > 0, n / total_pop, NA_real_))
}

plot_data_horry <- make_plot_data_horry(horry_race_income)

# 2) Your plotting function (uses the colors defined above)
plot_race_income_distribution <- function(plot_data, groups_to_include = c("Evacuation Zone", "Non-Evacuation Zone"), save_path = NULL) {
  race_inc_dist_colors <- race_inc_dist_colors

  p <- plot_data %>%
    filter(group %in% groups_to_include) %>%
    ggplot(aes(x = decile_inc, y = frac, fill = group)) +
    geom_bar(stat = "identity", position = "dodge",
             width = ifelse(length(groups_to_include) == 2, 0.7, 0.9)) +
    facet_wrap(~race_fact_simp, ncol = 2) +
    theme_minimal(base_family = "Times") +
    scale_fill_manual(values = race_inc_dist_colors, name = NULL) +
    scale_x_continuous(breaks = 1:10, labels = 1:10) +
    labs(x = "National Income Deciles", y = "Proportion of Race Group In Each Decile") +
    theme(
      plot.title = element_text(size = 14, face = "bold", family = "Times", hjust = 0.5),
      axis.title = element_text(size = 12, family = "Times"),
      axis.text  = element_text(size = 10, family = "Times"),
      axis.ticks.x = element_blank(),
      axis.title.y = element_text(margin = margin(r = 10)),
      axis.title.x = element_blank(),
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = 10, family = "Times"),
      panel.grid.major.y = element_line(color = "grey80"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(size = 12, family = "Times"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.border = element_blank(),
      plot.margin = margin(1, 1, 1, 1, "cm")
    )

  if (!is.null(save_path)) ggsave(save_path, p, height = 9, width = 7)
  p
}

# 3) Make the plot (Exposed vs County)
p_rc <- plot_race_income_distribution(
  plot_data_horry,
  groups_to_include = c("Evacuation Zone", "Non-Evacuation Zone")
)

#4) Save the plot

ggsave(file.path(output_dir, "horry_income_plot.png"), p_rc, height = 9, width = 7)



