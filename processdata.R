library(dplyr)
library(sf)

# --- your existing steps ---
pts_ll_sa <- grid_race_sex_age_small_sp %>%
  mutate(
    lon = as.numeric(pm25_grid_x),
    lat = as.numeric(pm25_grid_y)
  ) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon","lat"), crs = 4326)

evac_ll <- st_transform(evac_sf, 4326)

bb  <- st_bbox(evac_ll)
pad <- 0.5
sc_pts_ll_sa <- pts_ll_sa %>%
  filter(st_coordinates(.)[,1] >= bb["xmin"] - pad,
         st_coordinates(.)[,1] <= bb["xmax"] + pad,
         st_coordinates(.)[,2] >= bb["ymin"] - pad,
         st_coordinates(.)[,2] <= bb["ymax"] + pad)

sc_pts_utm_sa <- st_transform(sc_pts_ll_sa, st_crs(evac_sf))  # evac_sf is already UTM 17N
evac_sc       <- st_transform(evac_ll,     st_crs(evac_sf))   # just to be safe

# --- NEW: add evac flag WITHOUT dropping non-matches ---
# True/false for "intersects any evac polygon"
ev_idx <- lengths(st_intersects(sc_pts_utm_sa, evac_sc)) > 0

pts_with_evac <- sc_pts_utm_sa %>%
  mutate(evac = as.integer(ev_idx))   # 1 = in an evac zone, 0 = not

# --- Join to a full county layer so every point gets a County ---
# (Replace `counties_sf` with your statewide county polygons)
counties_utm <- st_transform(counties, st_crs(evac_sf))

pts_with_county <- st_join(
  pts_with_evac,
  counties_utm %>% select(GEOID),
  join = st_intersects,   # includes boundary points
  left = TRUE
)

# --- Keep ALL Horry County points, evac==1 and evac==0 ---
horry_race_sex_age <- pts_with_county %>% filter(GEOID == "45051") %>%
  select(pm25_grid_x, pm25_grid_y, evac, everything()) %>%
  mutate(
    pm25_grid_x = as.character(pm25_grid_x),
    pm25_grid_y = as.character(pm25_grid_y)
  )

# --- Quick checks ---
table(horry_race_sex_age$evac, useNA = "ifany")   # counts of 0/1
sum(is.na(horry_race_sex_age$GEOID))             # should be 0 if county layer covers SC

# Optional: visualize
plot(st_geometry(evac_sc))
plot(st_geometry(horry_race_sex_age[horry_race_sex_age$evac == 1, ]), add=TRUE, pch=16)
plot(st_geometry(horry_race_sex_age[horry_race_sex_age$evac == 0, ]), add=TRUE, pch=1)





# ------ Race and Income ------


# --- your existing steps ---
pts_ll_inc <- grid_race_income_small_sp %>%
  mutate(
    lon = as.numeric(pm25_grid_x),
    lat = as.numeric(pm25_grid_y)
  ) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon","lat"), crs = 4326)

evac_ll <- st_transform(evac_sf, 4326)

bb  <- st_bbox(evac_ll)
pad <- 0.5
sc_pts_ll_inc <- pts_ll_inc %>%
  filter(st_coordinates(.)[,1] >= bb["xmin"] - pad,
         st_coordinates(.)[,1] <= bb["xmax"] + pad,
         st_coordinates(.)[,2] >= bb["ymin"] - pad,
         st_coordinates(.)[,2] <= bb["ymax"] + pad)

sc_pts_utm_inc <- st_transform(sc_pts_ll_inc, st_crs(evac_sf))  # evac_sf is already UTM 17N
evac_sc        <- st_transform(evac_ll,     st_crs(evac_sf))    # just to be safe

# --- NEW: add evac flag WITHOUT dropping non-matches ---
# True/false for "intersects any evac polygon"
ev_idx <- lengths(st_intersects(sc_pts_utm_inc, evac_sc)) > 0

pts_with_evac <- sc_pts_utm_inc %>%
  mutate(evac = as.integer(ev_idx))   # 1 = in an evac zone, 0 = not

# --- Join to a full county layer so every point gets a County ---
# (Replace `counties` with your statewide county polygons)
counties_utm <- st_transform(counties, st_crs(evac_sf))

pts_with_county <- st_join(
  pts_with_evac,
  counties_utm %>% select(GEOID),
  join = st_intersects,   # includes boundary points
  left = TRUE
)

# --- Keep ALL Horry County points, evac==1 and evac==0 ---
horry_race_income <- pts_with_county %>% filter(GEOID == "45051") %>%
  select(pm25_grid_x, pm25_grid_y, evac, everything()) %>%
  mutate(
    pm25_grid_x = as.character(pm25_grid_x),
    pm25_grid_y = as.character(pm25_grid_y)
  )

# --- Quick checks ---
table(horry_race_income$evac, useNA = "ifany")   # counts of 0/1
sum(is.na(horry_race_income$GEOID))              # should be 0 if county layer covers SC

# Optional: visualize
plot(st_geometry(evac_sc))
plot(st_geometry(horry_race_income[horry_race_income$evac == 1, ]), add=TRUE, pch=16)
plot(st_geometry(horry_race_income[horry_race_income$evac == 0, ]), add=TRUE, pch=1)
