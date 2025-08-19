# 02_process_data.R

# Author: Zoe Mitchell
# Created: Aug 15, 2025
# Last modified: Aug 15, 2025
# Purpose: This script processes the data needed for the analysis.


###### 1. Read in Data ######

# ----- Evacuation Zones -----


# If you previously hit the SSL cert mismatch on this host, keep this line;
# otherwise you can omit it:
Sys.setenv(GDAL_HTTP_UNSAFESSL = "YES")

base <- "https://rest.palmettoeoc.net/arcgis/rest/services/Hazards/BaseHurricane/MapServer/9/query"
q <- paste0(
  base,
  "?where=1%3D1",   # all features
  "&outFields=*",   # all attributes
  "&f=geojson",     # vector features as GeoJSON
  "&outSR=26917"    # match the layer's SR (EPSG:26917); use 4326 if you prefer lon/lat
)

evac_sf <- st_read(q, quiet = TRUE)

print(evac_sf)


# ----- County and State Shape Files -----

counties <- st_read(paste0(shapefiles_loc, "cb_2018_us_county_500k/cb_2018_us_county_500k.shp"), quiet = T)
states <- st_read(paste0(shapefiles_loc, "cb_2023_us_state_500k/cb_2023_us_state_500k.shp"), quiet = T)


# ----- EIF Data -----

# Read and ungroup EIF parquet files

grid_race_sex_age_small_sp <- read_parquet(paste0(eif_loc_age, "gridded_v5a_pop_ageracesexeif_2024_realtime.parquet")) %>% ungroup()
grid_race_income_small_sp <- read_parquet(paste0(eif_loc_inc, "gridded_v5a_pop_race_incomeeif_2024_realtime.parquet")) %>% ungroup()


# Read in the EIF points

load(paste0(eif_loc_inc, "grid_topology_v2.rda"))
pm25_points@data <- pm25_points@data %>% mutate(
  pm25_grid_x = as.character(round(as.numeric(pm25_grid_x), 3)),
  pm25_grid_y = as.character(round(as.numeric(pm25_grid_y), 3))
)




###### 2. Process Data ######

# ----- Evacuation Zones -----




# ----- EIF Data -----

## Race and Income


# Start from raw lon/lat columns
pts_ll <- grid_race_income_small_sp %>%
  mutate(
    lon = as.numeric(pm25_grid_x),
    lat = as.numeric(pm25_grid_y)
  ) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon","lat"), crs = 4326)

# Restrict to SC area


evac_ll <- st_transform(evac_sf, 4326)

# bounding box of polygons (optional: add a small pad)
bb <- st_bbox(evac_ll)
pad <- 0.5
sc_pts_ll <- pts_ll %>%
  filter(st_coordinates(.)[,1] >= bb["xmin"] - pad,
         st_coordinates(.)[,1] <= bb["xmax"] + pad,
         st_coordinates(.)[,2] >= bb["ymin"] - pad,
         st_coordinates(.)[,2] <= bb["ymax"] + pad)


# Project both to UTM 17N

sc_pts_utm  <- st_transform(sc_pts_ll, st_crs(evac_sf))  # evac_sf is already UTM 17N
evac_sc     <- st_transform(evac_ll, st_crs(evac_sf))    # just to be safe


# Join

joined <- st_join(sc_pts_utm, evac_sc, join = st_intersects, left = TRUE)

# Example: only points that matched county polygons
all_points_county <- joined %>% filter(!is.na(County))

# Sanity checks
st_crs(all_points_county)      # should be 26917
st_bbox(all_points_county)     # should be ~ meter scale, around SC
plot(st_geometry(evac_sc))
plot(st_geometry(all_points_county), add = TRUE, col = "red", pch = 16, cex = 0.6)



# Restrict to just Horry County

horry_race_income <- all_points_county %>% filter(County == "Horry")

## Age and Sex

# Start from raw lon/lat columns
pts_ll_sa <- grid_race_sex_age_small_sp %>%
  mutate(
    lon = as.numeric(pm25_grid_x),
    lat = as.numeric(pm25_grid_y)
  ) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon","lat"), crs = 4326)

# Restrict to SC area
evac_ll <- st_transform(evac_sf, 4326)

# bounding box of polygons (optional: add a small pad)
bb  <- st_bbox(evac_ll)
pad <- 0.5
sc_pts_ll_sa <- pts_ll_sa %>%
  filter(st_coordinates(.)[,1] >= bb["xmin"] - pad,
         st_coordinates(.)[,1] <= bb["xmax"] + pad,
         st_coordinates(.)[,2] >= bb["ymin"] - pad,
         st_coordinates(.)[,2] <= bb["ymax"] + pad)

# Project both to UTM 17N
sc_pts_utm_sa <- st_transform(sc_pts_ll_sa, st_crs(evac_sf))  # evac_sf is already UTM 17N
evac_sc       <- st_transform(evac_ll,     st_crs(evac_sf))   # just to be safe

# Join
joined_sa <- st_join(sc_pts_utm_sa, evac_sc, join = st_intersects, left = TRUE)

# Example: only points that matched county polygons
all_points_county_sa <- joined_sa %>% filter(!is.na(County))

# Sanity checks
st_crs(all_points_county_sa)   # should be 26917
st_bbox(all_points_county_sa)  # should be ~ meter scale, around SC
plot(st_geometry(evac_sc))
plot(st_geometry(all_points_county_sa), add = TRUE, col = "red", pch = 16, cex = 0.6)

# Restrict to just Horry County
horry_race_sex_age <- all_points_county_sa %>% filter(County == "Horry")


