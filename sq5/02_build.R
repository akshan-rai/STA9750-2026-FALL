# SQ5 joins and cleaning -> data/sq5/analysis.rds
library(tidyverse)
library(sf)
library(fs)

DATA_DIR <- path("data", "sq5")
OUT_DIR  <- path("sq5", "output")
dir_create(OUT_DIR)
sf_use_s2(FALSE)
NY_CRS <- 2263  # NY State Plane Long Island, feet

rd <- \(f) read_csv(path(DATA_DIR, f), col_types = cols(.default = col_character()))
persons  <- rd("persons_ped_bike.csv")
crashes  <- rd("crashes.csv")
acs      <- read_csv(path(DATA_DIR, "acs_zcta_2023.csv"), show_col_types = FALSE)
nfh      <- rd("nfh.csv")
modzcta  <- st_read(path(DATA_DIR, "modzcta.gpkg"), quiet = TRUE)
centerline <- st_read(path(DATA_DIR, "centerline.gpkg"), quiet = TRUE)
puma     <- st_read(path(DATA_DIR, "puma_ny_2010.gpkg"), quiet = TRUE)

dq <- list()  # data-quality counts

# 1. Persons: pedestrians and cyclists ---------------------------------------
dq$persons_raw <- nrow(persons)
persons <- distinct(persons, unique_id, .keep_all = TRUE)
dq$persons_dedup <- nrow(persons)
dq$person_injury <- count(persons, person_injury)

serious_complaints <- c("Fracture - Distorted - Dislocation", "Fracture - Dislocation",
                        "Internal", "Concussion", "Severe Bleeding", "Severe Lacerations",
                        "Crush Injuries", "Amputation", "Paralysis",
                        "Moderate Burn", "Severe Burn")
serious_status <- c("Unconscious", "Semiconscious", "Apparent Death")

persons <- persons |>
  filter(person_injury %in% c("Injured", "Killed")) |>
  mutate(
    killed  = as.integer(person_injury == "Killed"),
    severe  = as.integer(killed == 1 |
                           complaint %in% serious_complaints |
                           emotional_status %in% serious_status),
    age     = suppressWarnings(as.numeric(person_age)),
    age     = if_else(age < 0 | age > 100, NA_real_, age),
    age_grp = cut(age, c(-Inf, 17, 34, 49, 64, Inf),
                  labels = c("0-17", "18-34", "35-49", "50-64", "65+")),
    age_grp = fct_na_value_to_level(age_grp, "Unknown"),
    sex     = case_when(person_sex == "M" ~ "M", person_sex == "F" ~ "F",
                        TRUE ~ "Unknown") |> factor(levels = c("M", "F", "Unknown")),
    person_type = factor(person_type, levels = c("Pedestrian", "Bicyclist")),
    ped_loc = case_when(
      str_detect(ped_location, regex("at intersection", TRUE)) ~ "Intersection",
      str_detect(ped_location, regex("not at intersection", TRUE)) ~ "Midblock",
      TRUE ~ "Other/Unknown")
  )
dq$persons_injured_or_killed <- nrow(persons)
dq$complaint_unknown <- sum(persons$complaint %in% c("Unknown", "Does Not Apply") | is.na(persons$complaint))

# 2. Crashes ------------------------------------------------------------------
dq$crashes_raw <- nrow(crashes)
crashes <- crashes |>
  distinct(collision_id, .keep_all = TRUE) |>
  mutate(
    lat  = as.numeric(latitude),
    lon  = as.numeric(longitude),
    coord_ok = !is.na(lat) & !is.na(lon) &
      between(lat, 40.48, 40.93) & between(lon, -74.27, -73.68),
    hour = as.integer(str_sub(crash_time, 1, str_locate(crash_time, ":")[, 1] - 1)),
    time_band = cut(hour, c(-1, 5, 9, 15, 19, 23),
                    labels = c("00-05", "06-09", "10-15", "16-19", "20-23")),
    time_band = relevel(time_band, ref = "10-15"),
    date = as.Date(str_sub(crash_date, 1, 10)),
    year = factor(year(date)),
    weekend = as.integer(wday(date, week_start = 1) >= 6),
    n_veh = rowSums(!is.na(across(starts_with("vehicle_type_code")))),
    n_veh_cat = case_when(n_veh <= 1 ~ "1", n_veh == 2 ~ "2", TRUE ~ "3+") |> factor(),
    at_intersection = as.integer(!is.na(cross_street_name) & cross_street_name != ""),
    zip5 = str_extract(zip_code, "^\\d{5}"),
    borough = str_to_title(borough)
  )

# vehicle 1 body type from the crash record
veh_class <- function(x) {
  x <- str_to_lower(x)
  case_when(
    is.na(x) | x %in% c("", "unknown", "unk", "other") ~ "Unknown/Other",
    str_detect(x, "bike|bicycle|scoot|moped|motorcycle|minibike|e-sk|motorbike|dirt") ~ "Two-wheeler",
    str_detect(x, "pick") ~ "Pickup",
    str_detect(x, "bus") ~ "Truck/Bus",
    str_detect(x, "truck|tractor|dump|garbage|refuse|tank|flat|box|semi|cement|concrete|beverage|carry|stake|chassis|tow|fire|sanit|freight|deliv") ~ "Truck/Bus",
    str_detect(x, "van") ~ "Van",
    str_detect(x, "sport utility|suv|station wagon|wagon") ~ "SUV",
    str_detect(x, "sedan|coupe|convertible|taxi|cab|limo|hatch|car") ~ "Car",
    str_detect(x, "ambul") ~ "Truck/Bus",
    TRUE ~ "Unknown/Other"
  )
}

crashes <- crashes |>
  mutate(
    veh_raw   = vehicle_type_code1,
    veh_class = factor(veh_class(veh_raw),
                       levels = c("Car", "SUV", "Pickup", "Van", "Truck/Bus",
                                  "Two-wheeler", "Unknown/Other")),
    cf = str_to_lower(contributing_factor_vehicle_1),
    contrib = case_when(
      is.na(cf) | cf == "unspecified" ~ "Unspecified",
      str_detect(cf, "yield") ~ "Failure to yield",
      str_detect(cf, "inattention|distraction|cell|electronic|texting|outside car") ~ "Inattention",
      str_detect(cf, "speed") ~ "Unsafe speed",
      str_detect(cf, "alcohol|drugs|medication") ~ "Impairment",
      str_detect(cf, "traffic control|red light") ~ "Disregarded control",
      str_detect(cf, "pedestrian|bicyclist") ~ "Ped/cyclist error or confusion",
      TRUE ~ "Other driver/vehicle"
    ) |> factor() |> relevel(ref = "Unspecified")
  )
dq$crash_coord_ok_share <- mean(crashes$coord_ok)

# 3. Join persons to crashes --------------------------------------------------
d <- persons |>
  select(unique_id, collision_id, person_type, killed, severe, age, age_grp, sex, ped_loc,
         complaint, emotional_status) |>
  left_join(crashes |> select(collision_id, lat, lon, coord_ok, hour, time_band, date, year,
                              weekend, n_veh, n_veh_cat, at_intersection, zip5, borough,
                              veh_class, veh_raw, contrib, on_street_name),
            by = "collision_id")
dq$persons_matched_to_crash <- sum(!is.na(d$date))
d <- filter(d, !is.na(date))

# 4. Neighborhood: MODZCTA by point-in-polygon, ZIP fallback ------------------
modzcta <- modzcta |>
  filter(modzcta != "99999") |>
  st_make_valid() |>
  st_transform(NY_CRS) |>
  mutate(area_sqmi = as.numeric(st_area(geom)) / 27878400)

pts <- d |>
  filter(coord_ok) |>
  distinct(collision_id, lat, lon) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(NY_CRS)

pt_mz <- st_join(pts, modzcta |> select(modzcta), join = st_within) |>
  st_drop_geometry() |>
  distinct(collision_id, .keep_all = TRUE) |>
  select(collision_id, modzcta_pt = modzcta)

zip_to_mz <- modzcta |>
  st_drop_geometry() |>
  select(modzcta, zcta) |>
  separate_rows(zcta, sep = ",\\s*") |>
  distinct(zcta, .keep_all = TRUE)

d <- d |>
  left_join(pt_mz, by = "collision_id") |>
  left_join(zip_to_mz, by = c("zip5" = "zcta")) |>
  rename(modzcta_zip = modzcta) |>
  mutate(
    modzcta = coalesce(modzcta_pt, modzcta_zip),
    geo_source = case_when(!is.na(modzcta_pt) ~ "coordinates",
                           !is.na(modzcta_zip) ~ "zip_fallback",
                           TRUE ~ "none")
  )
dq$geo_source <- count(d, geo_source)
dq$pt_vs_zip_agree <- with(filter(d, !is.na(modzcta_pt), !is.na(modzcta_zip)),
                           mean(modzcta_pt == modzcta_zip))

# ACS ZCTA -> MODZCTA (population-weighted median income)
acs_z <- acs |>
  transmute(zcta = GEOID, med_income = med_incomeE, pop = popE,
            hh_total = hh_totalE, hh_no_car = hh_no_carE,
            pov_denom = pov_denomE, pov_below = pov_belowE)

nbhd <- zip_to_mz |>
  inner_join(acs_z, by = "zcta") |>
  group_by(modzcta) |>
  summarise(
    med_income  = weighted.mean(med_income, pop, na.rm = TRUE),
    pop         = sum(pop, na.rm = TRUE),
    no_car_share = sum(hh_no_car, na.rm = TRUE) / sum(hh_total, na.rm = TRUE),
    poverty_rate = sum(pov_below, na.rm = TRUE) / sum(pov_denom, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(modzcta |> st_drop_geometry() |> select(modzcta, area_sqmi), by = "modzcta") |>
  mutate(pop_density = pop / area_sqmi,
         med_income = if_else(is.nan(med_income), NA_real_, med_income))
write_csv(nbhd, path(OUT_DIR, "neighborhood_table.csv"))

d <- left_join(d, nbhd, by = "modzcta")

# NFH PUMA income (latest year), via point-in-PUMA
nfh_latest <- nfh |>
  mutate(year_published = as.integer(year_published),
         nfh_income = as.numeric(median_income),
         puma = str_pad(puma, 5, pad = "0")) |>
  group_by(puma) |>
  slice_max(year_published, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(puma, nfh_income, nfh_year = year_published)

puma <- st_transform(puma, NY_CRS) |> select(puma = PUMACE10)
pt_puma <- st_join(pts, puma, join = st_within) |>
  st_drop_geometry() |>
  distinct(collision_id, .keep_all = TRUE) |>
  select(collision_id, puma)
d <- d |>
  left_join(pt_puma, by = "collision_id") |>
  left_join(nfh_latest, by = "puma")

# 5. Road: nearest centerline segment ------------------------------------------
cl <- centerline |>
  st_transform(NY_CRS) |>
  mutate(
    rw_type = as.integer(rw_type),
    road_class = case_when(
      rw_type == 1 ~ "Street",
      rw_type %in% c(2, 9) ~ "Highway/ramp",
      rw_type %in% c(3, 4) ~ "Bridge/tunnel",
      TRUE ~ "Other"),
    posted_speed = as.numeric(posted_speed),
    lanes = as.numeric(number_travel_lanes),
    truck_route = as.integer(!is.na(truck_route_type) & truck_route_type != "")
  ) |>
  filter(!road_class %in% "Other" | is.na(rw_type))

road <- pts |>
  select(collision_id) |>
  st_join(cl |> select(road_class, posted_speed, lanes, truck_route),
          join = st_nearest_feature) |>
  st_drop_geometry()

# borough: crash record, else from PUMA code (37 Bronx, 38 Manhattan, 39 SI, 40 Brooklyn, 41 Queens)
d <- d |>
  left_join(road, by = "collision_id") |>
  mutate(
    borough_puma = case_when(str_sub(puma, 1, 3) == "037" ~ "Bronx",
                             str_sub(puma, 1, 3) == "038" ~ "Manhattan",
                             str_sub(puma, 1, 3) == "039" ~ "Staten Island",
                             str_sub(puma, 1, 3) == "040" ~ "Brooklyn",
                             str_sub(puma, 1, 3) == "041" ~ "Queens"),
    borough = coalesce(borough, borough_puma)
  ) |>
  mutate(
    speed_cat = case_when(is.na(posted_speed) ~ NA_character_,
                          posted_speed <= 25 ~ "<=25 mph", TRUE ~ "30+ mph") |> factor(),
    lanes_cat = case_when(is.na(lanes) ~ NA_character_,
                          lanes <= 1 ~ "1", lanes == 2 ~ "2",
                          lanes <= 4 ~ "3-4", TRUE ~ "5+") |> factor(),
    road_class = factor(road_class, levels = c("Street", "Highway/ramp", "Bridge/tunnel"))
  )

# 6. Save ---------------------------------------------------------------------
saveRDS(d, path(DATA_DIR, "analysis.rds"))
saveRDS(dq, path(OUT_DIR, "data_quality.rds"))
capture.output(str(dq), file = path(OUT_DIR, "data_quality.txt"))
