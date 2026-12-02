# SQ5 data acquisition
library(httr2)
library(tidyverse)
library(fs)
library(sf)
library(tidycensus)

DATA_DIR <- path("data", "sq5")
dir_create(DATA_DIR, recurse = TRUE)

START <- "2019-01-01"
END   <- "2026-01-01"

# Socrata loader: monthly windows, paged, cached per month
socrata_monthly <- function(dataset_id, name, where_extra = NULL,
                            select_cols = NULL, page_size = 50000) {
  final_file <- path(DATA_DIR, paste0(name, ".csv"))
  if (file_exists(final_file)) {
    return(read_csv(final_file, col_types = cols(.default = col_character())))
  }
  chunk_dir <- path(DATA_DIR, paste0(name, "_chunks"))
  dir_create(chunk_dir)
  base_url <- paste0("https://data.cityofnewyork.us/resource/", dataset_id, ".csv")
  bounds <- seq(as.Date(START), as.Date(END), by = "month")

  for (i in seq_len(length(bounds) - 1)) {
    chunk_file <- path(chunk_dir, paste0(format(bounds[i], "%Y-%m"), ".csv"))
    if (file_exists(chunk_file)) next
    where <- sprintf("crash_date >= '%sT00:00:00' AND crash_date < '%sT00:00:00'",
                     bounds[i], bounds[i + 1])
    if (!is.null(where_extra)) where <- paste(where, "AND", where_extra)

    pages <- list(); offset <- 0
    repeat {
      req <- request(base_url) |>
        req_url_query(`$where` = where, `$order` = ":id",
                      `$limit` = page_size, `$offset` = offset)
      if (!is.null(select_cols)) {
        req <- req_url_query(req, `$select` = paste(select_cols, collapse = ","))
      }
      page <- req |>
        req_timeout(180) |>
        req_retry(max_tries = 6, retry_on_failure = TRUE,
                  is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504),
                  backoff = \(n) 2^n) |>
        req_perform() |>
        resp_body_string() |>
        I() |> read_csv(col_types = cols(.default = col_character()))
      pages[[length(pages) + 1]] <- page
      if (nrow(page) < page_size) break
      offset <- offset + page_size
      Sys.sleep(0.3)
    }
    bind_rows(pages) |> write_csv(chunk_file)
    message(name, ": ", format(bounds[i], "%Y-%m"))
  }

  out <- dir_ls(chunk_dir, glob = "*.csv") |>
    map(\(f) read_csv(f, col_types = cols(.default = col_character()))) |>
    bind_rows()
  write_csv(out, final_file)
  out
}

# Socrata loader for non-dated GeoJSON layers
socrata_geojson <- function(dataset_id, name, select_cols = NULL, page_size = 50000) {
  final_file <- path(DATA_DIR, paste0(name, ".gpkg"))
  if (file_exists(final_file)) return(st_read(final_file, quiet = TRUE))
  base_url <- paste0("https://data.cityofnewyork.us/resource/", dataset_id, ".geojson")
  pages <- list(); offset <- 0
  repeat {
    req <- request(base_url) |>
      req_url_query(`$order` = ":id", `$limit` = page_size, `$offset` = offset)
    if (!is.null(select_cols)) {
      req <- req_url_query(req, `$select` = paste(select_cols, collapse = ","))
    }
    txt <- req |>
      req_timeout(300) |>
      req_retry(max_tries = 6, retry_on_failure = TRUE,
                is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504),
                backoff = \(n) 2^n) |>
      req_perform() |>
      resp_body_string()
    page <- st_read(txt, quiet = TRUE)
    pages[[length(pages) + 1]] <- page
    message(name, ": ", offset + nrow(page))
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  out <- bind_rows(pages)
  st_write(out, final_file, quiet = TRUE, delete_dsn = TRUE)
  out
}

# 1. NYC Motor Vehicle Collisions --------------------------------------------
persons <- socrata_monthly(
  "f55k-p6yu", "persons_ped_bike",
  where_extra = "person_type in ('Pedestrian', 'Bicyclist')"
)

crashes <- socrata_monthly(
  "h9gi-nx95", "crashes",
  select_cols = c("collision_id", "crash_date", "crash_time", "borough", "zip_code",
                  "latitude", "longitude", "on_street_name", "cross_street_name",
                  "off_street_name",
                  "number_of_pedestrians_injured", "number_of_pedestrians_killed",
                  "number_of_cyclist_injured", "number_of_cyclist_killed",
                  paste0("contributing_factor_vehicle_", 1:5),
                  "vehicle_type_code1", "vehicle_type_code2",
                  paste0("vehicle_type_code_", 3:5))
)

# Vehicles table (bm4k-52h4) not used: vehicle body type from crashes$vehicle_type_code1

# 2. Neighborhood geography: MODZCTA polygons --------------------------------
modzcta <- socrata_geojson("pri4-ifjk", "modzcta")

# 3. Street centerline (CSCL): road type, lanes, posted speed ----------------
centerline <- socrata_geojson(
  "inkn-q76z", "centerline",
  select_cols = c("the_geom", "physicalid", "rw_type", "posted_speed",
                  "number_travel_lanes", "number_total_lanes", "streetwidth",
                  "trafdir", "truck_route_type", "bike_lane", "boroughcode",
                  "full_street_name", "status")
)

# 4. ACS 5-year (2019-2023) by ZCTA ------------------------------------------
acs_file <- path(DATA_DIR, "acs_zcta_2023.csv")
if (!file_exists(acs_file)) {
  acs <- get_acs(
    geography = "zcta",
    variables = c(med_income = "B19013_001",
                  pop        = "B01003_001",
                  hh_total   = "B08201_001",
                  hh_no_car  = "B08201_002",
                  pov_denom  = "B17001_001",
                  pov_below  = "B17001_002"),
    year = 2023, survey = "acs5", output = "wide"
  )
  write_csv(acs, acs_file)
}

# 5. Neighborhood Financial Health (PUMA-level median income, cross-check) ----
nfh_file <- path(DATA_DIR, "nfh.csv")
if (!file_exists(nfh_file)) {
  request("https://data.cityofnewyork.us/resource/r3dx-pew9.csv") |>
    req_url_query(`$select` = "year_published,puma,borough,neighborhoods,median_income,nyc_poverty_rate",
                  `$group`  = "year_published,puma,borough,neighborhoods,median_income,nyc_poverty_rate",
                  `$limit`  = 50000) |>
    req_retry(max_tries = 6, retry_on_failure = TRUE,
              is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504),
              backoff = \(n) 2^n) |>
    req_perform() |>
    resp_body_string() |>
    read_csv(col_types = cols(.default = col_character())) |>
    write_csv(nfh_file)
}

# PUMA polygons (2010 PUMAs, matching NFH)
puma_file <- path(DATA_DIR, "puma_ny_2010.gpkg")
if (!file_exists(puma_file)) {
  tigris::pumas(state = "NY", year = 2019, cb = TRUE, progress_bar = FALSE) |>
    st_write(puma_file, quiet = TRUE, delete_dsn = TRUE)
}
