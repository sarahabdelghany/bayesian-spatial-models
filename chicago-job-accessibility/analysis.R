#---------------------------------------------------------------------------
# 1. SETUP -----------------------------------------------------------------
#---------------------------------------------------------------------------

# 1.1 Required CRAN packages -----------------------------------------------
Required_PKGS <- c(
  "tidycensus",   
  "tigris",       
  "lehdr",  #LEHD LODES jobs/workers data, Not used in the script due to missing latest 2023 files      
  "sf",           
  "spdep",        
  "dodgr", 
  "osmextract",
  "accessibility",
  "ineq",         
  "dplyr",
  "leaflet",
  "tidyr",        
  "ggplot2",      
  "tibble", 
  "readr",
  "plotly",
  "sysfonts",     
  "showtext",  
  "RColorBrewer", 
  "patchwork",    
  "mapview",     
  "leafsync",     
  "classInt",
  "DT"
)

# 1.2 Download timeout for the OSM pull ------------------------------------
# R's default internet timeout (60 s) is too short for the osmextract::oe_get() pull (a state-level OSM .pbf
# extract, tens to low hundreds of MB), so it is raised here once, rather than set by hand before every run
options(timeout = 300)

# 1.3 Install any missing CRAN packages ------------------------------------
already_installed <- rownames(installed.packages())
cran_pkgs_needed <- setdiff(Required_PKGS, c(already_installed))

if (length(cran_pkgs_needed) > 0) {
  install.packages(cran_pkgs_needed)
} else {
  message("All required CRAN packages already installed.")
}

# 1.4 Install INLA from its own repository (not on CRAN) -------------------
if (!("INLA" %in% already_installed)) {
  install.packages("INLA", repos = c(getOption("repos"),
                                     INLA = "https://inla.r-inla-download.org/R/stable"), dep = TRUE)
} else {
  message("INLA already installed.")
}

# 1.5 Load libraries -------------------------------------------------------
library(tidycensus)
library(tigris)
library(lehdr)
library(sf)
library(spdep)
library(dodgr)
library(accessibility)
library(ineq)
library(INLA)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tibble)
library(plotly)
library(sysfonts)
library(showtext)
library(RColorBrewer)
library(patchwork)
library(mapview)
library(leafsync)
library(classInt)

# 1.6 Tigris caching and Census API key ------------------------------------
# The key is read from the CENSUS_API_KEY environment variable (set it once in .Renviron); it is never written in the script
options(tigris_use_cache = TRUE)
census_api_key(Sys.getenv("CENSUS_API_KEY"))

# 1.7 Custom font for plot titles ------------------------------------------
# Optional title font: put the .ttf file in a "fonts" folder beside this script; without it the default font is used
try(font_add(family = "Flux Architect",
             regular = "fonts/Flux_Architect_Regular.ttf"),
    silent = TRUE)
showtext_auto()

#---------------------------------------------------------------------------
# 2. STUDY REGION DEFINITION -----------------------------------------------
#---------------------------------------------------------------------------

# 2.1 Chicago metro counties and state -------------------------------------
map_counties <- c("Cook", "DuPage", "Kane", "Kendall", "Lake", "McHenry", "Will County")
state_fips  <- "IL"

# 2.2 Pilot switch: set TRUE to run on Cook County only --------------------
pilot_cook_county_only <- FALSE
run_counties <- if (pilot_cook_county_only) "Cook" else map_counties


#---------------------------------------------------------------------------
# 3. CRS VALIDATION FUNCTION -----------------------------------------------
#---------------------------------------------------------------------------
# Prints the CRS of any sf object with a label
report_crs <- function(x, label) {
  message("[CRS check] ", label, ": ", sf::st_crs(x)$input)
}

#---------------------------------------------------------------------------
# 4. DATA ACQUISITION: CENSUS TRACTS ---------------------------------------
#---------------------------------------------------------------------------

# 4.1 Tracts from TIGER/Line cartographic boundary files -------------------
acs_year    <- 2024   # 2020-2024 ACS 5-year estimates, released 2026-01-29

tracts_raw <- tigris::tracts(
  state = state_fips,
  county = run_counties,
  year = acs_year,
  cb = TRUE
)

# 4.2 Reproject tracts to WGS84 (EPSG:4326) and confirm CRS ----------------
report_crs(tracts_raw, "tracts, as pulled")
tracts <- tracts_raw |> sf::st_transform(4326)
report_crs(tracts, "tracts, after projection")


# 4.3 Geometry validity function -------------------------------------------
# Reports invalid polygons and exports them to a shapefile for visual inspection
check_geometry_validity <- function(x, label) {
  validity <- sf::st_is_valid(x, reason = TRUE)
  bad <- validity != "Valid Geometry" & !is.na(validity)
  n_bad <- sum(bad)
  
  if (n_bad == 0) {
    message("[geometry check] ", label, ": all ", nrow(x), " polygons valid.")
    return(invisible(NULL))
  }
  
  message("[geometry check] ", label, ": ", n_bad, " of ", nrow(x),
          " polygons invalid:")
  print(table(validity[bad]))
  
  bad_polygons <- x[bad, ]
  bad_polygons$invalid_reason <- validity[bad]
  out_file <- paste0("invalid_geometry_", gsub("[^a-zA-Z0-9]+", "_", label), ".shp")
  sf::st_write(bad_polygons, out_file, delete_layer = TRUE, quiet = TRUE)
  message("[geometry check] ", label, ": exported ", n_bad,
          " invalid polygon(s) to ", out_file, " for visual inspection.")
  invisible(NULL)
}

# 4.4 Run geometry check on tracts -----------------------------------------
check_geometry_validity(tracts, "tracts")

#---------------------------------------------------------------------------
# 5. ACS DATA FOR LONG COMMUTE RATES ---------------------------------------
#---------------------------------------------------------------------------

# 5.1 ACS table B08303 (travel time to work) variables ---------------------
commute_vars <- c(
  total_commuters    = "B08303_001",   # Total
  commute_45_59      = "B08303_011",   # 45 to 59 minutes
  commute_60_89      = "B08303_012",   # 60 to 89 minutes
  commute_90_plus    = "B08303_013"   # 90 minutes or more
)

# 5.2 Pull ACS 5-year estimates at tract level -----------------------------
acs_data <- tidycensus::get_acs(                        
  geography = "tract",
  variables = commute_vars,
  state = state_fips,
  county = run_counties,
  year = acs_year,
  survey = "acs5",
  output = "wide",
  geometry = FALSE
)

# 5.3 Preview ACS pull -----------------------------------------------------
library(DT)
datatable(acs_data, options = list(pageLength = 5))

# 5.4 Reliability check using coefficient of variation (CV) ----------------
acs_cv <- acs_data |>
  transmute(
    GEOID,
    total_commuters     = total_commutersE,
    total_commuters_moe = total_commutersM,
    commute_45_59       = commute_45_59E,
    commute_45_59_moe   = commute_45_59M,
    commute_60_89       = commute_60_89E,
    commute_60_89_moe   = commute_60_89M,
    commute_90_plus     = commute_90_plusE,
    commute_90_plus_moe = commute_90_plusM
  ) |>
  mutate(
    long_commute_count = commute_45_59 + commute_60_89 + commute_90_plus,
    long_commute_moe = sqrt(commute_45_59_moe^2 + commute_60_89_moe^2 + commute_90_plus_moe^2),
    total_commuters_cv = (total_commuters_moe / 1.645) / total_commuters,
    long_commute_cv     = (long_commute_moe / 1.645) / long_commute_count
  )

# 5.5 Assign NA to unreliable tracts (CV > 0.30) ---------------------------
acs_clean <- acs_cv |>
  mutate(
    long_commute_count = if_else(
      is.na(long_commute_cv) | long_commute_cv > 0.30 |
        is.na(total_commuters_cv) | total_commuters_cv > 0.30,
      NA_real_, long_commute_count
    )
  )

# 5.6 Inspect flagged tracts: count, share, and which CV check failed ------

# 5.6.1 Number of tracts flagged NA
n_na_flagged <- sum(is.na(acs_clean$long_commute_count))
message(n_na_flagged, " of ", nrow(acs_clean),
        " tracts flagged NA (long_commute_count set to NA) by the ",
        "CV > 0.30 reliability check")

# 5.6.2 Reason for each flag (long-commute CV, total-commuters CV, or both)
acs_flagged_reasons <- acs_cv |>
  filter(is.na(long_commute_cv) | long_commute_cv > 0.30 |
           is.na(total_commuters_cv) | total_commuters_cv > 0.30) |>
  transmute(
    GEOID,
    failed_long_commute_cv    = is.na(long_commute_cv) | long_commute_cv > 0.30,
    failed_total_commuters_cv = is.na(total_commuters_cv) | total_commuters_cv > 0.30
  )

message("\nOf ", nrow(acs_flagged_reasons), " NA-flagged tracts, number failing each check ",
        "(overlapping, not exclusive):")
print(colSums(acs_flagged_reasons[, -1]))

# 5.7 Observed (raw) response variable: long commute rate ------------------
acs_clean <- acs_clean |>
  mutate(raw_long_commute_rate = long_commute_count / total_commuters)


# 5.8 Share of tracts entering the model with an NA response ---------------
tracts_na_flagged <- tracts|>
  semi_join(acs_clean |> filter(is.na(long_commute_count)), by = "GEOID")
message(nrow(tracts_na_flagged), " of ", nrow(tracts), " tracts (",
        round(100 * nrow(tracts_na_flagged) / nrow(tracts), 1),
        "%) have an NA (CV-flagged) response going into the model.")

#---------------------------------------------------------------------------
# 6. LODES DATA FOR JOBS AND WORKERS AT CENSUS TRACT -----------------------
#---------------------------------------------------------------------------

# 6.1 LODES year and Illinois WAC/RAC file URLs ----------------------------
lodes_year  <- 2023   # LODES v8.4, 2023 data, released 2025-12-18

wac_2023_url <- "https://lehd.ces.census.gov/data/lodes/LODES8/il/wac/il_wac_S000_JT00_2023.csv.gz"
rac_2023_url <- "https://lehd.ces.census.gov/data/lodes/LODES8/il/rac/il_rac_S000_JT00_2023.csv.gz"

# 6.2 Jobs by workplace (WAC), aggregated from block to tract --------------
wac_tract <- readr::read_csv(wac_2023_url,
                             col_types = readr::cols(w_geocode = readr::col_character())) |>
  mutate(GEOID = substr(w_geocode, 1, 11)) |>
  group_by(GEOID) |>
  summarise(jobs_in_tract = sum(C000), .groups = "drop")

# 6.3 Workers by residence (RAC), aggregated from block to tract -----------
rac_tract <- readr::read_csv(rac_2023_url,
                             col_types = readr::cols(h_geocode = readr::col_character())) |>
  mutate(GEOID = substr(h_geocode, 1, 11)) |>
  group_by(GEOID) |>
  summarise(workers_in_tract = sum(C000), .groups = "drop")


# 6.4 Join jobs and workers, report missing records ------------------------
jobs_workers_raw <- wac_tract |> full_join(rac_tract, by = "GEOID")
message(sum(is.na(jobs_workers_raw$jobs_in_tract)), " tracts have no WAC jobs record; ",
        sum(is.na(jobs_workers_raw$workers_in_tract)), " have no RAC workers record")
datatable(jobs_workers_raw)

# 6.5 County FIPS prefixes for run_counties, used to keep LODES tracts within the study region ---
run_county_fips <- tigris::fips_codes |>
  filter(state == state_fips,
         county %in% paste0(sub(" County$", "", run_counties), " County")) |>   
  mutate(county_geoid_prefix = paste0(state_code, county_code)) |>
  pull(county_geoid_prefix)

lodes_geoids      <- jobs_workers_raw$GEOID
lodes_geoids_in_scope <- lodes_geoids[substr(lodes_geoids, 1, 5) %in% run_county_fips]

# 6.6 Cross-check LODES GEOIDs against the tract layer ---------------------
orphaned_lodes    <- setdiff(lodes_geoids_in_scope, tracts$GEOID)
zero_lodes_tracts <- tracts$GEOID[
  !(tracts$GEOID %in% wac_tract$GEOID) &
    !(tracts$GEOID %in% rac_tract$GEOID)
]
message(length(orphaned_lodes), " LODES GEOID(s) within run_counties have no match in tracts")
if (length(orphaned_lodes) > 0) print(orphaned_lodes)
message(length(zero_lodes_tracts), " tract(s) in tracts_check have NO row in ",
        "either wac_tract or rac_tract")
if (length(zero_lodes_tracts) > 0) print(zero_lodes_tracts)

#---------------------------------------------------------------------------
# 7. SPATIAL NEIGHBOR STRUCTURE FOR BYM2 -----------------------------------
#---------------------------------------------------------------------------

# 7.1 Sort tracts by GEOID and build queen-contiguity neighbors ------------
tracts_model_prelim <- tracts |>
  arrange(GEOID)

nb_prelim <- spdep::poly2nb(tracts_model_prelim, queen = TRUE)

# 7.2 Identify and drop island tracts (no neighbors) -----------------------
n_islands_prelim <- sum(spdep::card(nb_prelim) == 0)

if (n_islands_prelim > 0) {
  island_geoids <- tracts_model_prelim$GEOID[spdep::card(nb_prelim) == 0]
  message(n_islands_prelim, " tract(s) have no queen-contiguity neighbor",
          "dropping before the BYM2 fit: ", paste(island_geoids, collapse = ", "))
} else {
  island_geoids <- character(0)
}

tracts_model <- tracts_model_prelim |>
  filter(!(GEOID %in% island_geoids))

# 7.3 Count connected components in the neighbor graph ---------------------
nb_components <- spdep::n.comp.nb(nb_prelim)
message(nb_components$nc, " connected component(s) in the tract neighbor graph.")

# 7.4 Export the neighbor graph in INLA format and read it back ------------
#listw <- spdep::nb2listw(nb_prelim, style = "W", zero.policy = TRUE)
spdep::nb2INLA("chicago_tracts.adj", nb_prelim)
g <- INLA::inla.read.graph(filename = "chicago_tracts.adj")

# 7.5 Spatial index linking each tract to its graph node -------------------
tracts_model$id_spatial <- seq_len(nrow(tracts_model))

#---------------------------------------------------------------------------
# 8. ORIGINS: 2020 TRACT CENTERS OF POPULATION -----------------------------
#---------------------------------------------------------------------------

# 8.1 Read Census Bureau 2020 centers of population (Illinois) -------------
cenpop_il_url <- "https://www2.census.gov/geo/docs/reference/cenpop2020/tract/CenPop2020_Mean_TR17.txt"

cenpop_tracts_il <- readr::read_csv(cenpop_il_url, col_types = readr::cols(
  STATEFP  = readr::col_character(),
  COUNTYFP = readr::col_character(),
  TRACTCE  = readr::col_character()
)) |>
  mutate(GEOID = paste0(STATEFP, COUNTYFP, TRACTCE)) |>
  filter(substr(GEOID, 1, 5) %in% run_county_fips) |>
  transmute(GEOID, x = LONGITUDE, y = LATITUDE, population = POPULATION)

# 8.2 Match origins to modeled tracts and report any GEOID vintage mismatch ---
origins <- cenpop_tracts_il |>
  inner_join(
    tracts_model |> st_drop_geometry() |> select(GEOID, id_spatial),
    by = "GEOID"
  )

message(nrow(origins), " of ", nrow(tracts_model), " tracts in tracts_model matched to a ",
        "Bureau-published 2020 center of population. Any shortfall here would mean a ",
        "GEOID vintage mismatch between tracts_model (", acs_year, " TIGER/ACS geography) ",
        "and CenPop2020 (fixed to 2020-census geography)")

#---------------------------------------------------------------------------
# 9. DESTINATIONS: JOB-WEIGHTED TRACT CENTROIDS ----------------------------
#---------------------------------------------------------------------------

# 9.1 2020 census blocks for the study region ------------------------------
blocks_pop_raw <- tigris::blocks(
  state = state_fips, county = run_counties, year = 2020
) |>
  rename(GEOID = GEOID20)
report_crs(blocks_pop_raw, "blocks_pop_raw, as pulled")


# 9.2 Block-level jobs from WAC (blocks with at least one job) -------------
wac_block <- readr::read_csv(wac_2023_url,
                             col_types = readr::cols(w_geocode = readr::col_character())) |>
  transmute(GEOID = w_geocode, jobs = C000) |>
  filter(jobs > 0)

# 9.3 Reproject block geometries and check validity ------------------------
block_geoms <- blocks_pop_raw |>
  sf::st_transform(4326) |>
  select(GEOID, geometry)

check_geometry_validity(block_geoms, "block_geoms")

# 9.4 Block centroids with job counts and parent tract GEOID ---------------
destination_blocks <- block_geoms |>
  inner_join(wac_block, by = "GEOID") |>
  mutate(
    x = sf::st_coordinates(sf::st_centroid(geometry))[, 1],
    y = sf::st_coordinates(sf::st_centroid(geometry))[, 2],
    GEOID_tract = substr(GEOID, 1, 11),
    jobs_coslat = jobs * cos(y * pi / 180)
  ) |>
  sf::st_drop_geometry()


# 9.5 Aggregate to job-weighted tract destination points -------------------
destinations <- destination_blocks |>
  group_by(GEOID_tract) |>
  summarise(
    x    = weighted.mean(x, w = jobs_coslat),
    y    = weighted.mean(y, w = jobs),
    jobs = sum(jobs),
    .groups = "drop"
  ) |>
  rename(GEOID = GEOID_tract) |> semi_join(tracts_model |> st_drop_geometry(), by = "GEOID")
datatable(destinations,options = list(pageLength = 5))

#---------------------------------------------------------------------------
# 10. OPENSTREETMAP STREET NETWORK -----------------------------------------
#---------------------------------------------------------------------------

# 10.1 Study-region bounding box, expanded by 2% on each side --------------
region_bbox <- sf::st_bbox(tracts_model)

region_bbox_expanded <- region_bbox
x_span <- region_bbox["xmax"] - region_bbox["xmin"]
y_span <- region_bbox["ymax"] - region_bbox["ymin"]
region_bbox_expanded["xmin"] <- region_bbox["xmin"] - 0.02 * x_span
region_bbox_expanded["xmax"] <- region_bbox["xmax"] + 0.02 * x_span
region_bbox_expanded["ymin"] <- region_bbox["ymin"] - 0.02 * y_span
region_bbox_expanded["ymax"] <- region_bbox["ymax"] + 0.02 * y_span

# 10.2 Pull Illinois OSM lines clipped to the box, then cast to LINESTRING ---
# Replaced live dodgr::dodgr_streetnet() calls with osmextract::oe_get() to bypass Overpass HTTP 504 
# timeouts and hangs when querying large bounding boxes. 
#----------------------------------------------------------------------------
streetnet <- osmextract::oe_get(
  place         = "Illinois",
  layer         = "lines",
  provider      = "geofabrik",
  boundary      = region_bbox_expanded,
  boundary_type = "clipsrc",
  quiet         = FALSE
)
report_crs(streetnet, "streetnet (dodgr/OSM pull)")
streetnet <- sf::st_cast(streetnet, "LINESTRING")


#---------------------------------------------------------------------------
# 11. COVARIATE 1: LOCAL ACCESSIBILITY (JOBS REACHABLE WITHIN A 15-MIN WALK) ---
#---------------------------------------------------------------------------
# FLAG!! POSSIBLE EXCESSIVE RUNNING TIME FOR 11.1 AND 11.2
#---------------------------------------------------------------------------

# 11.1 Weight network by walking time and keep the main connected component ---
graph_walk <- dodgr::weight_streetnet(streetnet, wt_profile = "foot")

message(dplyr::n_distinct(graph_walk$component), "connected ",
        "component(s) in the walking network; keeping component 1 only (",
        sum(graph_walk$component == 1), " of ", nrow(graph_walk),
        " edges).")
graph_walk <- graph_walk[graph_walk$component == 1, ]

# 11.2 Origin-to-destination shortest walking times (seconds converted to minutes) ---
tt_matrix_walk <- dodgr::dodgr_times(
  graph_walk,
  from = origins[, c("x", "y")],
  to   = destinations[, c("x", "y")]
) / 60

# 11.3 Network connectivity: report unreachable origin-destination pairs ---
n_unreachable <- sum(is.na(tt_matrix_walk))
pct_unreachable <- round(100 * n_unreachable / length(tt_matrix_walk), 2)
message(n_unreachable, " of ", length(tt_matrix_walk),
        " origin-destination pairs (", pct_unreachable, "%) came back ",
        "unreachable (NA) in tt_matrix_walk.")

# 11.4 Label matrix rows/columns with tract GEOIDs and preview -------------
rownames(tt_matrix_walk) <- origins$GEOID
colnames(tt_matrix_walk) <- destinations$GEOID

#datatable(tt_matrix_walk, options= list(pagelength=5))


# 11.5 Local cutoff (15 min) and reshape travel times to long format -------
local_cutoff_min <- 15

tt_long_walk <- tibble::as_tibble(tt_matrix_walk, rownames = "from_id") |>
  tidyr::pivot_longer(-from_id, names_to = "to_id", values_to = "travel_time") |>
  dplyr::filter(!is.na(travel_time))


# 11.6 Destination jobs table for accessibility calculations ---------------
land_use_jobs <- destinations |>
  dplyr::transmute(id = GEOID, jobs = jobs)

# 11.7 Cumulative jobs reachable within the 15-min walk per origin tract ---
local_access_tbl <- accessibility::cumulative_cutoff(
  travel_matrix = tt_long_walk,
  land_use_data = land_use_jobs,
  opportunity   = "jobs",
  travel_cost   = "travel_time",
  cutoff        = local_cutoff_min
)

# 11.8 Align local accessibility to the origin tract order -----------------
local_access <- local_access_tbl$jobs[match(origins$GEOID, local_access_tbl$id)]


#---------------------------------------------------------------------------
# 12. COVARIATE 2: REGIONAL ACCESSIBILITY (JOBS REACHABLE WITHIN A 28-MIN DRIVE) ---
#---------------------------------------------------------------------------
# FLAG!! POSSIBLE EXCESSIVE RUNNING TIME FOR 12.1 AND 12.2
#---------------------------------------------------------------------------

# 12.1 Weight network by driving time and keep the main connected component ---
graph_drive <- dodgr::weight_streetnet(streetnet, wt_profile = "motorcar")
message(dplyr::n_distinct(graph_drive$component), " connected ",
        "component(s) in the drive network; keeping component 1 only (",
        sum(graph_drive$component == 1), " of ", nrow(graph_drive),
        " edges).")
graph_drive <- graph_drive[graph_drive$component == 1, ]


# 12.2 Origin-to-destination shortest driving times (seconds converted to minutes) ---
tt_matrix_drive <- dodgr::dodgr_times(
  graph_drive,
  from = origins[, c("x", "y")],
  to   = destinations[, c("x", "y")]
) / 60


# 12.3 Network connectivity: report unreachable origin-destination pairs ---
n_unreachable_drive <- sum(is.na(tt_matrix_drive))
pct_unreachable_drive <- round(100 * n_unreachable_drive / length(tt_matrix_drive), 2)
message(n_unreachable_drive, " of ", length(tt_matrix_drive),
        " origin-destination pairs (", pct_unreachable_drive, "%) came back ",
        "unreachable (NA) in tt_matrix_drive.")


# 12.4 Label matrix rows/columns with tract GEOIDs -------------------------
rownames(tt_matrix_drive) <- origins$GEOID
colnames(tt_matrix_drive) <- destinations$GEOID

# 12.5 Regional cutoff (28 min) and reshape travel times to long format ----
regional_cutoff_min <- 28
tt_long_drive <- tibble::as_tibble(tt_matrix_drive, rownames = "from_id") |>
  tidyr::pivot_longer(-from_id, names_to = "to_id", values_to = "travel_time") |>
  dplyr::filter(!is.na(travel_time))

# 12.6 Cumulative jobs reachable within the 28-min drive per origin tract ---

regional_access_tbl <- accessibility::cumulative_cutoff(
  travel_matrix = tt_long_drive,
  land_use_data = land_use_jobs,
  opportunity   = "jobs",
  travel_cost   = "travel_time",
  cutoff        = regional_cutoff_min
)


# 12.7 Align regional accessibility to the origin tract order --------------
regional_access <- regional_access_tbl$jobs[match(origins$GEOID, regional_access_tbl$id)]

# 12.8 Combine local and regional accessibility into one table -------------
access_df <- tibble(
  GEOID = origins$GEOID,
  local_accessibility    = local_access,
  regional_accessibility = regional_access
)

#---------------------------------------------------------------------------
# 13. COVARIATE 3: JOBS-HOUSING BALANCE ------------------------------------
#---------------------------------------------------------------------------
# Jobs per resident worker; NA where a tract has no resident workers

jobs_housing <- jobs_workers_raw |>
  mutate(
    jobs_in_tract     = replace_na(jobs_in_tract, 0),
    workers_in_tract  = replace_na(workers_in_tract, 0),
    jobs_housing_balance = ifelse(
      workers_in_tract > 0,
      jobs_in_tract / workers_in_tract,
      NA_real_
    )
  ) |>
  select(GEOID, jobs_in_tract, workers_in_tract, jobs_housing_balance)

#---------------------------------------------------------------------------
# 14. ASSEMBLE MODEL DATA FRAME --------------------------------------------
#---------------------------------------------------------------------------
# Join response and covariates, drop incomplete tracts, standardize covariates

model_data <- tracts_model |>
  st_drop_geometry() |>
  left_join(acs_clean, by = "GEOID") |>
  left_join(access_df, by = "GEOID") |>
  left_join(jobs_housing, by = "GEOID") |>
  filter(
    !is.na(total_commuters),
    !is.na(local_accessibility), !is.na(regional_accessibility),
    !is.na(jobs_housing_balance)
  )|>
  mutate(
    # Standardize continuous covariates for a well-behaved INLA fit
    local_accessibility_z    = as.numeric(scale(local_accessibility)),
    regional_accessibility_z = as.numeric(scale(regional_accessibility)),
    jobs_housing_balance_z   = as.numeric(scale(jobs_housing_balance))
  )
message("Final modeling frame: ", nrow(model_data), " tracts.")


#---------------------------------------------------------------------------
# 15. COLLINEARITY CHECK ---------------------------------------------------
#---------------------------------------------------------------------------

# 15.1 Pairwise Pearson correlation matrix of standardized predictors ------
predictor_cols <- c("local_accessibility_z", "regional_accessibility_z",
                    "jobs_housing_balance_z")
cor_matrix <- cor(model_data[, predictor_cols], use = "complete.obs")
print(round(cor_matrix, 3))

# 15.2 Interactive scatterplot matrix (SPLOM) with GEOID hover text and hidden diagonal ---
# Axis ranges pinned to [-4, 4] so extreme outliers do not compress the main cluster
plotly::plot_ly(
  model_data, type = "splom",
  dimensions = list(
    list(label = "Local Access",      values = ~local_accessibility_z),
    list(label = "Regional Access",   values = ~regional_accessibility_z),
    list(label = "Jobs-Housing Bal.", values = ~jobs_housing_balance_z)
  ),
  diagonal = list(visible = FALSE),
  text = ~GEOID,
  marker = list(size = 4, opacity = 0.6)
) |> plotly::layout(
  title  = "Predictor collinearity check (interactive, zoomed to bulk cloud)",
  xaxis  = list(range = c(-4, 4)), yaxis  = list(range = c(-4, 4)),
  xaxis2 = list(range = c(-4, 4)), yaxis2 = list(range = c(-4, 4)),
  xaxis3 = list(range = c(-4, 4)), yaxis3 = list(range = c(-4, 4))
)

#---------------------------------------------------------------------------
# 16. BYM2 FIT IN R-INLA ---------------------------------------------------
#---------------------------------------------------------------------------
# Binomial model: long commuters out of total commuters, BYM2 spatial random effect

model_mismatch <- inla(
  long_commute_count ~ local_accessibility_z + regional_accessibility_z +
    jobs_housing_balance_z +
    f(id_spatial, model = "bym2", graph = g, scale.model = TRUE),
  family = "binomial",
  Ntrials = model_data$total_commuters,
  data = model_data,
  control.compute = list(dic = TRUE, waic = TRUE, config = TRUE),
  control.predictor = list(compute = TRUE, link =1)
)


summary(model_mismatch)

#---------------------------------------------------------------------------
# 17. MODEL OUTPUTS: FITTED VALUES AND FIXED EFFECTS -----------------------
#---------------------------------------------------------------------------

# 17.1 Fitted probabilities and observed rates per tract -------------------
model_data$fitted_prob_mismatch <- model_mismatch$summary.fitted.values$mean
model_data$observed_rate        <- model_data$long_commute_count / model_data$total_commuters

# 17.2 Covariate effects on the odds scale, with 95% credible intervals ----

fixed_effects <- model_mismatch$summary.fixed |>
  as.data.frame() |>
  tibble::rownames_to_column("term") |>
  mutate(
    odds_ratio = exp(mean),
    or_lower   = exp(`0.025quant`),
    or_upper   = exp(`0.975quant`)
  )
print(fixed_effects)


#---------------------------------------------------------------------------
# 18. ACCESSIBILITY EQUITY OF DISTRIBUTION USING GINI ----------------------
#---------------------------------------------------------------------------

gini_local    <- ineq::Gini(model_data$local_accessibility)
gini_regional <- ineq::Gini(model_data$regional_accessibility)
gini_job_housing <- ineq::Gini(model_data$jobs_housing_balance)
gini_gap      <- gini_regional - gini_local

message("Gini (local_accessibility): ",    round(gini_local, 3))
message("Gini (regional_accessibility): ", round(gini_regional, 3))
message("Gini (Job_housing_balance): ", round(gini_job_housing, 3))
message("Gini gap (regional - local): ", round(gini_gap, 3))

#---------------------------------------------------------------------------
# 19. SAVE MODEL OUTPUTS ---------------------------------------------------
#---------------------------------------------------------------------------

write.csv(model_data, "chicago_tract_model_data.csv", row.names = FALSE)

#---------------------------------------------------------------------------
# 20. VISUALIZATION: MAPS, CHARTS AND GRAPHS -------------------------------
#---------------------------------------------------------------------------

# 20.1 Color ramp and chart theme ------------------------------------------
flux_blue   <- RColorBrewer::brewer.pal(9, "Blues")[7]
flux_yellow <- RColorBrewer::brewer.pal(9, "YlOrBr")[3]
flux_orange <- RColorBrewer::brewer.pal(9, "Oranges")[8]
flux_ramp   <- grDevices::colorRampPalette(c(flux_blue, flux_yellow))
flux_fill_alpha <- 0.6
theme_flux_map <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(family = "Flux Architect", hjust = 0.5,
                                     size = base_size + 5),
      plot.subtitle   = element_text(hjust = 0.5, size = base_size - 1,
                                     color = "grey40"),
      panel.grid      = element_line(linetype = "dashed", color = "grey70",
                                     linewidth = 0.25),
      legend.position = "right"
    )
}

# 20.2 Model calibration scatter plot (fitted vs observed) -----------------
p_calibration <- ggplot(model_data, aes(x = fitted_prob_mismatch, y = observed_rate)) +
  geom_point(color = flux_blue, alpha = 0.5, size = 1.4) +
  geom_abline(slope = 1, intercept = 0, color = "grey40",
              linetype = "dashed", linewidth = 0.7) +
  coord_equal() +
  labs(title = "Calibration: fitted vs. observed long-commute rate",
       subtitle = "Dashed line = perfect agreement between model and data",
       x = "Fitted P(long commute)", y = "Observed long-commute rate") +
  theme_flux_map()

print(p_calibration)

# 20.3 Observed vs fitted maps, side by side -------------------------------
map_data <- tracts_model |>
  left_join(
    model_data |> select(GEOID, fitted_prob_mismatch, observed_rate),
    by = "GEOID"
  )

# 20.3.1 Shared natural-breaks classes for both maps
map_color_at <- NULL    # edit to fix the breaks by hand
n_classes    <- 7       # number of natural-breaks classes

if (is.null(map_color_at)) {
  map_color_at <- classInt::classIntervals(
    c(map_data$observed_rate, map_data$fitted_prob_mismatch),
    n = n_classes, style = "fisher"
  )$brks
}

# 20.3.2 Hover labels
map_data_mv <- map_data |>
  mutate(
    hover_observed = sprintf("%s: observed %.1f%%", GEOID, observed_rate * 100),
    hover_fitted    = sprintf("%s: fitted %.1f%%", GEOID, fitted_prob_mismatch * 100)
  )

# 20.3.3 Observed and fitted map layers
m_observed <- mapview::mapview(
  map_data_mv, zcol = "observed_rate", map.types = "Esri.WorldGrayCanvas",
  col.regions = flux_ramp, at = map_color_at,
  label = map_data_mv$hover_observed,
  layer.name = "Observed Long Commute Rate"
)
m_fitted <- mapview::mapview(
  map_data_mv, zcol = "fitted_prob_mismatch", map.types = "Esri.WorldGrayCanvas",
  col.regions = flux_ramp, at = map_color_at,
  label = map_data_mv$hover_fitted,
  layer.name = "Fitted P(Long Commute)"
)

# 20.3.4 Synchronized side-by-side view
leafsync::sync(m_observed, m_fitted)


# 20.4 Posterior density curves for fixed effects --------------------------

# 20.4.1 Plot one posterior with its 95% credible interval shaded
plot_posterior <- function(term_name) {
  post_marg <- model_mismatch$marginals.fixed[[term_name]]
  post_df   <- as.data.frame(INLA::inla.smarginal(post_marg))
  
  ci <- fixed_effects[fixed_effects$term == term_name, c("0.025quant", "0.975quant")]
  
  ggplot() +
    geom_ribbon(data = post_df |> filter(x >= ci[[1]], x <= ci[[2]]),
                aes(x = x, ymin = 0, ymax = y), fill = flux_blue, alpha = flux_fill_alpha) +
    geom_line(data = post_df, aes(x = x, y = y), color = flux_blue, linewidth = 0.9) +
    geom_vline(xintercept = 0, color = "grey50", linetype = "dashed", linewidth = 0.4) +
    labs(title = term_name,
         subtitle = "Shaded = 95% credible interval",
         x = "Log-odds coefficient", y = "Density") +
    theme_flux_map(base_size = 10)
}

# 20.4.2 One panel per covariate, in a single row
posterior_plots <- lapply(
  c("local_accessibility_z", "regional_accessibility_z", "jobs_housing_balance_z"),
  plot_posterior
)
print(patchwork::wrap_plots(posterior_plots, nrow = 1))

# 20.5 Jobs-housing balance bands with IQR outliers outlined ---------------

# 20.5.1 IQR fences for outlier detection
jhb_iqr_multiplier <- 1.5
jhb_q1  <- quantile(model_data$jobs_housing_balance, 0.25, na.rm = TRUE)
jhb_q3  <- quantile(model_data$jobs_housing_balance, 0.75, na.rm = TRUE)
jhb_iqr <- jhb_q3 - jhb_q1
jhb_lower_fence <- jhb_q1 - jhb_iqr_multiplier * jhb_iqr
jhb_upper_fence <- jhb_q3 + jhb_iqr_multiplier * jhb_iqr

# 20.5.2 Band each tract (housing-rich / balanced / jobs-rich) and flag outliers
map_data_jhb <- tracts_model |>
  left_join(
    model_data |>
      mutate(
        jhb_band = cut(jobs_housing_balance,
                       breaks = c(-Inf, 0.8, 1.2, Inf),
                       labels = c("< 0.8 (housing-rich)",
                                  "0.8-1.2 (balanced)",
                                  "> 1.2 (jobs-rich)")),
        jhb_outlier = jobs_housing_balance < jhb_lower_fence |
          jobs_housing_balance > jhb_upper_fence
      ) |>
      select(GEOID, jhb_band, jhb_outlier),
    by = "GEOID"
  )

# 20.5.3 Map
p_jhb <- ggplot(map_data_jhb) +
  geom_sf(aes(fill = jhb_band), color = "grey50",
          linetype = "dashed", linewidth = 0.1, alpha = flux_fill_alpha) +
  geom_sf(data = filter(map_data_jhb, jhb_outlier),
          fill = NA, color = flux_orange, linewidth = 0.6) +
  scale_fill_manual(values = flux_ramp(3), name = "Jobs-housing Balance",
                    na.value = "grey85") +
  labs(title = "Jobs-housing balance",
       subtitle = paste0("Dark Orange Outline = Statistical Outlier (outside Q1/Q3 ± ",
                         jhb_iqr_multiplier, "x IQR)")) +
  theme_flux_map()

print(p_jhb)

# 20.6 Local and regional accessibility maps -------------------------------

# 20.6.1 Map function: natural-breaks classes for one accessibility variable
n_access_classes <- 6
make_access_map <- function(var_name, title) {
  values <- model_data[[var_name]]
  breaks <- classInt::classIntervals(values, n = n_access_classes, style = "fisher")$brks
  labels <- paste(scales::comma(head(breaks, -1), accuracy = 1),
                  scales::comma(tail(breaks, -1), accuracy = 1),
                  sep = " - ")
  colors <- flux_ramp(length(labels))
  names(colors) <- labels
  
  map_data_var <- tracts_model |>
    left_join(
      model_data |>
        mutate(access_class = cut(.data[[var_name]], breaks = breaks,
                                  labels = labels, include.lowest = TRUE)) |>
        select(GEOID, access_class),
      by = "GEOID"
    )
  
  ggplot(map_data_var) +
    geom_sf(aes(fill = access_class), color = "grey50",
            linetype = "dashed", linewidth = 0.1) +
    scale_fill_manual(values = colors, name = "Jobs Reachable\n(own natural breaks)",
                      na.value = "grey85", drop = FALSE) +
    labs(title = title) +
    theme_flux_map()
}

# 20.6.2 Build and print both maps
p_local_access    <- make_access_map("local_accessibility", "Local accessibility")
p_regional_access <- make_access_map("regional_accessibility", "Regional accessibility")

print(p_local_access)
print(p_regional_access)


# 20.7 Neighbor structure and connectivity graph ---------------------------

# 20.7.1 Pick the focus tract (iso_origin_geoid if defined, else the first tract)
zoom_geoid <- if (exists("iso_origin_geoid")) iso_origin_geoid else tracts_model$GEOID[1]
zoom_idx   <- which(tracts_model$GEOID == zoom_geoid)
stopifnot(length(zoom_idx) == 1)

# 20.7.2 Full-region neighbor graph drawn over tract outlines
coords_fit <- suppressMessages(sf::st_coordinates(sf::st_centroid(tracts_model)))

plot(sf::st_geometry(tracts_model), col = "grey95", border = "grey70", lty = "dashed")
plot(nb_prelim, coords_fit, add = TRUE, col = flux_blue, points = FALSE, lwd = 0.6)
title(main = "Queen-contiguity Neighbor Graph (nb, model_data scope)",
      family = "Flux Architect")

# 20.7.3 Neighbors of the focus tract (stop if it has none)
neighbor_idx <- nb_prelim[[zoom_idx]]

if (identical(neighbor_idx, 0L)) {
  stop("zoom_geoid (", zoom_geoid, ") has no queen-contiguity neighbors in ",
       "nb pick a different zoom_geoid.")
}

# 20.7.4 Label tracts as focus area, neighbors, or other
tracts_model$neighbor_cat <- "other"
tracts_model$neighbor_cat[neighbor_idx] <- "neighbors"
tracts_model$neighbor_cat[zoom_idx]     <- "area"
tracts_model$neighbor_cat <- factor(tracts_model$neighbor_cat,
                                        levels = c("area", "neighbors", "other"))

# 20.7.5 Zoom window: focus tract plus neighbors, with a 20% buffer
zoom_bbox <- sf::st_bbox(tracts_model[c(zoom_idx, neighbor_idx), ])
buffer_x  <- (zoom_bbox["xmax"] - zoom_bbox["xmin"]) * 0.2
buffer_y  <- (zoom_bbox["ymax"] - zoom_bbox["ymin"]) * 0.2

# 20.7.6 Zoomed neighbor map
p_neighbor_zoom <- ggplot(tracts_model) +
  geom_sf(aes(fill = neighbor_cat), color = "grey50",
          linetype = "dashed", linewidth = 0.15, alpha = flux_fill_alpha) +
  scale_fill_manual(values = c(area = flux_orange, neighbors = flux_blue,
                               other = "grey90"),
                    name = "neighbors") +
  coord_sf(xlim = c(zoom_bbox["xmin"] - buffer_x, zoom_bbox["xmax"] + buffer_x),
           ylim = c(zoom_bbox["ymin"] - buffer_y, zoom_bbox["ymax"] + buffer_y)) +
  labs(title = paste0("Neighbors of ", zoom_geoid),
       subtitle = paste0(length(neighbor_idx), " queen-contiguity neighbor(s)")) +
  theme_flux_map()

print(p_neighbor_zoom)

#---------------------------------------------------------------------------
# END OF SCRIPT ------------------------------------------------------------
#---------------------------------------------------------------------------
