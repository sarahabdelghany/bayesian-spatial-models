#---------------------------------------------------------------------------
# THE ONLY PATH TO SET: the project folder. Put the full path of the folder that contains this script and the
# 'data' folder between the quotes. 
#---------------------------------------------------------------------------
dir_project <- "."   # "." works when R's working directory is this folder; otherwise give the full path

#---------------------------------------------------------------------------
# 1. SETUP -----------------------------------------------------------------
#---------------------------------------------------------------------------

# 1.1 Required CRAN packages -----------------------------------------------
Required_PKGS <- c(
  "arrow",         # reads the UGZ Parquet file 
  "sf",
  "terra",
  "exactextractr", 
  "dplyr",
  "tidyr",
  "tibble",
  "readr",
  "lubridate",
  "ggplot2",
  "patchwork",
  "fmesher",       
  "blockCV",       
  "scoringRules",  # CRPS
  "excursions",    
  "sysfonts",
  "showtext",
  "RColorBrewer",
  "DT",
  "sn"
)

# 1.2 Download timeout -----------------------------------------------------
# R's default internet timeout (60 s) is too short for the INLA installation
options(timeout = 7200)

# 1.3 Install any missing CRAN packages ------------------------------------
already_installed <- rownames(installed.packages())
cran_pkgs_needed  <- setdiff(Required_PKGS, already_installed)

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
library(arrow)
library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(tidyr)
library(tibble)
library(readr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(fmesher)
library(INLA)
library(blockCV)
library(scoringRules)
library(excursions)
library(sysfonts)
library(showtext)
library(RColorBrewer)
library(DT)

# 1.6 Folders, all taken from project_dir (top of the script) --------------------
dir_data    <- file.path(dir_project, "data")
if (!dir.exists(dir_data))
  stop("There is no 'data' folder in: ", dir_project,
       "\nCheck project_dir at the top of the script: it must be the folder that contains 'data'.", call. = FALSE)
message("Project folder: ", dir_project)

# 1.7 Custom font for plot titles --------------------------------------------
font_file <- list.files(c(dir_data, file.path(dir_data, "fonts")), pattern = "^Flux Architect.*\\.ttf$",
                        full.names = TRUE, ignore.case = TRUE)[1]
if (!is.na(font_file)) font_add(family = "Flux Architect", regular = font_file) else
  message("Font file 'Flux Architect Regular.ttf' not found in ", dir_data, ": titles use the default font")
showtext_auto()
font_family <- if (!is.na(font_file)) "Flux Architect" else "sans"   

#---------------------------------------------------------------------------
# 2. STUDY SETTINGS --------------------------------------------------------
#---------------------------------------------------------------------------

# 2.1 Folders --------------------------------------------------------------
dir_cache <- file.path(dir_data, "cache")      # slow intermediate results, reused on the next run
dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)

ugz_file       <- file.path(dir_data, "ugz_stadtklima_zuerich_temperaturmessungen_messnetz_meteoblue_2019-aktuell.parquet")
stations_file  <- file.path(dir_data, "Stations Location.csv")
av_2019_file   <- file.path(dir_data, "fb9122fa-cd3f-11f1-b4ab-005056a03901", "data", "data.gpkg")   
av_2020_file   <- file.path(dir_data, "526dbaff-cd41-11f1-9936-005056a03901", "data", "data.gpkg")   
canton_file    <- file.path(dir_data, "8b1ed7dbc8fb4bd7ba8022b810200bc6", "Amtliche_Vermessung_-_Datenmodell_ZH_-Standard-_-OGD", "DM01AVZH24LV95.gpkg")   # current state, exported
canton_layer   <- "Bodenbedeckung_BoFlaeche_Area"   
vhm_year       <- 2016  
vhm_file       <- paste0("/vsicurl/https://data.geo.admin.ch/ch.bafu.landesforstinventar-vegetationshoehenmodell/",
                         "landesforstinventar-vegetationshoehenmodell_", vhm_year,
                         "/landesforstinventar-vegetationshoehenmodell_", vhm_year, "_stereo_2056.tif")   
boundary_file  <- file.path(dir_data, "swissboundaries3d_2020-01_2056_5728.gpkg", "swissBOUNDARIES3D_1_5_LV95_LN02.gpkg")                  # swisstopo
reh_hourly_file <- file.path(dir_data, "ogd-smn_reh_h_historical_2020-2029.csv")      
sma_hourly_file <- file.path(dir_data, "ogd-smn_sma_h_historical_2020-2029.csv")
sma_daily_file  <- file.path(dir_data, "ogd-obs_sma_d_historical.csv")    # cloud cover
meteo_stations_file <- file.path(dir_data, "ogd-smn_meta_stations.csv")      

# 2.3 Tile downloads from link lists (only missing tiles are downloaded) ------
buildings_links <- file.path(dir_data, "swissbuildings3d_2019_zurich_links.txt")   
terrain_links   <- file.path(dir_data, "ch.swisstopo.swissalti3d-ieRIphpD.csv")
buildings_dir   <- file.path(dir_data, "buildings_2019")
terrain_dir     <- file.path(dir_data, "terrain_2m")

# 2.4 Response settings ----------------------------------------------------
summer          <- 2020              # primary summer
night_hours     <- c(22, 23, 0:5)    # 22:00-06:00 local time 
min_valid_share <- 0.8               # a night counts if >= 80% of its values are valid 
min_night_share <- 0.8               # station rule A: valid on >= 80% of nights 
station_rule    <- "A"               
ref_station     <- "reh"             # run the whole script once with "reh" and once with "sma"; both results are reported.

clear_calm_only <- FALSE             # TRUE = sensitivity run on clear and calm nights only
wind_max        <- 2                 # m/s, night-mean wind at SMA
cloud_max       <- 20                # %, daily mean cloud cover at SMA

# 2.5 Covariate settings ---------------------------------------------------
radii_main <- c(buildings = 250, sealed = 500, garden = 25, water = 150,
                forest = 1000, agri = 750, vh = 150, bheight = 150)
radii <- radii_main   
edge_option <- "canton_outside"      
survey_edition <- 2019              
survey_file    <- if (survey_edition == 2019) av_2019_file else av_2020_file

# 2.6 Cache: compute a slow step once, then read it back -------------------------
# Delete the cache folder (or one file in it) to force a step to be recomputed.
cached_rds <- function(name, compute) {
  file <- file.path(dir_cache, name)
  if (file.exists(file)) return(readRDS(file))
  result <- compute()
  saveRDS(result, file)
  result
}
cached_raster <- function(name, compute) {   # terra rasters are saved as GeoTIFF, not .rds
  file <- file.path(dir_cache, name)
  if (!file.exists(file)) terra::writeRaster(compute(), file, overwrite = TRUE)
  terra::rast(file)
}

# 2.7 Planning thresholds -------------------------------------------------
thresholds <- c(1, 2)

# 2.8 Input check, run label and output folder ---------------------------------
# All input files must be in the data folder; missing ones are listed before anything slow starts
needed_inputs <- c(ugz_file, stations_file, boundary_file, reh_hourly_file, sma_hourly_file, meteo_stations_file,
                   survey_file, canton_file, buildings_links, terrain_links,
                   if (clear_calm_only) sma_daily_file)   
missing_inputs <- needed_inputs[!file.exists(needed_inputs) | dir.exists(needed_inputs)]   
if (length(missing_inputs) > 0)
  stop("These input files are not in the data folder (", dir_data, "). Put them there, or correct the file names ",
       "in section 2.2:\n  ", paste(sub(paste0("^", dir_data, "/"), "", missing_inputs), collapse = "\n  "), call. = FALSE)

# The run label is built from the settings that differ from the main run, 
changes <- c(if (clear_calm_only)                   "clear_calm",
             if (station_rule != "A")               paste0("rule", station_rule),
             if (!isTRUE(all.equal(radii, radii_main))) "other_radii",
             if (survey_edition != 2019)            paste0("survey", survey_edition),
             if (vhm_year != 2016)                  paste0("vhm", vhm_year),
             if (edge_option != "canton_outside")   edge_option)
run_id  <- paste(c(ref_station, if (length(changes) == 0) "main" else changes), collapse = "_")
dir_out <- file.path(dir_project, "output", run_id)
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
message("Run: ", run_id, " | outputs: ", dir_out)
run_refits <- length(changes) == 0

#---------------------------------------------------------------------------
# 3. DATA ACQUISITION: UGZ STATIONS ----------------------------------------
#---------------------------------------------------------------------------

# 3.1 Read station locations -----------------------------------------------
stations <- readr::read_csv(stations_file, col_types = readr::cols(.default = "c")) |>
  mutate(E = as.numeric(EKoord), N = as.numeric(NKoord)) |>
  filter(!is.na(E)) |>
  sf::st_as_sf(coords = c("E", "N"), crs = 2056, remove = FALSE)
message(nrow(stations), " stations with LV95 coordinates.")

# 3.2 Duplicate and near-duplicate stations (CrowdQC level M1, Napoly et al. 2018) ---
dist_matrix <- sf::st_distance(stations)
diag(dist_matrix) <- NA
nn_dist_m <- apply(dist_matrix, 1, min, na.rm = TRUE)
message("Nearest-neighbour distance (m): median ", round(median(nn_dist_m)), ", minimum ", round(min(nn_dist_m)))
message("Stations closer than 50 m: ", paste(stations$locationID[nn_dist_m < 50], collapse = ", "))


#---------------------------------------------------------------------------
# 4. DATA ACQUISITION: UGZ TEMPERATURES ------------------------------------
#---------------------------------------------------------------------------
# 4.1 Open the Parquet file ------------------------------------------------
ugz_data <- arrow::open_dataset(ugz_file)
print(ugz_data$schema)

# 4.2 Quality-control flags --------------------------------------------------
print(ugz_data |> count(parameter) |> collect())
print(ugz_data |> count(qc_flag, rc_flag) |> collect())
message(ugz_data |> filter(qc_flag == 0, is.na(value)) |> count() |> collect() |> pull(n),
        " records have qc_flag 0 but no value.")

# 4.3 Stations with data but no coordinates ----------------------------------
ugz_ids <- ugz_data |> distinct(locationID) |> collect() |> pull(locationID)
message("Stations without coordinates: ", paste(setdiff(ugz_ids, stations$locationID), collapse = ", "))

#---------------------------------------------------------------------------
# 5. DATA ACQUISITION: CITY BOUNDARY (swissBOUNDARIES3D, January 2020) -----
#---------------------------------------------------------------------------
# 5.1 Read the municipality layer and keep Zurich ----------------------------
sf::st_layers(boundary_file)
municipalities <- sf::st_read(boundary_file, layer = "tlm_hoheitsgebiet", quiet = TRUE)

city <- municipalities |>
  filter(name == "Z\u00fcrich") |>
  sf::st_zm() |>
  sf::st_union() |>
  sf::st_as_sf()
message("City area: ", round(as.numeric(sf::st_area(city)) / 1e6, 1), " km2")

# 5.2 Covariate extent: city plus the largest buffer radius ------------------
covariate_area <- sf::st_buffer(city, max(radii))

#---------------------------------------------------------------------------
# 6. DATA ACQUISITION: METEOSWISS REFERENCE STATIONS -----------------------
#---------------------------------------------------------------------------

# 6.1 Candidates REH (Zürich / Affoltern) and SMA (Zürich / Fluntern) 
ref_stations <- readr::read_delim(meteo_stations_file, delim = ";") |>
  filter(station_abbr %in% c("REH", "SMA")) |>
  mutate(station = tolower(station_abbr)) |>
  sf::st_as_sf(coords = c("station_coordinates_lv95_east", "station_coordinates_lv95_north"), crs = 2056)
print(ref_stations[, c("station", "station_name", "station_height_masl")])
stopifnot(nrow(ref_stations) == 2)

# 6.2 Hourly temperature and wind (both stations), daily cloud cover (SMA) -----
read_meteo <- function(file) readr::read_delim(file, delim = ";", col_types = readr::cols(.default = "c"))
meteo_hourly <- bind_rows(read_meteo(reh_hourly_file), read_meteo(sma_hourly_file))


# 6.3 Check the expected columns exist ---------------------------------------
stopifnot(all(c("station_abbr", "reference_timestamp", "tre200h0", "fkl010h0") %in% names(meteo_hourly)))
print(head(meteo_hourly$reference_timestamp))   

#---------------------------------------------------------------------------
# 7. RESPONSE VARIABLE: MEAN NIGHTLY DIFFERENCE TO THE REFERENCE -----------
#---------------------------------------------------------------------------

# 7.1 Night window on the MeteoSwiss data -----------------------------------
# A night belongs to the date it starts (22:00-06:00 -> shift the clock back 12 h)
night_date <- function(time_local) as_date(time_local - hours(12))

meteo_hourly <- meteo_hourly |>
  mutate(time_local = with_tz(dmy_hm(reference_timestamp, tz = "UTC"), "Europe/Zurich") - hours(1),   
         station    = tolower(station_abbr),
         night      = night_date(time_local),
         temp       = as.numeric(tre200h0),
         wind       = as.numeric(fkl010h0)) |>
  filter(hour(time_local) %in% night_hours, year(night) == summer, month(night) %in% 6:8)

# 7.2 Nights used -------------------------------------------------------------
# Main analysis: all summer nights (Burger et al. 2022)
nights_used <- sort(unique(meteo_hourly$night))

# Sensitivity only (clear_calm_only <- TRUE): night-mean wind at SMA < wind_max and daily cloud cover at SMA < cloud_max 
if (clear_calm_only) {
  meteo_daily <- read_meteo(sma_daily_file)
  stopifnot(all(c("reference_timestamp", "nto000d0") %in% names(meteo_daily)))
  nights <- meteo_hourly |>
    filter(station == "sma") |>
    group_by(night) |>
    summarise(wind = mean(wind, na.rm = TRUE), .groups = "drop") |>
    left_join(meteo_daily |> transmute(night = as_date(dmy_hm(reference_timestamp, tz = "UTC")),
                                       cloud = as.numeric(nto000d0)),
              by = "night")
  nights_used <- nights$night[nights$wind < wind_max & nights$cloud < cloud_max & !is.na(nights$cloud)]
}
message(length(nights_used), " nights used.")

# 7.3 Valid UGZ night values on the nights used ----------------------------
ugz_summer <- cached_rds(paste0("ugz_nights_", summer, "_interval_start.rds"), function() {   
  ugz_data |>
    filter(parameter == "T", qc_flag == 0, !is.na(value),
           timestamp >= paste0(summer, "-05-31"), timestamp < paste0(summer, "-09-02")) |>
    collect() |>
    mutate(time_local = with_tz(ymd_hms(timestamp), "Europe/Zurich") - minutes(15),   
           night      = night_date(time_local)) |>
    filter(hour(time_local) %in% night_hours)
})

ugz_nights <- ugz_summer |>
  filter(night %in% nights_used)
stopifnot(all(ugz_nights$rc_flag == 0))

# 7.4 Night means, keeping nights with >= 80% valid values -------------------
# Recording interval taken from the data (most common gap between readings)
interval_min    <- as.numeric(names(which.max(table(as.numeric(diff(sort(unique(ugz_summer$time_local))), units = "mins")))))
values_per_hour <- 60 / interval_min
message("Recording interval: ", interval_min, " min (", values_per_hour, " values per hour)")

station_nights <- ugz_nights |>
  group_by(locationID, night) |>
  summarise(temp = mean(value), valid_share = n() / (length(night_hours) * values_per_hour), .groups = "drop") |>
  filter(valid_share >= min_valid_share)

ref_nights <- meteo_hourly |>
  filter(station == ref_station, night %in% nights_used) |>
  group_by(night) |>
  summarise(temp_ref = mean(temp, na.rm = TRUE), valid_share = sum(!is.na(temp)) / length(night_hours), .groups = "drop") |>
  filter(valid_share >= min_valid_share)

# UGZ: nights dropped per station because fewer than 80% of values were present
ugz_dropped <- ugz_nights |>
  distinct(locationID, night) |>
  count(locationID, name = "nights_with_data") |>
  left_join(count(station_nights, locationID, name = "nights_kept"), by = "locationID") |>
  mutate(nights_kept = coalesce(nights_kept, 0L),
         dropped     = length(nights_used) - nights_kept)
print(arrange(ugz_dropped, desc(dropped)), n = Inf)

# 7.5 Station inclusion: rule A or rule B (step 1.6) --------------------------
# One count used everywhere: valid nights per station, counted on the reference's valid nights.

n_nights_total <- nrow(ref_nights)
nights_per_station <- stations |>
  select(locationID) |>
  filter(locationID %in% ugz_nights$locationID) |>
  left_join(count(filter(station_nights, night %in% ref_nights$night), locationID, name = "n_nights"),
            by = "locationID") |>
  mutate(n_nights = coalesce(n_nights, 0L),
         dropped  = n_nights_total - n_nights,
         rule_A   = n_nights >= min_night_share * n_nights_total,
         rule_B   = n_nights == n_nights_total)
print(arrange(sf::st_drop_geometry(nights_per_station), n_nights), n = Inf)
message(nrow(nights_per_station), " stations with data, ", n_nights_total, " nights: rule A keeps ",
        sum(nights_per_station$rule_A), ", rule B keeps ", sum(nights_per_station$rule_B))

stopifnot(station_rule %in% c("A", "B"))
kept_stations <- nights_per_station$locationID[if (station_rule == "A") nights_per_station$rule_A else nights_per_station$rule_B]

# 7.7 Summer mean of the nightly differences  -------------------------------------
response <- station_nights |>
  filter(locationID %in% kept_stations) |>
  inner_join(ref_nights |> select(night, temp_ref), by = "night") |>
  mutate(diff = temp - temp_ref) |>
  group_by(locationID) |>
  summarise(y = mean(diff), .groups = "drop")
datatable(response, options = list(pageLength = 5))

# 7.8 Attach the response and km coordinates to the stations  --------------------
stations <- stations |>
  inner_join(response, by = "locationID") |>
  mutate(x_km = sf::st_coordinates(geometry)[, 1] / 1000,
         y_km = sf::st_coordinates(geometry)[, 2] / 1000)


#---------------------------------------------------------------------------
# 8. COVARIATE 1: LAND-COVER SHARES FROM THE CITY SURVEY -------------------
#---------------------------------------------------------------------------
# Six groups as in Burger et al. 2021 and 2022.(all 36 classes of the 2019 edition).
land_cover_lookup <- tibble::tribble(
  ~art_txt,                                                ~group,
  "Gebaeude.Gastgewerbe",                                  "buildings",
  "Gebaeude.Handel",                                       "buildings",
  "Gebaeude.Industrie_Gewerbe",                            "buildings",
  "Gebaeude.Land_Forstwirtschaft_Gaertnerei",              "buildings",
  "Gebaeude.Nebengebaeude",                                "buildings",
  "Gebaeude.Verkehr",                                      "buildings",
  "Gebaeude.Verwaltung",                                   "buildings",
  "Gebaeude.Wohngebaeude",                                 "buildings",
  "befestigt.Bahn",                                        "sealed",
  "befestigt.Flugplatz",                                   "sealed",
  "befestigt.Strasse_Weg.Landwirtschaftsstrasse",          "sealed",
  "befestigt.Strasse_Weg.Strasse",                         "sealed",
  "befestigt.Strasse_Weg.Velo_Fussweg",                    "sealed",
  "befestigt.Strasse_Weg.Waldstrasse",                     "sealed",
  "befestigt.Trottoir",                                    "sealed",
  "befestigt.Verkehrsinsel",                               "sealed",
  "befestigt.Wasserbecken",                                "sealed",   
  "befestigt.uebrige_befestigte.Hausumschwung",            "sealed",
  "befestigt.uebrige_befestigte.Parkplatz",                "sealed",
  "befestigt.uebrige_befestigte.Sportanlage",              "sealed",
  "befestigt.uebrige_befestigte.andere_befestigte",        "sealed",
  "humusiert.Gartenanlage.Friedhof",                       "garden",
  "humusiert.Gartenanlage.Gartenanlage_Hausumschwung",     "garden",
  "humusiert.Gartenanlage.Parkanlage",                     "garden",
  "humusiert.Gartenanlage.Sportanlage",                    "garden",
  "Gewaesser.fliessendes",                                 "water",
  "Gewaesser.stehendes",                                   "water",
  "Gewaesser.Schilfguertel",                               "water",    
  "bestockt.geschlossener_Wald",                           "forest",
  "bestockt.uebrige_bestockte",                            "forest",
  "humusiert.Acker_Wiese_Weide",                           "agri",
  "humusiert.Intensivkultur.Reben",                        "agri",
  "humusiert.Intensivkultur.uebrige_Intensivkultur",       "agri",
  "humusiert.Hoch_Flachmoor",                              "other",
  "humusiert.uebrige_humusierte.andere_humusierte",        "other",
  "humusiert.uebrige_humusierte.Verkehrsteilerflaeche",    "other",
  "vegetationslos.Geroell_Sand",                           "other",     
  "vegetationslos.Abbau_Deponie.Deponie",                  "other"     
)

# 8.2 Read the land-cover layer of one survey edition ------------------------
read_survey <- function(gpkg) {
  layer <- paste0("geoz_", survey_edition, ".av_bo_boflaeche_a")   
  sf::st_read(gpkg, layer = layer, quiet = TRUE, type = 6) |>   # type = 6: curved polygons -> MULTIPOLYGON
    sf::st_zm() |>
    sf::st_transform(2056) |>
    sf::st_make_valid() |>
    sf::st_collection_extract("POLYGON") |>
    sf::st_set_geometry("geometry") |>       # same geometry column name as the canton layer, so the two can be stacked
    left_join(land_cover_lookup, by = "art_txt")
}

read_canton <- function() {
  sf::st_read(canton_file, layer = canton_layer, quiet = TRUE, type = 6) |>   
    sf::st_zm() |>
    sf::st_transform(2056) |>
    sf::st_make_valid() |>
    sf::st_collection_extract("POLYGON") |>
    sf::st_set_geometry("geometry") |>     
    mutate(art_txt    = Art_TXT,
           status_txt = if_else(BBNachfuehrung_Gueltigkeit_TXT == "gueltig", "real", BBNachfuehrung_Gueltigkeit_TXT)) |>
    filter(!is.na(art_txt)) |>             
    left_join(land_cover_lookup, by = "art_txt")
}

survey <- cached_rds(paste0("survey_", survey_edition, "_", edge_option, ".rds"), function() {
  canton <- read_canton()
  if (edge_option == "canton_all") return(canton)             
  outside <- sf::st_difference(canton, sf::st_union(city))    
  bind_rows(read_survey(survey_file), select(outside, all_of(c("art_txt", "status_txt", "group"))))
})

stopifnot(all(survey$status_txt == "real"),
          !anyNA(survey$group))          
print(survey |> mutate(km2 = as.numeric(sf::st_area(survey)) / 1e6) |> sf::st_drop_geometry() |>
        group_by(group) |> summarise(km2 = sum(km2)))

# 8.3 1 m class raster over the covariate area -------------------------------
class_raster <- cached_raster(paste0("class_raster_", survey_edition, "_", edge_option, ".tif"), function() {
  terra::rasterize(terra::vect(survey),
                   terra::rast(terra::ext(terra::vect(covariate_area)), resolution = 1, crs = "EPSG:2056"),
                   field = "group")
})


# 8.4 Circular buffer mean of a raster ---------------------------------------
# Missing data count as 0 in the share; coverage records how much of the buffer had data.
# has_data: share of each cell with data (default: 1 where x has a value, 0 where it is NA)
buffer_mean <- function(x, radius, has_data = !is.na(x)) {
  window <- terra::focalMat(x, radius, type = "circle")      
  list(share    = terra::focal(terra::subst(x, NA, 0), window, fun = "sum"),
       coverage = terra::focal(has_data, window, fun = "sum"))
}

# 8.5 Buffer share of one land-cover group -------------------------------------
# Cells of radius/10 (about 300 cells per circle) keep the moving window fast
land_cover_share <- function(group, radius) {
  name <- paste0(group, "_", radius, "m_", survey_edition, "_", edge_option)
  share_file    <- file.path(dir_cache, paste0(name, "_share.tif"))
  coverage_file <- file.path(dir_cache, paste0(name, "_coverage.tif"))
  if (!file.exists(share_file) || !file.exists(coverage_file)) {
    cell_factor <- max(2, round(radius / 10))
    fraction <- terra::aggregate(class_raster == group, fact = cell_factor, fun = "mean", na.rm = TRUE)
    covered  <- terra::aggregate(!is.na(class_raster), fact = cell_factor, fun = "mean")
    fraction <- fraction * covered
    fraction[covered == 0] <- NA
    result <- buffer_mean(fraction, radius, covered)   
    terra::writeRaster(result$share,    share_file,    overwrite = TRUE)
    terra::writeRaster(result$coverage, coverage_file, overwrite = TRUE)
  }
  list(share = terra::rast(share_file), coverage = terra::rast(coverage_file))
}

land_cover_groups <- c("buildings", "sealed", "garden", "water", "forest", "agri")
land_cover <- lapply(land_cover_groups, function(g) land_cover_share(g, radii[[g]]))
names(land_cover) <- land_cover_groups

# 8.6 Check the moving-window shares against exact circles at the stations (all six groups) ---
# Exact share = group area in the true circle / circle area, so missing land counts as 0, as in the script
share_check <- bind_rows(lapply(land_cover_groups, function(g) {
  exact  <- exactextractr::exact_extract(class_raster == g, sf::st_buffer(stations, radii[[g]]), "sum") /
    (pi * radii[[g]]^2)
  window <- terra::extract(land_cover[[g]]$share, terra::vect(stations), ID = FALSE)[[1]]
  tibble(group = g, radius = radii[[g]],
         mean_diff_pp    = round(100 * mean(window - exact), 2),        # systematic offset
         max_abs_diff_pp = round(100 * max(abs(window - exact)), 2),    # worst station
         sd_exact_pp     = round(100 * sd(exact), 2))                   # spread across stations, for scale
}))
print(share_check)

#---------------------------------------------------------------------------
# 9. COVARIATE 2: VEGETATION HEIGHT (WSL VHM 2020, mean in 150 m) ---------
#---------------------------------------------------------------------------

# 9.1 Crop to the covariate area ---------------------------------------------
vhm <- terra::rast(vhm_file)
vhm <- terra::crop(vhm, terra::project(terra::vect(covariate_area), terra::crs(vhm)))
print(terra::global(vhm, c("min", "max", "isNA"), na.rm = TRUE)) 

# 9.2 Mean vegetation height within 150 m, exact ------------------------------------
mean_vegetation_height <- function(points) {
  exactextractr::exact_extract(vhm, sf::st_buffer(points, radii[["vh"]]), "sum", progress = FALSE) /
    (pi * radii[["vh"]]^2)
}


#---------------------------------------------------------------------------
# 10. COVARIATE 3: MEAN BUILDING HEIGHT (swissBUILDINGS3D 3.0, 150 m) ------
#---------------------------------------------------------------------------
# 10.1 Download the 2019 tiles from the link list (only the missing ones) and unzip ---
dir.create(buildings_dir, showWarnings = FALSE)
for (u in readLines(buildings_links)) {
  zip_file <- file.path(buildings_dir, basename(u))
  if (!file.exists(zip_file)) {
    download.file(u, zip_file, mode = "wb")   # "wb": binary, needed on Windows
    unzip(zip_file, exdir = buildings_dir)
  }
}
building_tiles <- list.files(buildings_dir, pattern = "\\.gdb$", full.names = TRUE, recursive = TRUE, include.dirs = TRUE)
message(length(building_tiles), " building tiles found.")

# 10.2 Height and position of each building ----------------------------------------
buildings <- cached_rds("buildings_2019.rds", function() bind_rows(lapply(building_tiles, function(gdb) {
  tin    <- sf::st_geometry(sf::st_read(gdb, layer = "Building_solid", quiet = TRUE))     # 3D TIN with Z
  z      <- sapply(seq_along(tin), function(i) as.numeric(sf::st_z_range(tin[i])))        # rows: zmin, zmax
  solids <- sf::st_read(gdb, layer = "Building_solid", quiet = TRUE, type = 6)           
  stopifnot(length(tin) == nrow(solids))
  solids |>
    mutate(height = z[2, ] - z[1, ]) |>
    sf::st_zm() |>
    sf::st_set_agr("constant") |>     
    sf::st_centroid() |>
    select(height, HERKUNFT_JAHR, REVISION_JAHR)
})))

message(sum(is.na(buildings$height)), " of ", nrow(buildings), " buildings without a height (solid without points); removed")
buildings <- filter(buildings, !is.na(height))

# 10.3 Survey year of the buildings inside the city ------------------------------
buildings_in_city <- buildings[lengths(sf::st_intersects(buildings, city)) > 0, ]
print(table(survey_year = buildings_in_city$HERKUNFT_JAHR))

# 10.4 Mean building height within 150 m, exact -----------------------------------
mean_building_height <- function(points) {
  near <- sf::st_is_within_distance(points, buildings, dist = radii[["bheight"]])
  sapply(near, function(i) if (length(i) == 0) 0 else mean(buildings$height[i]))
}

#---------------------------------------------------------------------------
# 11. COVARIATE 4: ALTITUDE DIFFERENCE TO THE REFERENCE (swissALTI3D) ------
#---------------------------------------------------------------------------
# 11.1 Download the terrain tiles from the exported link list (only the missing ones) ---
dir.create(terrain_dir, showWarnings = FALSE)
for (u in readLines(terrain_links)) {
  tif_file <- file.path(terrain_dir, basename(u))
  if (!file.exists(tif_file)) download.file(u, tif_file, mode = "wb")   # "wb": binary, needed on Windows
}

# 11.2 Terrain tiles joined into one virtual raster -------------------------------
terrain_tiles <- list.files(terrain_dir, pattern = "\\.tif$", full.names = TRUE)
message(length(terrain_tiles), " terrain tiles found.")
dem <- terra::vrt(terrain_tiles)

# 11.3 Altitude difference (Burger et al. 2022) and elevation check ---------------
alt_ref <- terra::extract(dem, terra::vect(filter(ref_stations, station == ref_station)), ID = FALSE)[[1]]
stations$alt <- terra::extract(dem, terra::vect(stations), ID = FALSE)[[1]]
stations$ad  <- stations$alt - alt_ref
message("Elevation check, station file vs swissALTI3D: median difference ",
        round(median(as.numeric(stations$masl) - stations$alt, na.rm = TRUE), 1), " m")


#---------------------------------------------------------------------------
# 12. BUFFER COVERAGE AT THE CITY EDGE -------------------------------------
#---------------------------------------------------------------------------

# 12.1 Share of each buffer with survey data --------------------------------------
coverage <- sapply(land_cover_groups, function(g)
  terra::extract(land_cover[[g]]$coverage, terra::vect(stations), ID = FALSE)[[1]])
coverage_table <- tibble(locationID = stations$locationID, as_tibble(round(100 * coverage)))
print(filter(coverage_table, if_any(-locationID, function(x) x < 99)))

# 12.2 Edge stations (used in a sensitivity run) -----------------------------------
edge_stations <- stations$locationID[lengths(sf::st_within(sf::st_buffer(stations, max(radii)), city)) == 0]

#---------------------------------------------------------------------------
# 13. ASSEMBLE MODEL DATA FRAME --------------------------------------------
#---------------------------------------------------------------------------

# 13.1 All covariate rasters, read at a set of points -----------------------------
covariate_rasters <- list(buildings = land_cover$buildings$share, sealed = land_cover$sealed$share,
                          garden = land_cover$garden$share,
                          water = land_cover$water$share, forest = land_cover$forest$share,
                          agri = land_cover$agri$share)
covariate_names <- c(names(covariate_rasters), "vh", "bheight", "ad")

extract_covariates <- function(points) {
  values <- as_tibble(lapply(covariate_rasters, function(r) terra::extract(r, terra::vect(points), ID = FALSE)[[1]]))
  values$vh      <- mean_vegetation_height(points)  
  values$bheight <- mean_building_height(points)    
  values
}

# 13.2 Station covariates ---------------------------------------------------------------
stations <- bind_cols(stations, extract_covariates(stations))
covariates_raw <- sf::st_drop_geometry(stations)[, covariate_names]

# 13.3 Standardise with the station means and SDs (step 2.6) ----------------------------
cov_mean <- sapply(covariates_raw, mean)
cov_sd   <- sapply(covariates_raw, sd)
standardise <- function(df) {
  for (v in covariate_names) df[[v]] <- (df[[v]] - cov_mean[[v]]) / cov_sd[[v]]
  df
}
model_data <- standardise(sf::st_drop_geometry(stations))
message("Final modeling frame: ", nrow(model_data), " stations.")

#---------------------------------------------------------------------------
# 14. COLLINEARITY CHECK ---------------------------------------------------
#---------------------------------------------------------------------------

# 14.1 Correlation matrix of the covariates ------------------------------------------
cor_matrix <- cor(covariates_raw)
print(round(cor_matrix, 2))
##|r| >= 0.7 between two covariates is flagged
high_r <- which(abs(cor_matrix) >= 0.7 & upper.tri(cor_matrix), arr.ind = TRUE)
print(data.frame(covariate_1 = rownames(cor_matrix)[high_r[, 1]], covariate_2 = colnames(cor_matrix)[high_r[, 2]],
                 r = round(cor_matrix[high_r], 2)))

# 14.2 Variance inflation factors ----------------------------------------------------
vif <- sapply(covariate_names, function(v) {
  r2 <- summary(lm(reformulate(setdiff(covariate_names, v), v), data = covariates_raw))$r.squared
  1 / (1 - r2)
})
print(round(vif, 2))
print(names(vif)[vif >= 10])   # VIF >= 10 flagged 

#---------------------------------------------------------------------------
# 15. M2: BAYESIAN SPDE MODEL IN R-INLA ------------------------------------
#---------------------------------------------------------------------------

# 15.1 Mesh -------------------------------------------------------------------------------
station_coords <- cbind(model_data$x_km, model_data$y_km)
mesh_edge <- c(0.2, 1)                                   # km
make_mesh <- function(max_edge) fmesher::fm_mesh_2d_inla(loc = station_coords, max.edge = max_edge, cutoff = 0.05)
mesh <- make_mesh(mesh_edge)
message("Mesh nodes: ", mesh$n)

# 15.2 SPDE model with R-INLA's default priors --------------------------------------------
spde <- inla.spde2.matern(mesh = mesh, alpha = 2, constr = TRUE)

# 15.3 Index set -------------------------------------------------------------------------------
indexs <- inla.spde.make.index("s", spde$n.spde)

# 15.4 Projection matrix for the stations -------------------------------------------------
A <- fmesher::fm_basis(mesh, loc = station_coords)

# 15.5 Prediction grid: 50 m cells inside the city, and its projection matrix ---------------
grid_points <- terra::rast(terra::ext(terra::vect(city)), resolution = 50, crs = "EPSG:2056", vals = 1) |>   
  terra::as.points() |>
  sf::st_as_sf() |>
  sf::st_filter(city)
grid_points$ad <- terra::extract(dem, terra::vect(grid_points), ID = FALSE)[[1]] - alt_ref
grid_cov_file  <- paste0("grid_covariates_", survey_edition, "_", edge_option, "_vhm", vhm_year, "_r",
                         paste(radii, collapse = "-"), ".rds")
grid_points    <- bind_cols(grid_points, cached_rds(grid_cov_file, function() extract_covariates(grid_points))) |>   
  mutate(x_km = sf::st_coordinates(geometry)[, 1] / 1000,
         y_km = sf::st_coordinates(geometry)[, 2] / 1000)
grid_data <- standardise(sf::st_drop_geometry(grid_points))   
Ap <- fmesher::fm_basis(mesh, loc = cbind(grid_data$x_km, grid_data$y_km))
message("Prediction grid: ", nrow(grid_data), " cells.")

# 15.6 Stack: estimation + prediction -------------------------------------------------------
make_stack <- function(df, A_est, new_df = NULL, A_pred = NULL, index = indexs, covs = covariate_names) {
  stk.e <- inla.stack(tag = "est",
                      data = list(y = df$y),
                      A = list(1, A_est),
                      effects = list(data.frame(b0 = 1, df[, covs]), s = index))
  if (is.null(new_df)) return(stk.e)
  stk.p <- inla.stack(tag = "pred",
                      data = list(y = rep(NA, nrow(new_df))),
                      A = list(1, A_pred),
                      effects = list(data.frame(b0 = 1, new_df[, covs]), s = index))
  inla.stack(stk.e, stk.p)
}
stk.full <- make_stack(model_data, A, grid_data, Ap)

# 15.7 Fit (step 3.7) -------------------------------------------------------------------------------
fit_m2 <- function(stk, spde_model = spde, covs = covariate_names) {
  formula_m2 <- as.formula(paste("y ~ 0 + b0 +", paste(covs, collapse = " + "), "+ f(s, model = spde_model)"))
  inla(formula_m2, family = "gaussian",
       data = inla.stack.data(stk),
       control.predictor = list(compute = TRUE, A = inla.stack.A(stk)),
       control.compute = list(return.marginals.predictor = TRUE,   # exceedance probabilities
                              config = TRUE))                      # joint excursion sets
}

# 15.8 Fit the main model -----------------------------------------------------------------------------
model_m2 <- fit_m2(stk.full)
summary(model_m2)
index_pred <- inla.stack.index(stk.full, tag = "pred")$data

#---------------------------------------------------------------------------
# 16. MODEL OUTPUTS --------------------------------------------------------
#---------------------------------------------------------------------------

# 16.1 Fixed effects of M2 ------------------------------------------------------------------
fixed_effects <- tibble(term = rownames(model_m2$summary.fixed), mean = model_m2$summary.fixed$mean,
                        lower = model_m2$summary.fixed$`0.025quant`, upper = model_m2$summary.fixed$`0.975quant`) |>
  filter(term != "b0")
print(fixed_effects)

# 16.2 Posterior range and field variance ------------------------------------------------
spde_result <- inla.spde.result(model_m2, "s", spde)
range_post    <- inla.zmarginal(spde_result$marginals.range.nominal[[1]], silent = TRUE)      # km
variance_post <- inla.zmarginal(spde_result$marginals.variance.nominal[[1]], silent = TRUE)   # K^2
print(rbind(range_km = unlist(range_post), variance_K2 = unlist(variance_post)))   # one row each

# Mesh checks against the fitted range 
range_km  <- range_post$mean
extension <- min(min(station_coords[, 1]) - min(mesh$loc[, 1]), max(mesh$loc[, 1]) - max(station_coords[, 1]),
                 min(station_coords[, 2]) - min(mesh$loc[, 2]), max(mesh$loc[, 2]) - max(station_coords[, 2]))
message("Range / inner max.edge: ", round(range_km / mesh_edge[1], 1), " (guidance: at least 5)")
message("Mesh reaches ", round(extension, 2), " km beyond the stations (guidance: at least the range, ",
        round(range_km, 2), " km); if not, set offset in make_mesh()")

# 16.3 Predictions on the city grid ----------------------------------------------------------
grid_data$pred_mean  <- model_m2$summary.fitted.values[index_pred, "mean"]
grid_data$pred_sd    <- model_m2$summary.fitted.values[index_pred, "sd"]
grid_data$pred_lower <- model_m2$summary.fitted.values[index_pred, "0.025quant"]
grid_data$pred_upper <- model_m2$summary.fitted.values[index_pred, "0.975quant"]

# 16.4 Exceedance probabilities ------------------------------------------------------------------
for (u in thresholds) {
  grid_data[[paste0("prob_above_", u)]] <- sapply(model_m2$marginals.fitted.values[index_pred],
                                                  function(marg) 1 - inla.pmarginal(q = u, marginal = marg))
}

# 16.5 Joint excursion sets ------------------------------------------------------------------
n_samples    <- 1000
post         <- inla.posterior.sample(n = n_samples, model_m2, seed = 2026)   
pred_rows    <- paste0("APredictor:", index_pred)                             
pred_samples <- sapply(post, function(smp) smp$latent[pred_rows, 1])         
rm(post)                                                                      
for (u in thresholds) {
  excursion <- excursions::excursions.mc(pred_samples, alpha = 0.05, u = u, type = ">")
  grid_data[[paste0("zone_above_", u)]] <- excursion$E   # 1 = in the joint set, 0 = not
}

# 16.6 Spatial field on the city grid (posterior mean and SD) ----------------------------
grid_data$field_mean <- as.vector(Ap %*% model_m2$summary.random$s$mean)
grid_data$field_sd   <- as.vector(Ap %*% model_m2$summary.random$s$sd)

#---------------------------------------------------------------------------
# 17. VALIDATION: SPATIAL BLOCK CROSS-VALIDATION ---------------------------
#---------------------------------------------------------------------------

# 17.1 Folds: blocks as wide as the posterior range of model -----------
block_size_m <- range_km * 1000   # km -> m (map units of EPSG:2056)
folds <- blockCV::cv_spatial(x = stations, k = 5, size = block_size_m, selection = "random",
                             iteration = 50, seed = 2026, progress = FALSE)
model_data$fold <- folds$folds_ids
station_dist <- as.matrix(dist(cbind(model_data$x_km, model_data$y_km)))
close_pairs  <- which(station_dist > 0 & station_dist < 0.05, arr.ind = TRUE)
stopifnot(all(model_data$fold[close_pairs[, 1]] == model_data$fold[close_pairs[, 2]]))
print(table(model_data$fold))   # stations per fold

# 17.2 Scores: MAE, RMSE, 95% coverage, CRPS -----------------------------------
score <- function(y, mu, sd) {
  tibble(MAE  = mean(abs(y - mu)),
         RMSE = sqrt(mean((y - mu)^2)),
         CP95 = mean(abs(y - mu) <= 1.96 * sd),
         CRPS = mean(scoringRules::crps_norm(y, mu, sd)),
         R2   = cor(y, mu)^2)
}

# 17.3 Predict each held-out fold --------------------------------------
cv_predictions <- bind_rows(lapply(sort(unique(model_data$fold)), function(k) {
  train <- model_data[model_data$fold != k, ]
  test  <- model_data[model_data$fold == k, ]
  stk   <- make_stack(train, fmesher::fm_basis(mesh, loc = cbind(train$x_km, train$y_km)),
                      test,  fmesher::fm_basis(mesh, loc = cbind(test$x_km,  test$y_km)))
  fit   <- fit_m2(stk)
  pred  <- fit$summary.fitted.values[inla.stack.index(stk, tag = "pred")$data, ]
    noise_var <- inla.emarginal(function(x) 1 / x,
                              fit$marginals.hyperpar[["Precision for the Gaussian observations"]])
  tibble(fold = k, locationID = test$locationID, y = test$y,
         mu = pred$mean, sd = sqrt(pred$sd^2 + noise_var))   
}))

cv_predictions$z <- (cv_predictions$y - cv_predictions$mu) / cv_predictions$sd

cv_scores <- bind_cols(score(cv_predictions$y, cv_predictions$mu, cv_predictions$sd),
                       tibble(bias = mean(cv_predictions$mu - cv_predictions$y),   
                              z_mean = mean(cv_predictions$z), z_sd = sd(cv_predictions$z)))
print(cv_scores)

#---------------------------------------------------------------------------
# 18. SENSITIVITY RUNS -----------------------------------------------------
#---------------------------------------------------------------------------

# 18.1 One refit with a single change, returning the fixed effects -------------------------
refit <- function(label, df = model_data, max_edge = mesh_edge, drop = NULL) {
  covs <- setdiff(covariate_names, drop)   # drop: a covariate left out in this run
  m <- if (identical(max_edge, mesh_edge)) mesh else make_mesh(max_edge)
  s <- inla.spde2.matern(mesh = m, alpha = 2, constr = TRUE)   # same SPDE settings as the main model (16.2)
  stk <- make_stack(df, fmesher::fm_basis(m, loc = cbind(df$x_km, df$y_km)),
                    index = inla.spde.make.index("s", s$n.spde), covs = covs)
  fx <- fit_m2(stk, spde_model = s, covs = covs)$summary.fixed
  tibble(run = label, term = rownames(fx), mean = fx$mean, lower = fx$`0.025quant`, upper = fx$`0.975quant`)
}

# 18.2 Runs ------------------------------------------------------------------------------------
if (run_refits) {
  sensitivity <- bind_rows(
    refit("main model"),
    refit("coarser mesh",          max_edge = c(0.4, 2)),
    refit("finer mesh",            max_edge = c(0.1, 1)),
    refit("without edge stations", df = filter(model_data, !locationID %in% edge_stations)),
    refit("without forest",        drop = "forest")
  )
} else message("Mesh, edge-station and without-forest refits skipped in this run (main run only).")


#---------------------------------------------------------------------------
# 19. SAVE MODEL OUTPUTS ---------------------------------------------------
#---------------------------------------------------------------------------

# 19.1 Files of this run: folder output/<run_id>/, names start with <run_id> (set in section 2.8)
write.csv(model_data,  file.path(dir_out, paste0(run_id, "_station_model_data.csv")), row.names = FALSE)
write.csv(cv_scores,   file.path(dir_out, paste0(run_id, "_cv_scores.csv")),          row.names = FALSE)
if (run_refits) write.csv(sensitivity, file.path(dir_out, paste0(run_id, "_sensitivity_runs.csv")), row.names = FALSE)
sf::st_write(bind_cols(grid_points["geometry"], grid_data), file.path(dir_out, paste0(run_id, "_prediction_grid.gpkg")),
             delete_dsn = TRUE, quiet = TRUE)


# 19.2 All runs in two files, for the sensitivity comparison 
fx_run <- tibble(run = run_id, n_stations = nrow(model_data), n_nights = length(nights_used),
                 term = rownames(model_m2$summary.fixed), mean = model_m2$summary.fixed$mean,
                 lower = model_m2$summary.fixed$`0.025quant`, upper = model_m2$summary.fixed$`0.975quant`)
summary_run <- bind_cols(tibble(run = run_id, n_stations = nrow(model_data), n_nights = length(nights_used),
                                range_km = range_post$mean),
                         cv_scores)
append_run <- function(new_rows, file) {
  old <- if (file.exists(file)) readr::read_csv(file, show_col_types = FALSE) |> filter(run != run_id) else NULL
  write.csv(bind_rows(old, new_rows), file, row.names = FALSE)
}
append_run(fx_run,      file.path(dir_project, "output", "all_runs_fixed_effects.csv"))
append_run(summary_run, file.path(dir_project, "output", "all_runs_summary.csv"))


#---------------------------------------------------------------------------
# 20. VISUALIZATION: MAPS, CHARTS AND GRAPHS -------------------------------
#---------------------------------------------------------------------------

# 20.0  File name = plot object. 
figures <- c(stations = "p_stations", rules = "p_rules", response_map = "p_response_map",
             response_vs_covariates = "p_response_vs_cov", correlation = "p_correlation",
             coefficients = "p_coefficients",
             representativeness = "p_representativeness", cv_folds = "p_folds", cv_predictions = "p_cv",
             sensitivity = "p_sensitivity", field = "p_field", prediction_lower = "p_pred_lower", prediction_mean = "p_pred_mean", prediction_upper = "p_pred_upper",
             prediction_sd = "p_prediction_sd", nights = "p_nights",
             setNames(paste0("p_exceedance_", thresholds), paste0("exceedance_", thresholds)))   # one per threshold
rm(list = intersect(unname(figures), ls()))

# 20.1 Color ramp and chart theme --------------------------------------------------------
flux_blue   <- RColorBrewer::brewer.pal(9, "Blues")[7]
flux_yellow <- RColorBrewer::brewer.pal(9, "YlOrBr")[3]
flux_orange <- RColorBrewer::brewer.pal(9, "Oranges")[8]
flux_ramp   <- grDevices::colorRampPalette(c(flux_blue, flux_yellow))   # blue = low / cooler, yellow = high / warmer
theme_flux_map <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text            = element_text(family = font_family),            # axis labels, legends, strips, subtitles
      plot.title      = element_text(family = font_family, hjust = 0.5, size = base_size + 5),
      plot.subtitle   = element_text(hjust = 0.5, size = base_size - 1, color = "grey40"),
      panel.grid      = element_line(linetype = "dashed", color = "grey70", linewidth = 0.25),
      legend.position = "right"
    )
}

# 20.2 Stations and reference candidates -----------------------------------------------
p_stations <- ggplot() +
  geom_sf(data = city, fill = "grey95", color = "grey50") +
  geom_sf(data = stations, color = flux_blue, size = 1.2) +
  geom_sf(data = ref_stations, shape = 24, fill = flux_yellow, color = flux_blue, size = 3.5) +
  geom_sf_text(data = ref_stations, aes(label = toupper(station)), nudge_y = 500, color = flux_blue) +
  labs(title = "UGZ stations and MeteoSwiss reference candidates", subtitle = "Triangles = REH and SMA") +
  theme_flux_map()
print(p_stations)

# Stations by inclusion rule (A: at least 80% of the nights, B: all nights)
p_rules <- nights_per_station |>
  mutate(rule = case_when(rule_B ~ "kept by A and B", rule_A ~ "kept by A only", TRUE ~ "dropped by both")) |>
  ggplot() +
  geom_sf(data = city, fill = "grey95", color = "grey50") +
  geom_sf(aes(color = rule), size = 0.9) +
  scale_color_manual(values = c(`kept by A and B` = flux_blue, `kept by A only` = flux_orange, `dropped by both` = "grey60")) +
  labs(title = paste("Station inclusion, summer", summer), color = NULL) +
  theme_flux_map()
print(p_rules)

# 20.3 Response: distribution, Q-Q plot and map ---------------------------------------------
p_response_hist <- ggplot(response, aes(y)) +
  geom_histogram(bins = 20, fill = flux_blue) +
  labs(title = "Response distribution", x = "Mean nightly difference to reference (K)") +
  theme_flux_map()
p_response_qq <- ggplot(response, aes(sample = y)) +
  stat_qq(color = flux_blue) + stat_qq_line() +
  labs(title = "Response Q-Q plot") +
  theme_flux_map()
p_response_map <- ggplot() +
  geom_sf(data = city, fill = "grey95", color = "grey50") +
  geom_sf(data = stations, aes(color = y), size = 2.5) +
  scale_color_gradientn(colors = flux_ramp(9), name = "K") +
  labs(title = "Response at the stations") +
  theme_flux_map()
print(p_response_hist + p_response_qq)
print(p_response_map)

# 20.4 Covariate maps (base-R terra plots) --------------------------------------------------
par(family = font_family)
for (v in names(covariate_rasters)) {
  plot(terra::mask(terra::crop(covariate_rasters[[v]], terra::vect(city)), terra::vect(city)),
       col = flux_ramp(50), main = paste(v, "in", radii[[v]], "m buffer"))
}
plot(grid_points["vh"],      pch = 15, cex = 0.3, pal = flux_ramp, main = "vh in 150 m (exact, 50 m grid)")
plot(grid_points["bheight"], pch = 15, cex = 0.3, pal = flux_ramp, main = "bheight in 150 m (exact, 50 m grid)")
plot(terra::mask(terra::crop(dem, terra::vect(city)), terra::vect(city)) - alt_ref,
     col = flux_ramp(50), main = "Altitude difference to the reference (m)")

# 20.5 Response against each covariate ----------------------------------------------------
p_response_vs_cov <- bind_cols(y = stations$y, covariates_raw) |>
  pivot_longer(-y, names_to = "covariate") |>
  ggplot(aes(value, y)) +
  geom_point(color = flux_blue, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = flux_orange) +
  facet_wrap(~covariate, scales = "free_x") +
  labs(title = "Response vs each covariate", subtitle = "Line = straight-line fit", y = "Response (K)") +
  theme_flux_map(base_size = 10)
print(p_response_vs_cov)

# 20.6 Covariate correlation matrix --------------------------------------------------------
p_correlation <- as.data.frame(as.table(cor_matrix)) |>
  ggplot(aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(low = flux_blue, mid = "white", high = flux_yellow, limits = c(-1, 1), name = "r") +
  labs(title = "Covariate correlations at the stations", x = NULL, y = NULL) +
  theme_flux_map(base_size = 9)
print(p_correlation)

# 20.7 Fixed effects of M2 (posterior mean and 95% interval)
p_coefficients <- ggplot(fixed_effects, aes(mean, term)) +
  geom_pointrange(aes(xmin = lower, xmax = upper), color = flux_blue) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(title = "Fixed effects of M2", subtitle = "Posterior mean and 95% credible interval", x = "K per 1 SD", y = NULL) +
  theme_flux_map()
print(p_coefficients)

# Fixed effects table (all terms with SD and median)
fixed_effects_table <- tibble(term = rownames(model_m2$summary.fixed), mean = model_m2$summary.fixed$mean,
                              sd = model_m2$summary.fixed$sd, q025 = model_m2$summary.fixed$`0.025quant`,
                              q50 = model_m2$summary.fixed$`0.5quant`, q975 = model_m2$summary.fixed$`0.975quant`)
write.csv(fixed_effects_table, file.path(dir_out, paste0(run_id, "_fixed_effects_table.csv")), row.names = FALSE)
fixed_effects_dt <- datatable(mutate(fixed_effects_table, across(where(is.numeric), ~ round(.x, 3))),
                              colnames = c("Term", "Mean", "SD", "2.5%", "50%", "97.5%"),
                              options = list(pageLength = 10, dom = "t"), rownames = FALSE)
print(fixed_effects_dt)

# 20.8 Mesh (a function, so that section 20.14 can draw it again into a file) -------------------------
plot_mesh <- function() {
  par(family = font_family)
  plot(mesh, main = "SPDE mesh")
  points(station_coords, pch = 21, bg = flux_yellow, col = flux_blue)
}
plot_mesh()

# 20.9 Posterior range and field variance --------------------------------------------------------
par(mfrow = c(1, 2), family = font_family)
plot(spde_result$marginals.range.nominal[[1]], type = "l", col = flux_blue, lwd = 2,
     xlab = "Range (km)", ylab = "Density", main = "Posterior range")
abline(v = median(nn_dist_m) / 1000, lty = 2, col = flux_orange)   # median station spacing
plot(spde_result$marginals.variance.nominal[[1]], type = "l", col = flux_blue, lwd = 2,
     xlab =  expression("Field variance (" * K^2 * ")"), ylab = "Density", main = "Posterior field variance")
par(mfrow = c(1, 1))

# 20.10 Spatial field on the city grid: posterior mean and SD ----------------------------------------
grid_map_data <- bind_cols(as_tibble(sf::st_coordinates(grid_points)), grid_data)
make_grid_map <- function(var_name, title, legend_title = "K", limits = NULL) {
  ggplot() +
    geom_raster(data = grid_map_data, aes(X, Y, fill = .data[[var_name]])) +
    geom_sf(data = city, fill = NA, color = "grey40") +
    scale_fill_gradientn(colors = flux_ramp(9), name = legend_title, limits = limits) +
    labs(title = title, x = NULL, y = NULL) +
    theme_flux_map()
}
station_layer <- geom_sf(data = stations, shape = 21, fill = flux_yellow, color = flux_blue, size = 1.2)
p_field <- (make_grid_map("field_mean", "Spatial field: posterior mean") + station_layer) +
  (make_grid_map("field_sd", "Spatial field: posterior SD") + station_layer)
print(p_field)

# 20.11 Prediction maps on the city grid ---------------------------------------------------------
pred_limits  <- range(grid_data$pred_lower, grid_data$pred_upper)
p_pred_lower <- make_grid_map("pred_lower", "Prediction: 2.5% limit",       limits = pred_limits)
p_pred_mean  <- make_grid_map("pred_mean",  "Prediction: posterior mean",   limits = pred_limits)
p_pred_upper <- make_grid_map("pred_upper", "Prediction: 97.5% limit",      limits = pred_limits)
p_prediction_sd <- make_grid_map("pred_sd", "Posterior SD of the prediction")
print(p_pred_lower)
print(p_pred_mean)
print(p_pred_upper)
print(p_prediction_sd)

# 20.12 Exceedance probabilities and joint excursion sets ------------------------------------------
for (u in thresholds) {
  assign(paste0("p_exceedance_", u),
         make_grid_map(paste0("prob_above_", u), paste0("P(difference > ", u, " K)"), "Probability") +
           make_grid_map(paste0("zone_above_", u), paste0("Zone > ", u, " K, joint 95%"), "In zone"))
  print(get(paste0("p_exceedance_", u)))
}

# 20.13 Cross-validation: folds and observed vs predicted ---------------------------------------------
p_folds <- ggplot() +
  geom_sf(data = city, fill = "grey95", color = "grey50") +
  geom_sf(data = mutate(stations, fold = factor(model_data$fold)), aes(color = fold), size = 2) +
  scale_color_manual(values = flux_ramp(5)) +
  labs(title = "Spatial CV folds", subtitle = paste0("Block size ", round(block_size_m), " m")) +
  theme_flux_map()
p_cv <- ggplot(cv_predictions, aes(mu, y)) +
  geom_point(color = flux_blue, alpha = 0.7) +
  geom_abline(linetype = "dashed", color = "grey40") +
  coord_equal() +
  labs(title = "Cross-validated predictions", subtitle = "Dashed line = perfect agreement",
       x = "Predicted (K)", y = "Observed (K)") +
  theme_flux_map()
print(p_folds)
print(p_cv)

# 20.14 Sensitivity runs ------------------------------------------------------------------------------
if (run_refits) {
  p_sensitivity <- ggplot(filter(sensitivity, term != "b0"), aes(mean, run)) +
    geom_pointrange(aes(xmin = lower, xmax = upper), color = flux_blue) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    facet_wrap(~term, scales = "free_x") +
    labs(title = "Coefficient stability across sensitivity runs", x = "K per 1 SD", y = NULL) +
    theme_flux_map(base_size = 9)
  print(p_sensitivity)
}

# 20.15 Save the figures --------------------------------------------------------------------------------
figures <- figures[sapply(figures, exists, envir = globalenv(), inherits = FALSE)]   
showtext_opts(dpi = 300)
saved <- character()
for (name in names(figures)) {
  file <- file.path(dir_out, paste0(run_id, "_", name, ".png"))
  ok <- tryCatch({ ggsave(file, get(figures[[name]]), width = 9, height = 7, dpi = 300, bg = "white"); TRUE },   
                 error = function(e) { warning("NOT saved: ", file, " (", conditionMessage(e), ")", call. = FALSE); FALSE })
  if (ok) saved <- c(saved, file)
}
mesh_file <- file.path(dir_out, paste0(run_id, "_mesh.png"))
ok <- tryCatch({ png(mesh_file, width = 9, height = 7, units = "in", res = 300)
  tryCatch(plot_mesh(), finally = dev.off()); TRUE },
  error = function(e) { warning("NOT saved: ", mesh_file, " (", conditionMessage(e), ")", call. = FALSE); FALSE })
if (ok) saved <- c(saved, mesh_file)
showtext_opts(dpi = 96)
message("Saved ", length(saved), " of ", length(figures) + 1, " figures to ", dir_out)
print(data.frame(file = basename(saved), saved_at = format(file.info(saved)$mtime, "%H:%M:%S")))   

# 20.16 Coefficients of all runs (last figure) ------------------------------------------------------------
# Point-range plot of the fixed effects of EVERY run side by side (main runs, other reference station, data settings, and
# the model checks of the main runs). It needs the output files of all runs listed in expected_runs, so it is drawn only
# once the script has been run for each of them (README). 
main_run_id   <- "reh_main"
expected_runs <- c("reh_main", "sma_main", "reh_clear_calm", "reh_ruleB", "reh_other_radii",
                   "reh_survey2020", "reh_vhm2022", "reh_canton_all")
if (!file.exists(av_2020_file)) expected_runs <- setdiff(expected_runs, "reh_survey2020")
dir_all_runs  <- file.path(dir_project, "output")
all_runs_file <- file.path(dir_all_runs, "all_runs_fixed_effects.csv")
runs_done     <- if (file.exists(all_runs_file))
  unique(readr::read_csv(all_runs_file, show_col_types = FALSE)$run) else character()
runs_missing  <- setdiff(expected_runs, runs_done)

if (length(runs_missing) > 0) {
  message("Sensitivity plot of all runs NOT made: it needs the output of every sensitivity run.\n",
          "  Runs done:    ", if (length(runs_done) > 0) paste(runs_done, collapse = ", ") else "none", "\n",
          "  Runs missing: ", paste(runs_missing, collapse = ", "), "\n",
          "  Run the script once for each missing run (README, section 3); the plot is drawn by the last run.")
} else {
  runs <- readr::read_csv(all_runs_file, show_col_types = FALSE) |>
    filter(run %in% expected_runs, term != "b0")
  # Model checks of the main runs (coarser/finer mesh, without edge stations, without forest)
  refit_files <- list.files(dir_all_runs, pattern = "_sensitivity_runs\\.csv$", recursive = TRUE, full.names = TRUE)
  refits <- bind_rows(lapply(refit_files, function(f) {
    readr::read_csv(f, show_col_types = FALSE) |>
      filter(run != "main model", term != "b0") |>          # "main model" is the main run, already in `runs`
      mutate(run = paste0(sub("_sensitivity_runs\\.csv$", "", basename(f)), " | ", run))
  }))
  plot_data <- bind_rows(
    mutate(runs, type = case_when(run == main_run_id ~ "main run",
                                  grepl("_main$", run) ~ "other reference station",
                                  TRUE ~ "data setting")),
    mutate(refits, type = "model check"))
  main_ref  <- plot_data |> filter(run == main_run_id) |> select(term, main_mean = mean)
  plot_data <- left_join(plot_data, main_ref, by = "term") |>
    mutate(shift_vs_main = mean - main_mean, interval_excludes_zero = lower > 0 | upper < 0)
  plot_data$run <- factor(plot_data$run, levels = rev(c(main_run_id, setdiff(unique(plot_data$run), main_run_id))))
  write.csv(arrange(plot_data, term, desc(run)), file.path(dir_all_runs, "sensitivity_all_runs_table.csv"), row.names = FALSE)
  
  p_all_runs <- ggplot(plot_data, aes(mean, run, color = type)) +
    geom_vline(data = main_ref, aes(xintercept = main_mean), linetype = "dotted", color = "grey50") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey70") +
    geom_linerange(aes(xmin = lower, xmax = upper)) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c(`main run` = flux_blue, `data setting` = flux_orange, `model check` = "grey40",
                                  `other reference station` = RColorBrewer::brewer.pal(9, "Greens")[7]), name = NULL) +
    facet_wrap(~term, scales = "free_x", ncol = 3) +
    labs(title = "Coefficient stability across all runs",
         subtitle = "Dotted line = main run, dashed line = zero; bars = 95% credible intervals",
         x = "K per 1 SD of the covariate", y = NULL) +
    theme_flux_map(base_size = 9)
  print(p_all_runs)
  showtext_opts(dpi = 300)
  ggsave(file.path(dir_all_runs, "sensitivity_all_runs.png"), p_all_runs, width = 12, height = 9, dpi = 300, bg = "white")
  showtext_opts(dpi = 96)
  message("Sensitivity plot of all runs saved: ", file.path(dir_all_runs, "sensitivity_all_runs.png"))
}


#---------------------------------------------------------------------------
# END OF SCRIPT ------------------------------------------------------------
#---------------------------------------------------------------------------
