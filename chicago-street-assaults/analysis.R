#---------------------------------------------------------------------------
# THE ONLY PATH TO SET: the project folder. 
#---------------------------------------------------------------------------
dir_project <- "."   # "." works when R's working directory is this folder; otherwise give the full path
census_key <- Sys.getenv("CENSUS_API_KEY", "YOUR_KEY")   # set CENSUS_API_KEY in .Renviron; never write the key here

#---------------------------------------------------------------------------
# 1. SETUP -----------------------------------------------------------------
#---------------------------------------------------------------------------

# 1.1 Required CRAN packages -----------------------------------------------
Required_PKGS <- c(
  "sf",
  "terra",
  "dplyr",
  "tidyr",
  "tibble",
  "readr",
  "ggplot2",
  "patchwork",
  "spatstat",      
  "tidycensus",    # ACS population and poverty
  "tigris",        # city boundary
  "car",
  "sysfonts",
  "showtext",
  "RColorBrewer"
)


# 1.2 Download timeout -----------------------------------------------------
# R's default internet timeout (60 s) is too short
options(timeout = 7200, tigris_use_cache = TRUE)

# 1.3 Install any missing CRAN packages ------------------------------------
already_installed <- rownames(installed.packages())
cran_pkgs_needed  <- setdiff(Required_PKGS, already_installed)
if (length(cran_pkgs_needed) > 0) install.packages(cran_pkgs_needed) else
  message("All required CRAN packages already installed.")

# 1.4 Install INLA from its own repository (not on CRAN) -------------------
if (!("INLA" %in% already_installed)) {
  install.packages("INLA", repos = c(getOption("repos"),
                                     INLA = "https://inla.r-inla-download.org/R/stable"), dep = TRUE)
} else message("INLA already installed.")

# 1.5 Load libraries -------------------------------------------------------
library(sf)
library(terra)
library(dplyr)
library(tidyr)
library(tibble)
library(readr)
library(ggplot2)
library(patchwork)
library(spatstat)
library(tidycensus)
library(tigris)
library(lehdr)
library(INLA)
library(sysfonts)
library(showtext)
library(RColorBrewer)

# 1.6 Folders, all taken from dir_project (top of the script) ---------------
dir_data <- file.path(dir_project, "data")
if (!dir.exists(dir_data))
  stop("There is no 'data' folder in: ", dir_project,
       "\nCheck dir_project at the top of the script: it must be the folder that contains 'data'.", call. = FALSE)
message("Project folder: ", dir_project)

# 1.7 Custom font for plot titles --------------------------------------------
font_file <- list.files(c(dir_data, file.path(dir_data, "fonts")), pattern = "^Flux Architect.*\\.ttf$",
                        full.names = TRUE, ignore.case = TRUE)[1]
if (!is.na(font_file)) font_add(family = "Flux Architect", regular = font_file) else
  message("Font file 'Flux Architect Regular.ttf' not found in ", dir_data, ": titles use the default font")
showtext_auto()
font_family <- if (!is.na(font_file)) "Flux Architect" else "sans"

# 1.8 Census API key for tidycensus ------
if (census_key == "YOUR_KEY") stop("Paste your Census API key into census_key at the top of the script.", call. = FALSE)
tidycensus::census_api_key(census_key)

#---------------------------------------------------------------------------
# 2. STUDY SETTINGS --------------------------------------------------------
#---------------------------------------------------------------------------

# 2.1 Folders and input files -------------------------------------------------
dir_cache <- file.path(dir_data, "cache")      # slow intermediate results, reused on the next run
dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)
dir_out <- file.path(dir_project, "output")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

study_year <- 2023   
lui_dir  <- file.path(dir_data, paste0("LUI", study_year))
lui_file <- list.files(lui_dir, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)[1]
if (is.na(lui_file))
  stop("No CMAP Land Use Inventory shapefile in ", lui_dir, call. = FALSE)


# 2.2 Study settings -------------------------------------------------
crs_ft           <- 3435                              # NAD83 
street_locations <- c("STREET", "SIDEWALK", "ALLEY")  
exclude_domestic <- TRUE                              
acs_counties     <- c("Cook", "DuPage")               


density_form     <- "log"   
cv_max           <- 0.40    
min_inside_share <- 0       
commercial_codes <- c("1211", "1212", "1214", "1215", "1216", "1220", "1240", "1250")
boundary_tag     <- "land"
commercial_tag   <- paste0(study_year, "_", paste(commercial_codes, collapse = "-"))   
cells_tag        <- paste0(commercial_tag, "_cv", "_raster_", boundary_tag)  

# 2.3 Grid settings ----------------------------------------------------------------
cell_ft_main <- 1000                 
cell_ft_sens <- c(500, 2000)         
fine_ft      <- 50                   # fine raster for land-use shares
ft2_to_km2   <- (1200 / 3937)^2 / 1e6   

# 2.4 Cache ---------------------------------------------------------------------------
cached_rds <- function(name, compute) {
  file <- file.path(dir_cache, name)
  if (file.exists(file)) return(readRDS(file))
  result <- compute()
  saveRDS(result, file)
  result
}
cached_raster <- function(name, compute) {   
  file <- file.path(dir_cache, name)
  if (!file.exists(file)) terra::writeRaster(compute(), file, overwrite = TRUE)
  terra::rast(file)
}

#---------------------------------------------------------------------------
# 3. DATA ACQUISITION: CITY BOUNDARY ---------------------------------------
#---------------------------------------------------------------------------
# 3.1 Census TIGER/Line place boundary -------------------------------------
city <- tigris::places(state = "IL", year = study_year, cb = FALSE) |>
  filter(NAME == "Chicago") |>
  sf::st_transform(crs_ft) |>
  sf::st_union() |>
  sf::st_as_sf()
# Large water bodies (Lake Michigan, the river) are removed with the Census area-water layer.
area_legal <- as.numeric(sf::st_area(city)) * ft2_to_km2
city <- tigris::erase_water(city, year = study_year)
message("City area: ", round(area_legal, 1), " km2 legal boundary; ",
        round(as.numeric(sf::st_area(city)) * ft2_to_km2, 1), " km2 after removing water")


# 3.2 One lattice extent for every grid size ----------------------------------
# Snapped to the largest cell size
bb   <- sf::st_bbox(city)
snap <- max(c(cell_ft_main, cell_ft_sens))
lattice_ext <- terra::ext(floor(bb[["xmin"]] / snap) * snap, ceiling(bb[["xmax"]] / snap) * snap,
                          floor(bb[["ymin"]] / snap) * snap, ceiling(bb[["ymax"]] / snap) * snap)

#---------------------------------------------------------------------------
# 4. DATA ACQUISITION: CRIMES ----------------------------------------------
#---------------------------------------------------------------------------
# 4.1 Read the CSV (study year; ASSAULT, BATTERY, ROBBERY) ---------------------
crimes_file <- file.path(dir_data, paste0("crimes_", study_year, ".csv"))
if (!file.exists(crimes_file)) stop("Crime export not found: ", crimes_file, call. = FALSE)
crimes_raw <- readr::read_csv(crimes_file, col_types = readr::cols(.default = "c"), show_col_types = FALSE,
                              name_repair = ~ tolower(gsub("[^A-Za-z0-9]+", "_", .x))) |>
  filter(year == as.character(study_year), primary_type %in% c("ASSAULT", "BATTERY", "ROBBERY")) |>
  mutate(x = as.numeric(x_coordinate), y = as.numeric(y_coordinate), domestic = if_else(toupper(domestic) %in% c("TRUE", "FALSE"), toupper(domestic) == "TRUE", NA),
         type = if_else(primary_type == "ROBBERY", "robbery", "assault")) |>   
  select(id, date, primary_type, location_description, domestic, x, y, type)
print(count(crimes_raw, primary_type))

# 4.2 Data quality checks ---------------------------------------------------------
message("Records without coordinates: ", sum(is.na(crimes_raw$x) | crimes_raw$x <= 0))
message("Records with an empty Domestic field: ", sum(is.na(crimes_raw$domestic)),
        if (exclude_domestic) " (Domestic status is unknown)" else " (kept: domestic is not filtered)")

# All location descriptions
location_table <- crimes_raw |>
  count(location_description, type) |>
  pivot_wider(names_from = type, values_from = n, values_fill = 0) |>
  mutate(total = assault + robbery, kept = location_description %in% street_locations) |>
  arrange(desc(total))
print(location_table, n = Inf)
write.csv(location_table, file.path(dir_out, "location_descriptions.csv"), row.names = FALSE)
not_found <- setdiff(street_locations, location_table$location_description)   # spelling check of the selection
if (length(not_found) > 0) warning("street_locations not found in the data: ", paste(not_found, collapse = ", "))

street <- crimes_raw |> filter(location_description %in% street_locations)
message("Location descriptions kept as street: ", paste(street_locations, collapse = ", "))
message("Street records kept: ", nrow(street), " of ", nrow(crimes_raw),
        " (", round(100 * nrow(street) / nrow(crimes_raw), 1), " %); assaults ", sum(street$type == "assault"),
        ", robberies ", sum(street$type == "robbery"))
message("Share of street assault records flagged Domestic: ",
        round(100 * mean(street$domestic[street$type == "assault"], na.rm = TRUE), 1), " %")

# 4.3 Final point patterns -------------------------------------------------------------
crimes <- street |>
  filter(!is.na(x), x > 0, if (exclude_domestic) domestic %in% FALSE else TRUE) |>   
  sf::st_as_sf(coords = c("x", "y"), crs = crs_ft, remove = FALSE)
n_before <- nrow(crimes)
crimes <- sf::st_filter(crimes, city)
message("Dropped outside the city boundary: ", n_before - nrow(crimes))
assaults <- filter(crimes, type == "assault")
robberies <- filter(crimes, type == "robbery")
message("Street assaults: ", nrow(assaults), " | street robberies: ", nrow(robberies))


#---------------------------------------------------------------------------
# 5. DATA ACQUISITION: COVARIATES ------------------------------------------
#---------------------------------------------------------------------------

# 5.1 Population per block group (2020 Decennial Census, full count; P1_001N = total population) ----------
blocks <- cached_rds("census2020_block_pop.rds", function() {
  tidycensus::get_decennial(geography = "block", variables = c(pop = "P1_001N"), year = 2020, sumfile = "dhc",
                            state = "IL", county = acs_counties, geometry = TRUE, output = "wide") |>
    sf::st_transform(crs_ft) |>
    sf::st_filter(city)
})
message("Census blocks touching the city: ", nrow(blocks), "; their population: ", sum(blocks$pop))

# 5.2 Poverty per tract (ACS 5-year B17001) ------------------------------------------
tracts <- cached_rds(paste0("acs_pov_tract_", study_year, ".rds"), function() {
  tidycensus::get_acs(geography = "tract", variables = c(pov_univ = "B17001_001", pov_below = "B17001_002"),
                      state = "IL", county = acs_counties, year = study_year, survey = "acs5",
                      geometry = TRUE, output = "wide") |>
    sf::st_transform(crs_ft)
})

# ACS reliability: coefficient of variation (CV), -------------------------------
tracts$pov_rate <- tracts$pov_belowE / tracts$pov_univE
under_root      <- tracts$pov_belowM^2 - tracts$pov_rate^2 * tracts$pov_univM^2
under_root      <- ifelse(under_root < 0, tracts$pov_belowM^2 + tracts$pov_rate^2 * tracts$pov_univM^2, under_root)
tracts$cv_rate  <- (sqrt(under_root) / tracts$pov_univE / 1.645) / tracts$pov_rate
tracts$cv_rate[!is.finite(tracts$cv_rate)] <- NA
tracts$high_cv  <- as.numeric(is.na(tracts$cv_rate) | tracts$cv_rate > cv_max)
tracts_city <- sf::st_filter(tracts, city)
message("City tracts with poverty rate CV > ", cv_max, " (or not computable): ", sum(tracts_city$high_cv), " of ",
        nrow(tracts_city), " (", round(100 * mean(tracts_city$high_cv), 1), " %)")
message("Poverty rate CV vs poverty rate (Spearman): ",
        round(cor(tracts_city$pov_rate, tracts_city$cv_rate, method = "spearman", use = "complete.obs"), 2),
        " (negative = the unreliable tracts are the low-poverty ones)")

# 5.3 Workplace jobs per census block (LODES8 WAC, primary jobs, 2020 blocks) -----------
# The Workplace Area Characteristics file is read directly from the Census LEHD site
lodes_url <- paste0("https://lehd.ces.census.gov/data/lodes/LODES8/il/wac/il_wac_S000_JT01_", study_year, ".csv.gz")
jobs_block <- cached_rds(paste0("lodes_wac_JT01_block_", study_year, ".rds"), function() {
  readr::read_csv(lodes_url, col_types = readr::cols(w_geocode = "c", .default = "d"), show_col_types = FALSE) |>
    transmute(GEOID = w_geocode, jobs = C000)
})
blocks <- blocks |>
  left_join(jobs_block, by = "GEOID") |>
  mutate(jobs = coalesce(jobs, 0))   
message("Primary jobs in blocks touching the city: ", sum(blocks$jobs))

# 5.4 CMAP Land Use Inventory of the study year ------------------------------------------
lui <- cached_rds(paste0("lui_", study_year, "_city.rds"), function() {
  lui_crs  <- sf::st_layers(lui_file)$crs[[1]]
  city_box <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(city, lui_crs))))
  x <- sf::st_read(lui_file, wkt_filter = city_box, quiet = TRUE)
  if (!"LANDUSE" %in% names(x))
    stop("No LANDUSE column in the inventory; columns are: ", paste(names(x), collapse = ", "), call. = FALSE)
  message("Inventory polygons in the city's bounding box: ", nrow(x))
  x |>
    select(LANDUSE) |>
    mutate(LANDUSE = as.character(LANDUSE)) |>
    sf::st_transform(crs_ft) |>
    sf::st_filter(city) |>
    sf::st_make_valid()
})
lui$km2 <- as.numeric(sf::st_area(lui)) * ft2_to_km2

# 5.4.1 All land-use codes in the city
print(lui |> sf::st_drop_geometry() |> group_by(LANDUSE) |> summarise(km2 = round(sum(km2), 2)) |>
        arrange(desc(km2)), n = Inf)

# 5.4.2 The 1200 (commercial) series, CMAP field guide names, area in the city and the codes selected 
commercial_lookup <- tibble::tribble(
  ~LANDUSE, ~name,
  "1211", "Shopping malls (super-regional, > 750,000 sq ft)",
  "1212", "Regional and community retail centers",
  "1214", "Single large-site retail (big box)",
  "1215", "Urban mix (smaller retail, service, professional)",
  "1216", "Urban mix with residential component",
  "1220", "Office",
  "1240", "Cultural / entertainment",
  "1250", "Hotel / motel"
)
commercial_table <- commercial_lookup |>
  left_join(lui |> sf::st_drop_geometry() |> group_by(LANDUSE) |> summarise(km2 = round(sum(km2), 2)), by = "LANDUSE") |>
  mutate(km2 = coalesce(km2, 0), selected = LANDUSE %in% commercial_codes)
print(commercial_table)
write.csv(commercial_table, file.path(dir_out, "commercial_codes.csv"), row.names = FALSE)
other_12xx <- setdiff(unique(lui$LANDUSE[substr(lui$LANDUSE, 1, 2) == "12"]), commercial_lookup$LANDUSE)
if (length(other_12xx) > 0) message("1200-series codes in the data but not in the lookup: ", paste(other_12xx, collapse = ", "))
message("Commercial codes selected: ", paste(commercial_codes, collapse = ", "), " (",
        round(sum(commercial_table$km2[commercial_table$selected]), 1), " km2)")
lui$commercial <- as.numeric(lui$LANDUSE %in% commercial_codes)

# 5.5 All covariates painted on one 50 ft raster (NA = outside the city) ------------------------------
paint_fine <- function(polys, field) {
  template <- terra::rast(lattice_ext, resolution = fine_ft, crs = paste0("EPSG:", crs_ft))
  x <- terra::rasterize(terra::vect(polys), template, field = field)
  x <- terra::subst(x, NA, 0)
  terra::mask(x, terra::vect(city))
}
blocks$area_km2   <- as.numeric(sf::st_area(blocks)) * ft2_to_km2
blocks$pop_dens   <- blocks$pop / blocks$area_km2
blocks$amb_dens   <- (blocks$pop + blocks$jobs) / blocks$area_km2
tracts$area_km2   <- as.numeric(sf::st_area(tracts)) * ft2_to_km2
tracts$below_dens <- tracts$pov_belowE / tracts$area_km2
tracts$univ_dens  <- tracts$pov_univE / tracts$area_km2

commercial_fine <- cached_raster(paste0("commercial_50ft_", commercial_tag, "_", boundary_tag, ".tif"), function() paint_fine(lui, "commercial"))
pop_fine   <- cached_raster(paste0("pop_dens_50ft_2020_", boundary_tag, ".tif"), function() paint_fine(blocks, "pop_dens"))
amb_fine   <- cached_raster(paste0("amb_dens_50ft_", study_year, "_", boundary_tag, ".tif"), function() paint_fine(blocks, "amb_dens"))
below_fine <- cached_raster(paste0("pov_below_dens_50ft_", study_year, "_", boundary_tag, ".tif"), function() paint_fine(tracts, "below_dens"))
univ_fine  <- cached_raster(paste0("pov_univ_dens_50ft_", study_year, "_", boundary_tag, ".tif"), function() paint_fine(tracts, "univ_dens"))

pixel_km2 <- fine_ft^2 * ft2_to_km2
message("Residents on the 50 ft raster inside the city: ", round(terra::global(pop_fine, "sum", na.rm = TRUE)[[1]] * pixel_km2),
        " (blocks touching the city: ", sum(blocks$pop), ")")

#---------------------------------------------------------------------------
# 6. GRID CELLS: COUNTS AND COVARIATES -------------------------------------
#---------------------------------------------------------------------------
make_cells <- function(cell_ft) {
  # 6.1 Raster grid; cell numbers run row by row
  r <- terra::rast(lattice_ext, resolution = cell_ft, crs = paste0("EPSG:", crs_ft))
  terra::values(r) <- 1:terra::ncell(r)
  grid <- sf::st_as_sf(terra::as.polygons(r, aggregate = FALSE))
  names(grid)[1] <- "cell"
  grid$id <- terra::rowFromCell(r, grid$cell) + (terra::colFromCell(r, grid$cell) - 1) * nrow(r)
  
  # 6.2 Counts per cell 
  count_points <- function(pts) {
    out <- numeric(terra::ncell(r))
    tab <- table(terra::cellFromXY(r, sf::st_coordinates(pts)))
    out[as.numeric(names(tab))] <- as.vector(tab)
    out[grid$cell]
  }
  grid$Y_assault <- count_points(assaults)
  grid$Y_robbery <- count_points(robberies)
  
  # 6.3 Keep cells inside the city; edge cells are clipped and E uses the clipped area 
  cells <- sf::st_intersection(sf::st_set_agr(grid, "constant"), city)
  cells$cellarea <- as.numeric(sf::st_area(cells)) * ft2_to_km2
 
  message(cell_ft, " ft grid: ", sum(cells$cellarea <= 0), " cells with zero area inside the city removed")
  cells <- cells[cells$cellarea > 0, ]
  
  # 6.4 Covariates per cell: mean of the 50 ft pixels over the cell's in-city part 
  cell_mean <- function(fine) {
    agg <- terra::aggregate(fine, fact = cell_ft / fine_ft, fun = "mean", na.rm = TRUE)
    terra::values(agg, mat = FALSE)[cells$cell]   
  }
  cells$C_raw <- 100 * cell_mean(commercial_fine)                     # % commercial land
  cells$D_raw <- cell_mean(pop_fine)                                  # residents per km2
  cells$A_raw <- cell_mean(amb_fine)                                  # residents + primary jobs per km2
  cells$P_raw <- 100 * cell_mean(below_fine) / cell_mean(univ_fine)   # % below poverty (tract counts, weighted by people)
  cells$hicv_share <- cell_mean(hicv_fine)                            # share of the cell in unreliable tracts
  cells$inside_share <- cells$cellarea / (cell_ft^2 * ft2_to_km2)
  
  # 6.5 Cells where poverty is undefined are dropped.
  undefined <- is.na(cells$P_raw)
  message(cell_ft, " ft grid: ", sum(undefined), " cells without a poverty universe dropped (",
          sum(cells$D_raw[undefined] == 0, na.rm = TRUE), " with no residents; ",
          sum(cells$Y_assault[undefined]), " assaults, ", sum(cells$Y_robbery[undefined]), " robberies)")
  cells <- cells[!undefined, ]
  for (v in c("C_raw", "D_raw", "A_raw", "P_raw")) {
    message(cell_ft, " ft grid, ", v, ": ", sum(is.na(cells[[v]])), " cells imputed")
    cells[[v]][is.na(cells[[v]])] <- mean(cells[[v]], na.rm = TRUE)
  }
  cells$id2 <- cells$id
  list(cells = cells, nrow = nrow(r), ncol = ncol(r))
}

grid_main <- cached_rds(paste0("cells_", cell_ft_main, "ft_", cells_tag, ".rds"), function() make_cells(cell_ft_main))

# 6.7 Edge cells -----------------------------------------------------------------------------
apply_edge_rule <- function(cells) cells[cells$inside_share >= min_inside_share, ]
cells <- apply_edge_rule(grid_main$cells)
message("Main grid: ", nrow(cells), " cells of ", cell_ft_main, " ft kept (min_inside_share = ", min_inside_share,
        "); lattice ", grid_main$nrow, " x ", grid_main$ncol)

# 6.8 Standardise covariates and form the interaction ---------------------------------
prepare_model_data <- function(cells, density = "D_raw", form = density_form) {
  df <- sf::st_drop_geometry(cells)
  z  <- function(v) (v - mean(v)) / sd(v)
  dens <- if (form == "log") log1p(df[[density]]) else df[[density]]
  df$C  <- z(df$C_raw)
  df$D  <- z(dens)
  df$P  <- z(df$P_raw)
  df$CD <- df$C * df$D
  df
}
model_data <- prepare_model_data(cells)

# Raw mean and SD of each covariate over the modelled cells: 1 SD in real units, to read the coefficients
covariate_scales <- tibble(
  covariate = c("% commercial land (C_raw)", "residents per km2 (D_raw)", "residents + primary jobs per km2 (A_raw)",
                "% below poverty (P_raw)"),
  mean = sapply(c("C_raw", "D_raw", "A_raw", "P_raw"), function(v) mean(model_data[[v]])),
  sd   = sapply(c("C_raw", "D_raw", "A_raw", "P_raw"), function(v) sd(model_data[[v]]))) |>
  mutate(minus_1sd = mean - sd, plus_1sd = mean + sd)
print(covariate_scales)   # if density_form = "log", the model's D is on the log(1 + density) scale
write.csv(covariate_scales, file.path(dir_out, "covariate_scales.csv"), row.names = FALSE)


density_points <- sapply(c(D_raw = "D_raw", A_raw = "A_raw"), function(v) {
  x <- if (density_form == "log") log1p(model_data[[v]]) else model_data[[v]]
  pts <- mean(x) + c(-1, 0, 1) * sd(x)
  if (density_form == "log") expm1(pts) else pts
})
rownames(density_points) <- c("d = -1", "d = 0", "d = +1")
print(round(density_points))   


#---------------------------------------------------------------------------
# 7. COLLINEARITY CHECK ----------------------------------------------------
#---------------------------------------------------------------------------
covariate_names <- c("C", "D", "CD", "P")
cor_matrix <- cor(model_data[, covariate_names])
print(round(cor_matrix, 2))
vif <- car::vif(lm(Y_assault ~ C + D + CD + P, data = model_data))
print(round(vif, 2))
print(names(vif)[vif >= 10]) 


#---------------------------------------------------------------------------
# 8. POINT PATTERN EXPLORATION ---------------------------------------------
#---------------------------------------------------------------------------
# 8.1 spatstat point pattern in km -----------------------------------------
ft_per_km <- 3937 / 1.2
window <- spatstat.geom::as.owin(sf::st_geometry(city))
assault_ppp <- spatstat.geom::ppp(assaults$x, assaults$y, window = window)
assault_ppp <- spatstat.geom::rescale(assault_ppp, ft_per_km, "km")
summary(assault_ppp)
message("Duplicated points (shifted to the same block point): ", sum(duplicated(assault_ppp)))


# 8.2 CSR: quadrat test with Monte Carlo p-value --------------------------------
quadrat_counts <- quadratcount(assault_ppp, nx = 10, ny = 10)
csr_test <- quadrat.test(assault_ppp, nx = 10, ny = 10, method = "MonteCarlo", nsim = 999)
print(csr_test)
plot(quadrat_counts)


# 8.3 Kernel intensity with a cross-validated bandwidth --------------------------
bw <- bw.ppl(assault_ppp)
message("PPL bandwidth: ", round(bw, 3), " km")
assault_kde <- density(assault_ppp, sigma = bw)

# 8.3.1 Assaults per cell compared with the covariates (maps in 12.4) -------------------------
centres <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(cells))) / ft_per_km
cells$kde  <- spatstat.geom::interp.im(assault_kde, centres[, 1], centres[, 2])
cells$rate <- cells$Y_assault / cells$cellarea
print(round(cor(sf::st_drop_geometry(cells)[, c("rate", "C_raw", "D_raw", "P_raw")],
                method = "spearman")[1, ], 2))
cells$rate_map <- pmin(cells$rate, quantile(cells$rate, 0.99))



# 8.4 K-function with a 99-simulation CSR envelope -----------------------------
k_env <- cached_rds(paste0("k_envelope_assault_", study_year, "_", boundary_tag, ".rds"), function()
  envelope(assault_ppp, Kest, nsim = 99, correction = "border", rmax = 2))


#---------------------------------------------------------------------------
# 9. LGCP ON THE GRID WITH R-INLA ------------------------------------------
#---------------------------------------------------------------------------

# 9.1 Model fit: Poisson counts, E = cell area, rw2d spatial effect + iid effect -------
fit_lgcp <- function(df, response = "Y_assault", nrow, ncol) {
  df$Y <- df[[response]]
  formula <- Y ~ 1 + C + D + CD + P +
    f(id, model = "rw2d", nrow = nrow, ncol = ncol) +
    f(id2, model = "iid")
  inla(formula, family = "poisson", data = df, E = df$cellarea,
       control.predictor = list(compute = TRUE),
       control.compute = list(config = TRUE))   # config: posterior samples for 10.2
}

# 9.2 Main model -----------------------------------------------
model_main <- fit_lgcp(model_data, "Y_assault", grid_main$nrow, grid_main$ncol)
summary(model_main)


#---------------------------------------------------------------------------
# 10. MODEL OUTPUTS --------------------------------------------------------
#---------------------------------------------------------------------------

# 10.1 Fixed effects -------------------------------------------------------------------
fixed_effects <- tibble(term = rownames(model_main$summary.fixed), mean = model_main$summary.fixed$mean,
                        sd = model_main$summary.fixed$sd,
                        lower = model_main$summary.fixed$`0.025quant`, upper = model_main$summary.fixed$`0.975quant`)
print(fixed_effects)
write.csv(fixed_effects, file.path(dir_out, "fixed_effects_main.csv"), row.names = FALSE)


# 10.2 Effect of +1 SD commercial at low, mean and high density ----------------
post <- inla.posterior.sample(n = 1000, model_main, seed = 2026)
beta <- t(sapply(post, function(smp) smp$latent[c("C:1", "CD:1"), 1]))
rm(post)
commercial_by_density <- bind_rows(lapply(c(-1, 0, 1), function(d) {
  slope <- beta[, 1] + beta[, 2] * d
  tibble(density = c("Low (-1 SD)", "Mean", "High (+1 SD)")[d + 2],
         mean = mean(slope), lower = quantile(slope, 0.025), upper = quantile(slope, 0.975),
         ratio = exp(mean(slope)),  
         ratio_lower = exp(quantile(slope, 0.025)), ratio_upper = exp(quantile(slope, 0.975)))   
}))
commercial_by_density$density <- factor(commercial_by_density$density, levels = c("Low (-1 SD)", "Mean", "High (+1 SD)"))
print(commercial_by_density)

# 10.3 Random effects and predicted counts on the cells ------------------------------
cells$re_spatial <- model_main$summary.random$id$mean[match(cells$id, model_main$summary.random$id$ID)]
cells$re_iid     <- model_main$summary.random$id2$mean[match(cells$id2, model_main$summary.random$id2$ID)]
cells$NE <- model_main$summary.fitted.values$mean * cells$cellarea            
cells$LL <- model_main$summary.fitted.values$`0.025quant` * cells$cellarea
cells$UL <- model_main$summary.fitted.values$`0.975quant` * cells$cellarea



#---------------------------------------------------------------------------
# 11. SENSITIVITY CHECKS ---------------------------------------------------
#---------------------------------------------------------------------------

# 11.1 One refit with a single change, returning the fixed effects -------------------
refit <- function(label, df, response = "Y_assault", nrow = grid_main$nrow, ncol = grid_main$ncol) {
  fx <- fit_lgcp(df, response, nrow, ncol)$summary.fixed
  tibble(run = label, term = rownames(fx), mean = fx$mean, lower = fx$`0.025quant`, upper = fx$`0.975quant`)
}

# 11.2 Runs ----------------------------------------------------------------------------
grids_sens <- lapply(cell_ft_sens, function(ft) {
  g <- cached_rds(paste0("cells_", ft, "ft_", cells_tag, ".rds"), function() make_cells(ft))
  g$cells <- apply_edge_rule(g$cells)
  g
})
sensitivity <- bind_rows(
  tibble(run = "main: assault, residents, 1,000 ft", select(fixed_effects, term, mean, lower, upper)),
  refit("1. ambient: residents + jobs", prepare_model_data(cells, "A_raw")),
  refit("2. street robbery", model_data, response = "Y_robbery"),
  lapply(seq_along(cell_ft_sens), function(i)
    refit(paste0("3. grid ", cell_ft_sens[i], " ft"), prepare_model_data(grids_sens[[i]]$cells),
          nrow = grids_sens[[i]]$nrow, ncol = grids_sens[[i]]$ncol))
)
sensitivity$run <- factor(sensitivity$run, levels = rev(unique(sensitivity$run)))
print(filter(sensitivity, term == "CD"))
write.csv(sensitivity, file.path(dir_out, "sensitivity_runs.csv"), row.names = FALSE)


#---------------------------------------------------------------------------
# 12. VISUALIZATION: MAPS, CHARTS AND GRAPHS -------------------------------
#---------------------------------------------------------------------------

# 12.1 Color ramp and chart theme --------------------------
flux_blue   <- RColorBrewer::brewer.pal(9, "Blues")[7]
flux_yellow <- RColorBrewer::brewer.pal(9, "YlOrBr")[3]
flux_orange <- RColorBrewer::brewer.pal(9, "Oranges")[8]
flux_ramp   <- grDevices::colorRampPalette(c(flux_blue, flux_yellow))   # blue = low, yellow = high
theme_flux_map <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text            = element_text(family = font_family),
      plot.title      = element_text(family = font_family, hjust = 0.5, size = base_size + 5),
      plot.subtitle   = element_text(hjust = 0.5, size = base_size - 1, color = "grey40"),
      panel.grid      = element_line(linetype = "dashed", color = "grey70", linewidth = 0.25),
      legend.position = "right"
    )
}
cell_map <- function(var_name, title, legend_title) {
  ggplot() +
    geom_sf(data = city, fill = "grey85", color = NA) +   # grey = no model cell (dropped: no poverty universe, or edge rule)
    geom_sf(data = cells, aes(fill = .data[[var_name]]), color = NA) +
    geom_sf(data = city, fill = NA, color = "grey40") +
    scale_fill_gradientn(colors = flux_ramp(9), name = legend_title) +
    labs(title = title) +
    theme_flux_map()
}


# 12.2 Street assaults and robberies -----------------------------------------------------
p_points <- ggplot() +
  geom_sf(data = city, fill = "grey95", color = "grey50") +
  geom_sf(data = assaults, color = flux_blue, size = 0.1, alpha = 0.4) +
  labs(title = paste("Street assaults,", study_year), subtitle = paste(nrow(assaults), "points")) +
  theme_flux_map()
print(p_points)


# 12.3 Exploration (spatstat base plots) -------------------------------------------------
plot_quadrats <- function() {
  par(family = font_family)
  plot(assault_ppp, pch = ".", main = "Quadrat counts (10 x 10)")
  plot(quadrat_counts, add = TRUE, col = flux_orange, cex = 0.7)
}
plot_kde <- function() {
  par(family = font_family)
  plot(assault_kde, col = flux_ramp(50), main = paste0("Kernel intensity (bw = ", round(bw, 2), " km), per km2"))
}
plot_k <- function() {
  par(family = font_family)
  plot(k_env, main = "K-function with 99 CSR simulations", legend = FALSE)
}
plot_quadrats(); plot_kde(); plot_k()


# 12.4 Counts and covariates on the grid ---------------------------------------------------
p_counts     <- cell_map("Y_assault", "Street assaults per cell", "Count")
p_covariates <- cell_map("C_raw", "% commercial land", "%") + cell_map("D_raw", "Residents per km2", "per km2") +
  cell_map("P_raw", "% below poverty", "%")
p_kde_vs_covariates <- (cell_map("kde", "Assault kernel intensity", "per km2") +
                          cell_map("rate_map", "Assaults per km2 (cell rate, capped at 99th pct)", "per km2")) /
  (cell_map("C_raw", "% commercial land", "%") + cell_map("D_raw", "Residents per km2", "per km2"))
print(p_kde_vs_covariates)
print(p_counts)
print(p_covariates)

# 12.5 Fixed effects (posterior mean and 95% interval) ----------------------------------------
terms_plot <- setdiff(names(model_main$marginals.fixed), "(Intercept)")
posterior_curves <- bind_rows(lapply(terms_plot, function(tm) {
  m <- as.data.frame(inla.smarginal(model_main$marginals.fixed[[tm]]))   
  tibble(term = tm, value = m$x, density = m$y)
}))
posterior_lines <- filter(fixed_effects, term %in% terms_plot)
p_coefficients <- ggplot(posterior_curves, aes(value, density)) +
  geom_line(color = flux_blue, linewidth = 0.8) +
  geom_vline(data = posterior_lines, aes(xintercept = mean), color = flux_orange) +
  geom_vline(data = posterior_lines, aes(xintercept = lower), color = "grey40", linetype = "dashed") +
  geom_vline(data = posterior_lines, aes(xintercept = upper), color = "grey40", linetype = "dashed") +
  facet_wrap(~ term, scales = "free") +
  labs(title = "Fixed effects: posterior distributions",
       subtitle = "Mean (solid) and 95% credible interval (dashed); change in log intensity per 1 SD",
       x = "Coefficient", y = "Posterior density") +
  theme_flux_map()
print(p_coefficients)

# 12.6 Commercial effect by density level (the interaction) ------------------------------------
p_interaction <- ggplot(commercial_by_density, aes(mean, density)) +
  geom_pointrange(aes(xmin = lower, xmax = upper), color = flux_blue) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(title = "Effect of % commercial at three density levels",
       subtitle = "Change in log assault intensity per 1 SD of % commercial; 95% interval",
       x = "Change in log intensity", y = "Residential density") +
  theme_flux_map()
print(p_interaction)


# 12.7 Random effects and predicted counts ---------------------------------
p_random <- cell_map("re_spatial", "Spatial effect (rw2d)", "Mean") + cell_map("re_iid", "Unstructured effect (iid)", "Mean")
print(p_random)
p_prediction <- cell_map("LL", "Predicted assaults: 2.5%", "Count") + cell_map("NE", "Posterior mean", "Count") +
  cell_map("UL", "97.5%", "Count")
print(p_prediction)


# 12.9 Sensitivity runs -----------------------------------------------------------------------
p_sensitivity <- ggplot(filter(sensitivity, term != "(Intercept)"), aes(mean, run)) +
  geom_pointrange(aes(xmin = lower, xmax = upper), color = flux_blue) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~term, scales = "free_x") +
  labs(title = "Coefficient stability across sensitivity runs", x = "Change in log intensity per 1 SD", y = NULL) +
  theme_flux_map(base_size = 9)
print(p_sensitivity)


# 12.10 Save the figures ------------------------------------------------------------------------
showtext_opts(dpi = 300)

ggplots <- c(poverty_cv = "p_cv", points = "p_points", counts = "p_counts", covariates = "p_covariates",
             kde_vs_covariates = "p_kde_vs_covariates", coefficients = "p_coefficients",
             interaction = "p_interaction", random_effects = "p_random", prediction = "p_prediction",
             confounding_lookout = "p_confounding", sensitivity = "p_sensitivity")
for (name in names(ggplots)) {
  if (!exists(ggplots[[name]])) { message("Skipped (not run): ", name); next }
  ggsave(file.path(dir_out, paste0(name, ".png")), get(ggplots[[name]]), width = 12, height = 7, dpi = 300, bg = "white")
}

base_plots <- list(quadrats = plot_quadrats, kde = plot_kde, k_function = plot_k)
base_needs <- c(quadrats = "quadrat_counts", kde = "assault_kde", k_function = "k_env")
for (name in names(base_plots)) {
  if (!exists(base_needs[[name]])) { message("Skipped (not run): ", name); next }
  png(file.path(dir_out, paste0(name, ".png")), width = 9, height = 7, units = "in", res = 300)
  tryCatch(base_plots[[name]](), finally = dev.off())
}
showtext_opts(dpi = 96)
message("Figures saved to ", dir_out)

#---------------------------------------------------------------------------
# END OF SCRIPT ------------------------------------------------------------
#---------------------------------------------------------------------------