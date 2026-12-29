# =====================================================================================
# chicago_dashboard_export.R
# Run this ONCE in the same R session, right after analysis.R has run
# (through section 10.3). It saves everything the dashboard needs into one file:
#   <dir_out>/chicago_dashboard.rds
# It reads only objects the script already made; it changes nothing in them.
# =====================================================================================

local({
  need <- c("cells", "model_data", "model_main", "fixed_effects", "commercial_by_density", "beta",
            "density_points", "covariate_scales", "city", "assaults", "dir_out", "density_form", "ft2_to_km2")
  miss <- need[!vapply(need, exists, logical(1))]
  if (length(miss)) stop("Run the main script through section 10.3 first. Missing: ", paste(miss, collapse = ", "), call. = FALSE)
  if (!"NE" %in% names(cells)) stop("cells has no NE column: run section 10.3 of the script first.", call. = FALSE)

  # 1. Cells: results, covariates and the model's standardised C and D, in longitude/latitude for leaflet
  keep <- c("id", "Y_assault", "cellarea", "C_raw", "D_raw", "P_raw", "re_spatial", "re_iid", "NE", "LL", "UL")
  cl <- cells[, keep]
  # 95% credible limits of the structured effect f_s in each cell (how sure the model is about it)
  sr <- model_main$summary.random$id
  cl$re_spatial_lo <- sr$`0.025quant`[match(cells$id, sr$ID)]
  cl$re_spatial_hi <- sr$`0.975quant`[match(cells$id, sr$ID)]
  cl$C_z <- model_data$C           # same row order as cells (prepare_model_data keeps it)
  cl$D_z <- model_data$D
  cl <- sf::st_simplify(cl, dTolerance = 15, preserveTopology = TRUE)   # 15 ft: lighter map, same look
  cl <- sf::st_transform(cl, 4326)

  # 2. Scales to move between standardised and real units
  dens <- if (density_form == "log") log1p(model_data$D_raw) else model_data$D_raw
  scales <- list(C_mean = mean(model_data$C_raw), C_sd = sd(model_data$C_raw),
                 D_mean = mean(dens), D_sd = sd(dens), D_log = density_form == "log")

  # 3. Posterior marginals of the fixed effects, smoothed, for the density curves
  terms <- setdiff(names(model_main$marginals.fixed), "(Intercept)")
  marg <- do.call(rbind, lapply(terms, function(tm) {
    m <- as.data.frame(INLA::inla.smarginal(model_main$marginals.fixed[[tm]]))
    data.frame(term = tm, x = m$x, y = m$y)
  }))

  # 4. Assault locations (for an optional layer on the first map)
  pts <- sf::st_coordinates(sf::st_transform(assaults, 4326))

  dash <- list(
    cells = cl,
    city = sf::st_transform(sf::st_union(sf::st_geometry(city)), 4326),
    points = data.frame(lon = pts[, 1], lat = pts[, 2]),
    fixed = as.data.frame(fixed_effects),
    marg = marg,
    beta = as.matrix(beta),                                  # 1,000 joint samples of beta1 (C) and beta3 (CD)
    by_density = as.data.frame(commercial_by_density),
    density_points = density_points,
    covariate_scales = as.data.frame(covariate_scales),
    hyper = data.frame(term = rownames(model_main$summary.hyperpar), model_main$summary.hyperpar,
                       check.names = FALSE, row.names = NULL),
    scales = scales,
    window_km2 = as.numeric(sum(sf::st_area(city))) * ft2_to_km2,   # city is in US feet (crs_ft)
    made = format(Sys.time(), "%Y-%m-%d %H:%M"))

  f <- file.path(dir_out, "chicago_dashboard.rds")
  saveRDS(dash, f)
  message("Saved ", f, " (", round(file.size(f) / 1e6, 1), " MB): ", nrow(cl), " cells, ",
          nrow(dash$points), " assault points")
})
