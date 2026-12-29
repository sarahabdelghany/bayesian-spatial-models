# Night-time heat across Zurich

**Question.** Official weather stations are too sparse to show how heat varies inside a city. This study maps how much warmer each part of Zurich stays at night than a reference station outside it, and marks the areas that exceed a threshold with high joint probability.

**Method.** Bayesian geostatistical model fitted with R-INLA (SPDE approach), covariates from land cover, building and vegetation height and terrain, five-fold spatial block cross-validation, and joint excursion sets for the heat-risk zones.

**Data, not included.** The script expects these in a `data` folder beside it:

- City of Zurich (UGZ) sensor network temperature measurements, as a Parquet file, and the station locations
- Cadastral survey land cover (Amtliche Vermessung) for the city and canton of Zurich
- swisstopo boundaries, building and terrain models, and the national vegetation height model (read online)
- MeteoSwiss hourly and daily station records

File names are listed in section 1 of `analysis.R`.

**Run.** Open `analysis.R`, set R's working directory to this folder, and run it. Slow intermediate results are cached in `data/cache`; outputs are written to `output/`.
