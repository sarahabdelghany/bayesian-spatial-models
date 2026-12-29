# Bayesian spatial models of cities

Three studies in Bayesian spatial statistics, written in R with R-INLA during doctoral coursework in 2026. Each folder holds one study: the analysis script and a short note on its question, data and method.

| Folder | Question | Model |
|---|---|---|
| `zurich-night-heat` | How does night-time heat vary across Zurich, and where does it exceed a threshold with high probability? | Geostatistical model (SPDE), spatial block cross-validation, joint excursion sets |
| `chicago-street-assaults` | Does residential density change the association between commercial land use and street assaults? | Log-Gaussian Cox process on a grid |
| `chicago-job-accessibility` | Do local or regional job accessibility and jobs-housing balance explain long commutes? | Binomial regression with a BYM2 spatial effect |

Write-ups with maps and results: <https://sarahabdelghany.github.io/research/>

## Running the scripts

- R 4.3 or later. Each script installs the CRAN packages it needs and R-INLA from its own repository.
- Data files are not stored here. Each study's README names the sources and where the script expects the files.
- The two Chicago scripts use the US Census API. Request a free key at <https://api.census.gov/data/key_signup.html> and add the line `CENSUS_API_KEY=your_key` to your `.Renviron` file. The key is never written in a script.

## Authorship

Study design, data assembly, model choices and interpretation: Sarah Mika'il Abdelghany. The R code was written with AI assistance and run, checked and revised by the author.

© 2026 Sarah Mika'il Abdelghany. All rights reserved.
