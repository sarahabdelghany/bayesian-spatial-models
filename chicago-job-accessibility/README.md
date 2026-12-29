# Job accessibility and long commutes in the Chicago region

**Question.** In a region with many job centres, is the share of commutes longer than 45 minutes better explained by jobs nearby, by regional reach, or by the balance of jobs and working residents?

**Method.** Cumulative job accessibility by census tract at two scales, a 15-minute walk and a 28-minute drive, with travel times computed on the OpenStreetMap network between population-weighted and job-weighted tract centres. Binomial regression of long commutes with a BYM2 spatial random effect, fitted with R-INLA. Gini coefficients describe how evenly each measure is distributed.

**Data.** All downloaded by the script:

- American Community Survey 2020-2024, table B08303 (travel time to work); a Census API key is required (see the main README)
- LODES 2023 workplace and residence files for Illinois
- Census 2020 tract centres of population and block geometries
- OpenStreetMap extract for Illinois (Geofabrik)

**Run.** Open `analysis.R` and run it. The two travel-time matrices take the longest. Set `pilot_cook_county_only <- TRUE` for a faster run on Cook County only.
