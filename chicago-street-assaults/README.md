# Mixed land use and street assaults in Chicago

**Question.** Does residential density make commercial streets safer, through more eyes on the street, or less safe, by bringing more people together?

**Method.** Street assaults in 2023 as a point pattern, modelled as a log-Gaussian Cox process on a regular grid with R-INLA. Covariates: commercial land share, residential density, their interaction, and poverty. Robustness checks with other grid sizes, daytime population and a second crime type.

**Data.** The script expects these in a `data` folder beside it:

- `crimes_2023.csv`: City of Chicago crime records for 2023 (Chicago Data Portal)
- `LUI2023/`: CMAP Land Use Inventory shapefile
- Census population and poverty (American Community Survey) and LODES workplace jobs are downloaded by the script; a Census API key is required (see the main README)

**Dashboard.** `dashboard/chicago_dashboard.Rmd` is the source of the interactive dashboard (flexdashboard). It reads `output/chicago_dashboard.rds`, which `dashboard/chicago_dashboard_export.R` writes when run in the same R session after `analysis.R`. The rendered dashboard is on the study's page of the website.

**Run.** Open `analysis.R`, set R's working directory to this folder, and run it.
