# Project 4 - Noise Complaints in LA
# Spatial regression analysis: Moran's I, LISA, OLS/SLM/SEM
#
# Data sources (not included — see README for download links):
#   - MyLA311 Service Request Data: https://data.lacity.org
#   - ACS 5-Year Estimates: https://data.census.gov
#   - TIGER/Line tracts: fetched automatically via tigris
#   - CDC/ATSDR Social Vulnerability Index: https://www.atsdr.cdc.gov/placeandhealth/svi/

# install.packages(c("sf","dplyr","readr","readxl","ggplot2",
#                    "tmap","spdep","spatialreg","lubridate","tigris"))

# ---- Load libraries ----
library(sf)
library(dplyr)
library(readr)
library(readxl)
library(ggplot2)
library(tmap)
library(spdep)
library(spatialreg)
library(lubridate)
library(tigris)

options(tigris_use_cache = TRUE)

#--------------------------------------------------
# 0. Base path  ← update this to your local data folder
#--------------------------------------------------

base_dir <- "path/to/your/DataSets"   # <-- change this

p <- function(...) file.path(base_dir, ...)

# Helper: read "Data" file from a folder (csv or xlsx)
read_data_file <- function(folder_path, pattern = "Data") {
  f <- list.files(folder_path, pattern = pattern, full.names = TRUE)
  if (length(f) == 0) stop(paste("No file with pattern", pattern, "in", folder_path))
  f <- f[1]
  if (grepl("\\.csv$", f, ignore.case = TRUE)) {
    read_csv(f, show_col_types = FALSE)
  } else if (grepl("\\.xlsx?$", f, ignore.case = TRUE)) {
    read_excel(f)
  } else {
    stop(paste("Unknown file type for", f))
  }
}


# 1. Tracts - pull LA County tracts directly (geometry included)

tracts <- tracts(
  state  = "CA",
  county = "Los Angeles",
  year   = 2023,
  class  = "sf"
) %>%
  select(GEOID, geometry)

nrow(tracts)       # should be around 2498
head(tracts$GEOID) # should start with "06037..."


# 2. ACS population B01003 (Total population)


pop_folder   <- p("ACS 5-Year Estimates — Table B01003 (Total Population)")
acs_pop_raw  <- read_data_file(pop_folder, "B01003-Data")

acs_pop <- acs_pop_raw %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(
    GEOID     = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)),
    pop_total = suppressWarnings(as.numeric(B01003_001E))
  ) %>%
  select(GEOID, pop_total)

#--------------------------------------------------
# 3. Socioeconomic variables (all tract-level)
#--------------------------------------------------

# 3.1 Median household income (B19013)
inc_folder   <- p("Socioeconomic Variables", "Median Household Income")
acs_inc_raw  <- read_data_file(inc_folder, "B19013-Data")

acs_inc <- acs_inc_raw %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(
    GEOID      = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)),
    med_income = suppressWarnings(as.numeric(B19013_001E))
  ) %>%
  select(GEOID, med_income)

# 3.2 Tenure: owners vs renters (B25003)
rent_folder     <- p("Socioeconomic Variables", "Percent Renters")
acs_tenure_raw  <- read_data_file(rent_folder, "B25003-Data")

acs_tenure <- acs_tenure_raw %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(
    GEOID      = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)),
    owner_occ  = suppressWarnings(as.numeric(B25003_002E)),
    renter_occ = suppressWarnings(as.numeric(B25003_003E)),
    hh_total   = owner_occ + renter_occ,
    pct_renters = 100 * renter_occ / hh_total
  ) %>%
  select(GEOID, owner_occ, renter_occ, pct_renters)

# 3.3 Housing density / multi-family (B25024)
housing_folder  <- p("Socioeconomic Variables", "Housing Density  Multi-family Units")
acs_housing_raw <- read_data_file(housing_folder, "B25024-Data") %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(GEOID = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)))

acs_housing <- acs_housing_raw %>%
  select(GEOID,
         B25024_002E,  # 1-unit detached
         B25024_005E,
         B25024_006E,
         B25024_007E,
         B25024_008E,
         B25024_009E) %>%
  mutate(
    across(starts_with("B25024_"), ~ suppressWarnings(as.numeric(.)))
  ) %>%
  mutate(
    one_unit_detached = B25024_002E,
    multi_units_2_9   = B25024_005E + B25024_006E + B25024_007E,
    multi_units_10p   = B25024_008E + B25024_009E,
    multi_total       = multi_units_2_9 + multi_units_10p,
    total_units       = one_unit_detached + multi_total,
    pct_multiunit     = 100 * multi_total / total_units
  ) %>%
  select(GEOID,
         one_unit_detached,
         multi_units_2_9,
         multi_units_10p,
         pct_multiunit)

# 3.4 Age distribution 20-34 (B01001)
age_folder   <- p("Socioeconomic Variables", "Age Distribution")
acs_age_raw  <- read_data_file(age_folder, "B01001-Data") %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(GEOID = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)))

age_cols <- intersect(
  c("B01001_007E","B01001_008E","B01001_009E","B01001_010E",
    "B01001_031E","B01001_032E","B01001_033E","B01001_034E"),
  names(acs_age_raw)
)

acs_age <- acs_age_raw %>%
  select(GEOID, all_of(age_cols)) %>%
  mutate(
    across(all_of(age_cols), ~ suppressWarnings(as.numeric(.)))
  ) %>%
  mutate(
    age20_34 = rowSums(across(all_of(age_cols)), na.rm = TRUE)
  ) %>%
  select(GEOID, age20_34)

# 3.5 Education (S1501 - % bachelor+)
edu_folder   <- p("Socioeconomic Variables", "Education")
acs_edu_raw  <- read_data_file(edu_folder, "S1501-Data") %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(GEOID = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)))

acs_edu <- acs_edu_raw %>%
  select(GEOID, pct_bachplus = S1501_C01_015E) %>%
  mutate(
    pct_bachplus = suppressWarnings(as.numeric(pct_bachplus))
  )

# 3.6 Poverty rate (S1701 - % below poverty)
pov_folder   <- p("Socioeconomic Variables", "Poverty Rate")
acs_pov_raw  <- read_data_file(pov_folder, "S1701-Data") %>%
  filter(grepl("Census Tract", NAME)) %>%
  mutate(GEOID = substr(GEO_ID, nchar(GEO_ID) - 10, nchar(GEO_ID)))

acs_pov <- acs_pov_raw %>%
  select(GEOID, pct_poverty = S1701_C03_001E) %>%
  mutate(
    pct_poverty = suppressWarnings(as.numeric(pct_poverty))
  )

# 3.7 Social Vulnerability Index (California.csv)
svi_folder <- p("Social Vulnerability Index")
svi_file   <- list.files(svi_folder, pattern = "California", full.names = TRUE)[1]

if (grepl("\\.csv$", svi_file, ignore.case = TRUE)) {
  svi_ca_raw <- read_csv(svi_file, show_col_types = FALSE)
} else {
  svi_ca_raw <- read_excel(svi_file)
}

svi_ca <- svi_ca_raw %>%
  mutate(GEOID = sprintf("%011s", as.character(FIPS))) %>%
  select(GEOID,
         svi_overall = RPL_THEMES)

#--------------------------------------------------
# 4. Merge ACS + area
#--------------------------------------------------

tract_area <- st_area(tracts)
area_df    <- data.frame(GEOID = tracts$GEOID,
                         area_m2 = as.numeric(tract_area))

acs_all <- acs_pop %>%
  left_join(acs_inc,    by = "GEOID") %>%
  left_join(acs_tenure, by = "GEOID") %>%
  left_join(acs_housing,by = "GEOID") %>%
  left_join(acs_age,    by = "GEOID") %>%
  left_join(acs_edu,    by = "GEOID") %>%
  left_join(acs_pov,    by = "GEOID") %>%
  left_join(svi_ca,     by = "GEOID") %>%
  left_join(area_df,    by = "GEOID") %>%
  mutate(
    pct_young   = 100 * age20_34 / pop_total,
    pop_density = pop_total / (area_m2 / 1e6)  # people per km2
  )


#--------------------------------------------------
# 5. 311 complaints
#--------------------------------------------------

la311_path <- list.files(base_dir,
                         pattern = "MyLA311_Service_Request_Data",
                         full.names = TRUE)[1]

if (grepl("\\.csv$", la311_path, ignore.case = TRUE)) {
  la311 <- read_csv(la311_path, show_col_types = FALSE)
} else {
  la311 <- read_excel(la311_path)
}

compl311 <- la311 %>%
  mutate(
    date = lubridate::parse_date_time(
      CreatedDate,
      orders = c("mdy HMS", "mdy HM", "mdy",
                 "ymd HMS", "ymd HM", "ymd"),
      tz = "UTC"
    )
  ) %>%
  filter(!is.na(date),
         !is.na(Latitude),
         !is.na(Longitude)) %>%
  select(date, RequestType, Latitude, Longitude)

nrow(compl311)

# Turn into sf points and join to tracts
compl_pts <- st_as_sf(compl311,
                      coords = c("Longitude", "Latitude"),
                      crs = 4326) %>%
  st_transform(st_crs(tracts))

compl_pts_joined <- st_join(compl_pts, tracts, join = st_within) %>%
  filter(!is.na(GEOID))

# Count complaints per tract
noise_counts <- compl_pts_joined %>%
  st_drop_geometry() %>%
  group_by(GEOID) %>%
  summarise(noise_n = n())


#--------------------------------------------------
# 6. Combine tracts + ACS + noise
#--------------------------------------------------

tracts_data <- tracts %>%
  left_join(acs_all,     by = "GEOID") %>%
  left_join(noise_counts,by = "GEOID") %>%
  mutate(
    noise_n    = ifelse(is.na(noise_n), 0, noise_n),
    noise_rate = 1000 * noise_n / pop_total
  )

# Dataset for modeling (complete cases)
tracts_model <- tracts_data %>%
  filter(!is.na(med_income),
         !is.na(pct_renters),
         !is.na(pct_young),
         !is.na(noise_rate))

#--------------------------------------------------
# 7. EDA
#--------------------------------------------------

summary(tracts_model$noise_rate)

tracts_df <- st_drop_geometry(tracts_model)

ggplot(tracts_df, aes(x = noise_rate)) +
  geom_histogram(bins = 30) +
  labs(title = "Noise complaint rate per 1,000 residents",
       x = "Noise complaints per 1,000 residents",
       y = "Number of tracts")

ggplot(tracts_df, aes(x = med_income, y = noise_rate)) +
  geom_point(alpha = 0.4) +
  labs(x = "Median household income (USD)",
       y = "Noise complaint rate")

#--------------------------------------------------
# 8. Spatial weights + Global Moran's I + LISA
#--------------------------------------------------

tracts_sp <- as(tracts_model, "Spatial")

nb_queen <- poly2nb(tracts_sp)
lw_queen <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)

moran_global <- moran.test(tracts_sp$noise_rate, lw_queen, zero.policy = TRUE)
moran_global

local_m <- localmoran(tracts_sp$noise_rate, lw_queen, zero.policy = TRUE)

tracts_model$local_I <- local_m[, 1]
p_col_index <- grep("^Pr\\(", colnames(local_m))[1]
tracts_model$local_p <- local_m[, p_col_index]

noise_mean <- mean(tracts_model$noise_rate, na.rm = TRUE)

tracts_model <- tracts_model %>%
  mutate(
    noise_centered = noise_rate - noise_mean,
    lag_noise      = lag.listw(lw_queen, noise_rate, zero.policy = TRUE),
    lag_centered   = lag_noise - noise_mean,
    lisa_cluster = case_when(
      noise_centered > 0 & lag_centered > 0 & local_p <= 0.05 ~ "High-High",
      noise_centered < 0 & lag_centered < 0 & local_p <= 0.05 ~ "Low-Low",
      noise_centered > 0 & lag_centered < 0 & local_p <= 0.05 ~ "High-Low",
      noise_centered < 0 & lag_centered > 0 & local_p <= 0.05 ~ "Low-High",
      TRUE ~ "Not significant"
    )
  )

#--------------------------------------------------
# 9. Maps
#--------------------------------------------------

tmap_mode("plot")

map_noise <- tm_shape(tracts_model) +
  tm_polygons("noise_rate", style = "quantile", n = 5,
              palette = "Reds",
              title = "Noise complaints per 1,000 residents") +
  tm_layout(title = "Noise Complaint Rate by Census Tract")

map_lisa <- tm_shape(tracts_model) +
  tm_polygons("lisa_cluster",
              palette = c("High-High" = "red",
                          "Low-Low"  = "blue",
                          "High-Low" = "orange",
                          "Low-High" = "lightblue",
                          "Not significant" = "grey80"),
              title = "LISA cluster") +
  tm_layout(title = "Local Moran's I Clusters")

map_noise
map_lisa

tmap_save(map_noise, p("Map_NoiseRate.png"), dpi = 300)
tmap_save(map_lisa,  p("Map_LISA_Clusters.png"), dpi = 300)

#--------------------------------------------------
# 10. OLS and spatial regression models
#--------------------------------------------------

ols_model <- lm(
  noise_rate ~ med_income + pct_renters +
    pct_young + pct_multiunit + pct_poverty + svi_overall,
  data = tracts_model
)
summary(ols_model)

ols_resid <- residuals(ols_model)
moran_ols_resid <- moran.test(ols_resid, lw_queen, zero.policy = TRUE)
moran_ols_resid

slm_model <- lagsarlm(
  noise_rate ~ med_income + pct_renters +
    pct_young + pct_multiunit + pct_poverty + svi_overall,
  data  = tracts_model,
  listw = lw_queen,
  zero.policy = TRUE
)
summary(slm_model)

sem_model <- errorsarlm(
  noise_rate ~ med_income + pct_renters +
    pct_young + pct_multiunit + pct_poverty + svi_overall,
  data  = tracts_model,
  listw = lw_queen,
  zero.policy = TRUE
)
summary(sem_model)

AIC(ols_model, slm_model, sem_model)

#--------------------------------------------------
# 11. Export outputs for ArcGIS Pro
#--------------------------------------------------

out_dir <- file.path(base_dir, "Outputs_for_ArcGIS")
dir.create(out_dir, showWarnings = FALSE)

tracts_model_export <- tracts_model %>%
  mutate(
    ols_resid = residuals(ols_model),
    slm_resid = residuals(slm_model),
    sem_resid = residuals(sem_model)
  )

gpkg_path <- file.path(out_dir, "NoiseProject.gpkg")

st_write(tracts_model_export, dsn = gpkg_path,
         layer = "tracts_model_results", delete_layer = TRUE)
st_write(tracts_data, dsn = gpkg_path,
         layer = "tracts_all_tracts", delete_layer = TRUE)
st_write(compl_pts_joined, dsn = gpkg_path,
         layer = "complaints_points_with_GEOID", delete_layer = TRUE)
st_write(compl_pts, dsn = gpkg_path,
         layer = "complaints_points_raw", delete_layer = TRUE)

# Attribute tables as CSVs
write_csv(st_drop_geometry(tracts_model_export),
          file.path(out_dir, "tracts_model_results_table.csv"))
write_csv(st_drop_geometry(tracts_data),
          file.path(out_dir, "tracts_all_tracts_table.csv"))

# Model coefficient tables
ols_coef <- as.data.frame(summary(ols_model)$coefficients)
ols_coef$term <- rownames(ols_coef); rownames(ols_coef) <- NULL
write_csv(ols_coef[, c("term", names(ols_coef)[names(ols_coef) != "term"])],
          file.path(out_dir, "OLS_coefficients.csv"))

slm_coef <- as.data.frame(summary(slm_model)$Coef)
slm_coef$term <- rownames(slm_coef); rownames(slm_coef) <- NULL
write_csv(slm_coef[, c("term", names(slm_coef)[names(slm_coef) != "term"])],
          file.path(out_dir, "SLM_coefficients.csv"))

sem_coef <- as.data.frame(summary(sem_model)$Coef)
sem_coef$term <- rownames(sem_coef); rownames(sem_coef) <- NULL
write_csv(sem_coef[, c("term", names(sem_coef)[names(sem_coef) != "term"])],
          file.path(out_dir, "SEM_coefficients.csv"))

aic_tbl <- as.data.frame(AIC(ols_model, slm_model, sem_model))
aic_tbl$model <- rownames(aic_tbl); rownames(aic_tbl) <- NULL
write_csv(aic_tbl[, c("model", names(aic_tbl)[names(aic_tbl) != "model"])],
          file.path(out_dir, "Model_AIC_comparison.csv"))

moran_tbl <- data.frame(
  moran_I     = as.numeric(moran_global$estimate[["Moran I statistic"]]),
  expectation = as.numeric(moran_global$estimate[["Expectation"]]),
  variance    = as.numeric(moran_global$estimate[["Variance"]]),
  p_value     = moran_global$p.value
)
write_csv(moran_tbl, file.path(out_dir, "Global_MoransI_summary.csv"))
