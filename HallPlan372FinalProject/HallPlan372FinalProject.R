library(tidyverse)
library(sf)
library(stringr)


zp24 <- st_read("data/ZoningParcel24.gpkg")

zp16 <- st_read("data/ZoningParcel16.gpkg")



zp16 <- zp16 |>
  rename(Zone16 = ZONE_CLASS)

zp24 <- zp24 |>
  rename(Zone24 = ZONE_CLASS)
# rename zoning classification to the dedicated year


z16_tbl <- zp16 |>
  st_drop_geometry() |>
  select(TAXPIN, Zone16) |>     
  distinct(TAXPIN, .keep_all = TRUE)
# drop geometry and other columns in order to join by taxpin
# discard duplicates


parcels_combined <- zp24 |>
  left_join(z16_tbl, by = "TAXPIN")
# join parcles by taxpin

rank_baltimore_res <- function(z) {
  z_clean <- str_to_upper(str_replace_all(z, "[\\s-]+", ""))
  case_when(
    z_clean %in% c("RC2", "RC3", "RC4", "RC6", "RC7", "RC8", "RC20", "RC50") ~ 1,
    z_clean == "RC5"    ~ 2,
    z_clean == "DR1"    ~ 3,
    z_clean == "DR2"    ~ 4,
    z_clean == "DR3.5"  ~ 5,
    z_clean == "DR5.5"  ~ 6,
    z_clean == "DR10.5" ~ 7,
    z_clean == "DR16"   ~ 8,
    z_clean == "RAE1"   ~ 9,
    z_clean == "RAE2"   ~ 10,
    TRUE ~ NA_real_ )}
# creates a function that normalizes the zoning code names and also gives each type of 
## residential zoning a numerical classification based on density
# also marks non residential as NA

res_parcels <- parcels_combined |>
  mutate(z16_clean = str_to_upper(str_trim(Zone16)),
    z24_clean = str_to_upper(str_trim(Zone24)),
    rank_16 = rank_baltimore_res(z16_clean),
    rank_24 = rank_baltimore_res(z24_clean)) |>
  filter(!is.na(rank_16), !is.na(rank_24)) |>
  mutate(rank_diff = rank_24 - rank_16,
    res_change_type = case_when(rank_diff > 0 ~ "Upzoned", rank_diff < 0 ~ "Downzoned",
      z16_clean != z24_clean ~ "Lateral RC Change",
      TRUE ~ "Unchanged"),
    transition = if_else(res_change_type != "Unchanged",
      paste(z16_clean, "->", z24_clean),
      "Unchanged"))
# scores parcels that have changed zoning status
# sorts scores into categories of "Upzoned", "Downzoned", "Lateral RC Change", and "Unchanged"
# records zoning change path


res_parcels$gis_acres <- as.numeric(st_area(res_parcels$geom)) / 43560
# calculate square feet for each parcel

res_clean_tbl <- res_parcels |>
  st_drop_geometry() |>
  group_by(PIN) |>
  summarise(
    z16_clean = first(z16_clean),
    z24_clean = first(z24_clean),
    rank_16 = first(rank_16),
    rank_24 = first(rank_24),
    rank_diff = first(rank_diff),
    res_change_type = first(res_change_type),
    transition = first(transition),
    gis_acres = first(gis_acres),
    units_on_parcel = n(),
    parcel_total_value = sum(TOTAL_VALU, na.rm = TRUE),
    .groups = "drop") |>
  mutate(val_per_acre = parcel_total_value / gis_acres) |>
  filter(gis_acres >= 0.05, parcel_total_value > 1000)
# grab first unit for each identifier and counts units to calculate total value
# calculate value per acre and filter out unnecessary columns
# gets rid of parcels too small for actual use

res_clean_tbl |>
  group_by(res_change_type) |>
  summarise(parcels = n(),
    total_acres = round(sum(gis_acres, na.rm = TRUE), 1),
    median_acres = round(median(gis_acres, na.rm = TRUE), 2),
    median_total_value = round(median(parcel_total_value, na.rm = TRUE), 0),
    median_val_per_acre = round(median(val_per_acre, na.rm = TRUE), 0),
    .groups = "drop")
# count parcels for each category
# calculate how much land is affected by each category
# finds median lot size for each category
# finds median value for each category
# finds median value per acre for each category

res_clean_tbl$res_change_type <- relevel(factor(res_clean_tbl$res_change_type), ref = "Unchanged")
# creates unchanged parcels as the reference for the model

upzone_model <- lm(
  log(val_per_acre) ~ res_change_type + factor(z16_clean) + log(gis_acres),
  data = res_clean_tbl)
# value per acre for upzoned, downzoned, and rc change parcels against unchanged parcels
# only compares parcels that started out as the same zoning classification
# account for value differences in lot size with log relationship

summary(upzone_model)


res_clean_tbl |>
  group_by(res_change_type) |>
  summarise(med_val = median(val_per_acre, na.rm = TRUE)) |>
  ggplot(aes(x = reorder(res_change_type, med_val), y = med_val, fill = res_change_type)) +
  geom_col(show.legend = FALSE) +
  scale_y_continuous(labels = function(x) paste0("$", format(x, big.mark = ",", scientific = FALSE))) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Median Value per Acre", x = NULL, y = "Dollars per Acre")
# creates plot of median value per acre 
# sorts them by dollar value and puts labels in dollars

tibble(term = names(coef(upzone_model)),
  pct  = (exp(coef(upzone_model)) - 1) * 100) |>
  filter(str_detect(term, "^res_change_type")) |>
  mutate(term = str_remove(term, "^res_change_type")) |>
  ggplot(aes(x = reorder(term, pct), y = pct, fill = term)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  theme_minimal() +
  labs(title = "% Difference vs. Unchanged Parcels", x = NULL, y = "Percent Change (%)")
# pull names and estimates from model and convert to percentages
# fix labels

res_clean_tbl |>
  count(res_change_type, sort = TRUE) |>
  mutate(pct = round(n / sum(n) * 100, 2))
# counts and percentages for changes

res_clean_tbl |>
  filter(res_change_type != "Unchanged") |>
  count(res_change_type, transition, sort = TRUE) |>
  head(15)
# most common changes
