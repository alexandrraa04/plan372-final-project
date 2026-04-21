# ============================================
# Final Project: Internet Access $ Income (NC)
# Author: Alexandra Carrisoza 
# ============================================

# ====================
# 1. Load libraries
# ====================
library(tidyverse)
library(sf)
library(ggspatial)
library(tidycensus)

# =============
# 2. Read data 
# =============

# This pulls census tract-level data for North Carolina
# Variables:
# - median_income: median household income
# - total_households: total number of households
# - no_internet: households with no internet access

nc_data <- get_acs(geography = "tract", state = "NC", survey = "acs5", year = 2023,
                   variables = c(median_income = "B19013_001",
                                 total_households = "B28002_001",
                                 no_internet = "B28002_013"),
                   geometry = TRUE, output = "wide")

# ======================
# 3. Clean data
# ======================

# Create percentage of households without internet
# Rename variables for easier use
# Remove missing values

nc_data <- nc_data |>
  mutate(no_internet_pct = (no_internetE / total_householdsE) * 100) |>
  rename(median_income = median_incomeE) |>
  filter(!is.na(median_income), !is.na(no_internet_pct))

# ==================
# 4. Histogram
# ==================

# Shows the distribution of internet access across census tracts

ggplot(nc_data, aes(x = no_internet_pct)) +
  geom_histogram(bins = 30) +
  labs(title = "Figure 1. Distribution of Households Without Internet Access",
       x = "% without internet", y = "Count")

# =================
# 5. Scatterplot
# =================

# Shows relationship between income and internet access

ggplot(nc_data |> st_drop_geometry(), aes(x = median_income, y = no_internet_pct)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm") +
  labs(title = "Figure 2. Income vs Internet Access")

# ==========
# 6. Map
# ==========

# Displays spatial distribution of internet access across NC

nc_map <- st_transform(nc_data, 32119)

ggplot(nc_data) +
  geom_sf(aes(fill = no_internet_pct), color = NA) +
  labs(title = "Figure 3. % Without Internet by Census Tract")
# =================
# 7. Regression
# =================

# Examines relationship between income and lack of internet access
# View regression results

internet_model <- lm(no_internet_pct ~ median_income, data = nc_data)
summary(internet_model)

# ===========================
# 8. Regression Table
# ===========================

# Extracts coefficients into a clean table for reporting

coefficients_table <- as.data.frame(summary(internet_model)$coefficients)
coefficients_table