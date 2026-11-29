
# ==================================================
# CASA0005 GIS - Week 3 Homework
# North Korea Climate Change Analysis
# Model: ACCESS-CM2
# Period: 2081-2100
# Scenarios: SSP1-2.6 and SSP5-8.5
# ==================================================

# 1. Load packages
library(sf)
library(terra)
library(dplyr)
library(tidyr)
library(ggplot2)

# 2. Load North Korea boundary
north_korea <- st_read(
  "week03/data/gadm41_PRK.gpkg",
  layer = "ADM_ADM_0"
)

# 3. Load world cities
world_cities <- st_read(
  "week03/data/World_Cities.geojson"
)

# 4. Select cities within North Korea
nk_cities <- st_filter(
  world_cities,
  north_korea,
  .predicate = st_intersects
)

# 5. Load climate rasters
ssp1 <- rast(
  "week03/data/wc2.1_2.5m_tmax_ACCESS-CM2_ssp126_2081-2100.tif"
)

ssp5 <- rast(
  "week03/data/wc2.1_2.5m_tmax_ACCESS-CM2_ssp585_2081-2100.tif"
)

# 6. Crop rasters to North Korea
nk_boundary <- vect(north_korea)

ssp1_nk <- crop(ssp1, nk_boundary, mask = TRUE)
ssp5_nk <- crop(ssp5, nk_boundary, mask = TRUE)

# 7. Extract monthly temperatures for cities
nk_points <- vect(nk_cities)

temp_ssp1 <- terra::extract(ssp1_nk, nk_points)
temp_ssp5 <- terra::extract(ssp5_nk, nk_points)

# 8. Compare July maximum temperatures
climate_comparison <- data.frame(
  City = nk_cities$CITY_NAME,
  SSP1_July = temp_ssp1$tmax07,
  SSP5_July = temp_ssp5$tmax07
) %>%
  mutate(
    Temperature_Difference = SSP5_July - SSP1_July
  )

# 9. July descriptive statistics
july_stats <- climate_comparison %>%
  summarise(
    Mean = mean(Temperature_Difference),
    Minimum = min(Temperature_Difference),
    Maximum = max(Temperature_Difference),
    SD = sd(Temperature_Difference)
  ) %>%
  mutate(across(everything(), ~round(.x, 2)))

# 10. Calculate monthly differences
monthly_difference <- data.frame(
  City = nk_cities$CITY_NAME,
  temp_ssp5[, -1] - temp_ssp1[, -1]
)

# 11. Calculate city-level annual mean differences
city_stats <- monthly_difference %>%
  mutate(
    Mean_Difference = rowMeans(
      select(., starts_with("tmax")),
      na.rm = TRUE
    )
  ) %>%
  select(City, Mean_Difference) %>%
  arrange(desc(Mean_Difference)) %>%
  mutate(Mean_Difference = round(Mean_Difference, 2))

# 12. Calculate monthly descriptive statistics
monthly_stats <- monthly_difference %>%
  select(starts_with("tmax")) %>%
  summarise(
    across(
      everything(),
      list(
        Mean = ~mean(.x, na.rm = TRUE),
        Min = ~min(.x, na.rm = TRUE),
        Max = ~max(.x, na.rm = TRUE),
        SD = ~sd(.x, na.rm = TRUE)
      )
    )
  )

# 13. Reshape monthly statistics
monthly_stats_table <- monthly_stats %>%
  pivot_longer(
    cols = everything(),
    names_to = c("Month", ".value"),
    names_pattern = "tmax(\\d{2})_(.*)"
  ) %>%
  mutate(
    Month = month.name[as.integer(Month)]
  ) %>%
  mutate(
    across(c(Mean, Min, Max, SD), ~round(.x, 2))
  )

# 14. Create city comparison chart
climate_plot <- ggplot(
  city_stats,
  aes(
    x = reorder(City, Mean_Difference),
    y = Mean_Difference
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Projected Tmax Differences in North Korea",
    subtitle = "SSP5-8.5 minus SSP1-2.6, 2081-2100",
    x = "City",
    y = "Mean Temperature Difference (°C)"
  ) +
  theme_minimal()

print(climate_plot)

# 15. Save results
write.csv(
  city_stats,
  "week03/outputs/north_korea_city_statistics.csv",
  row.names = FALSE
)

write.csv(
  july_stats,
  "week03/outputs/north_korea_july_statistics.csv",
  row.names = FALSE
)

write.csv(
  monthly_stats_table,
  "week03/outputs/north_korea_monthly_statistics.csv",
  row.names = FALSE
)

ggsave(
  "week03/outputs/north_korea_temperature_comparison.png",
  plot = climate_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# 16. Display results
print(climate_comparison)
print(july_stats)
print(city_stats)
print(monthly_stats_table)
