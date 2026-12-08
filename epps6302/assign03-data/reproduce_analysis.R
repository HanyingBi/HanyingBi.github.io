# Reproduce the analysis from the saved data without an API request.
# Run from the directory containing assign03.qmd.
library(sf)
library(dplyr)
library(ggplot2)
acs_wide <- readRDS("assign03-data/acs_TX_2024.rds")

income_map <- ggplot(acs_wide) +
  geom_sf(aes(fill = incomeE), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(name = "Median Household\nIncome",
                       labels = scales::label_dollar()) +
  labs(title = "Median Household Income across Texas Counties",
       subtitle = "2020–2024 ACS 5-Year Estimates",
       caption = "Source: U.S. Census Bureau via tidycensus") +
  theme_minimal()
income_map

county_data <- acs_wide %>% st_drop_geometry() %>%
  filter(is.finite(pov_rate))
top10 <- county_data %>% arrange(desc(pov_rate)) %>%
  select(NAME, pov_rate, pov_moe, povE, povM) %>% slice_head(n = 10)
bottom10 <- county_data %>% arrange(pov_rate) %>%
  select(NAME, pov_rate, pov_moe, povE, povM) %>% slice_head(n = 10)
top10
bottom10

uncertainty_check <- bottom10 %>%
  filter(NAME %in% c("Rockwall County, Texas", "Sterling County, Texas")) %>%
  mutate(lower_ci = pmax(0, pov_rate - pov_moe),
         upper_ci = pmin(1, pov_rate + pov_moe)) %>%
  select(NAME, pov_rate, pov_moe, lower_ci, upper_ci)
uncertainty_check
max(uncertainty_check$lower_ci) <= min(uncertainty_check$upper_ci)
