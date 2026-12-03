library(sf)
library(dplyr)
library(tidycensus)
library(stringr)
library(tidyr)
library(ggplot2)   
library(corrplot) 
library(tidyverse)


setwd("/Users/aabdullah/Downloads")
getwd()

# load buildings from downloaded CSV
buildings <- read.csv("affhousing.csv")

#query dataset to only show projects that started between 2014 and 2024
clean_buildings <- buildings %>%
  mutate(across(where(is.numeric), ~replace_na(., 0)),
         Project.Start.Date = mdy(Project.Start.Date),   # for month/day/year text
         year = year(Project.Start.Date)) %>%
  filter(year %in% 2014:2024)


#summarize buildings by cd
buildings_by_cd <- clean_buildings %>%
  group_by(Community.Board) %>%
  mutate(across(where(is.numeric), ~replace_na(., 0))
  ) %>%
  summarize(
    Extremely.Low.Income.Units_sum = sum(Extremely.Low.Income.Units),
    Very.Low.Income.Units_sum = sum(Very.Low.Income.Units),
    Low.Income.Units_sum = sum(Low.Income.Units),
    Moderate.Income.Units_sum = sum(Moderate.Income.Units),
    Middle.Income.Units_sum = sum(Middle.Income.Units)
  )

buildings_by_cd <- buildings_by_cd %>%
  mutate(total_units_sum = rowSums(
    across(c(
      Extremely.Low.Income.Units_sum,
      Very.Low.Income.Units_sum,
      Low.Income.Units_sum,
      Moderate.Income.Units_sum,
      Middle.Income.Units_sum
    )))
  )


# add census data 
census_api_key("16a14cc5217aa73c0f9a8d2fff09822427f8ce84")

# pulling from the 2024 acs 5-year survey data. 2020-2024. B19013_001E is median household income and B25001_001E is the total housing units
tracts <- get_acs(geography = "tract",
                  variables = c(
                    median_income = "B19013_001E", 
                    total_housing_units = "B25001_001E", 
                    total_households = "B11001_001E",
                    household_size = "S1101_C01_002E"),
                  year = 2024,
                  state = "NY",
                  county = c("Bronx", "Kings", "New York", "Queens", "Richmond"), 
                  geometry = TRUE,
                  output = "wide")
plot(tracts)


# load boundaries from spatial file, direct from API
cd_boundaries <- st_read("https://data.cityofnewyork.us/api/v3/views/xn3r-zk6y/query.geojson")
plot(cd_boundaries, max.plot = 12)


# spatial join to district boundaries
tracts_by_district <- st_join(x = cd_boundaries, 
                              y = tracts %>% 
                                st_transform(crs = 4326) %>%  # a GIS thing...matching the 'coordinate reference system' so these two layers can map together
                                st_centroid(),  # calcuating the center of each tract, so we don't have any tract split across two community boards
                              join = st_intersects)

#again summarize by cd. did a weighted mean of the median income by accounting for total households of each census tract. felt more accurate than mean.
income_by_cd <- tracts_by_district %>%
  group_by(cdta2020) %>%
  summarize(
    mean_tract_median_income = weighted.mean(
      median_income,
      total_households,
      na.rm = TRUE),
    total_housing_units = sum(total_housing_units, na.rm = TRUE),
    household_size = mean(household_size, na.rm = TRUE)
  ) %>%
  st_drop_geometry()

# and join all together
final <- left_join(x = buildings_by_cd %>%
                     # one source uses hyphens in the CD code but the other doesn't (e.g., MN01 vs. MN-01)
                     # of course NYC doesn't standardize its own data! 
                     mutate(Community.Board = str_remove_all(Community.Board, "-")),
                   y = income_by_cd, 
                   by = c("Community.Board" = "cdta2020"))

#clean cdta2020 data in boundaries dataset
map_final <- cd_boundaries %>%
  mutate(Community.Board = str_remove_all(cdta2020, "-")) %>%
  left_join(
    final, 
    by = "Community.Board"
  ) %>%
  st_transform(crs = 4326) # WGS84 for ggplot

plot(map_final["total_units_sum"])

#plot each AF unit income band onto a map of community districts
map_long <- map_final %>%
  st_drop_geometry() %>% 
  select(Community.Board, ends_with("_sum")) %>%
  select(-total_units_sum) %>%
  pivot_longer(
    cols = ends_with("_sum"),
    names_to = "income_band",
    values_to = "units") %>%
  mutate(income_band = recode(income_band,
      "Extremely.Low.Income.Units_sum" = "Extremely Low",
      "Very.Low.Income.Units_sum" = "Very Low",
      "Low.Income.Units_sum" = "Low",
      "Moderate.Income.Units_sum" = "Moderate",
      "Middle.Income.Units_sum" = "Middle"),
    income_band = factor(
      income_band,
      levels = c("Extremely Low", "Very Low", "Low", "Moderate", "Middle"))) %>%
  left_join(
    map_final %>% 
      select(Community.Board, geometry),
    by = "Community.Board") %>%
  st_as_sf()

#plot the five maps
ggplot(map_long) +
  geom_sf(aes(fill = units), color = "white", size = 0.2) +
  facet_wrap(~ income_band) +
  scale_fill_viridis_c(labels = scales::comma, option = "magma") +
  labs(
    title = "Affordable Housing Units by Income Band, 2014-2024",
    subtitle = "Units by Community District",
    fill = "Units"
  ) +
  theme_minimal() +
  theme(axis.text = element_blank())



#let's examine the types of affordable housing being built, by income band
##looking at total AF housing citywide
table <- final %>%
  summarise(across(
    c(Extremely.Low.Income.Units_sum,
      Very.Low.Income.Units_sum,
      Low.Income.Units_sum,
      Moderate.Income.Units_sum,
      Middle.Income.Units_sum),
    ~ sum(.x, na.rm = TRUE))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "income_band",
    values_to = "total_units"
  ) %>%
  mutate(
    income_band = recode(
      income_band,
      "Extremely.Low.Income.Units_sum" = "Extremely Low",
      "Very.Low.Income.Units_sum" = "Very Low",
      "Low.Income.Units_sum" = "Low",
      "Moderate.Income.Units_sum" = "Moderate",
      "Middle.Income.Units_sum" = "Middle"
    ),
    income_band = factor(
      income_band,
      levels = c("Extremely Low", "Very Low", "Low",
                 "Moderate", "Middle")
    ))

##turn values into percentages
table <- table %>%
  mutate(
    percentage = total_units / sum(total_units) * 100,
    label = paste0(round(percentage, 1), "%")
  )

ggplot(table, aes(x = "", y = total_units, fill = income_band)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5)
  ) +
  labs(
    title = "Affordable Housing Production by Income Band",
    subtitle = "Distribution of units produced between 2014 and 2024, as % of the total",
    fill = "Income Band") +
  theme_void() + 
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    legend.position = "right") +
  scale_fill_manual(values = c(
  "Extremely Low" = "#8C2981",
  "Very Low" = "#FCFDBF",
  "Low" = "#298C84",
  "Moderate" = "#8C7929",
  "Middle" = "#C9FFFA"))



#let's now look at relative distribution of AF by income band
##Is there a relationship between the distribution per income band with household income?
counts_table <- final %>%
  select(
    mean_tract_median_income,
    ends_with(".Units_sum")
  ) %>%
  pivot_longer(
    cols = ends_with(".Units_sum"),
    names_to = "income_band",
    values_to = "sum"
  ) %>%
  mutate(
    income_band = recode(
      income_band,
      "Extremely.Low.Income.Units_sum" = "Extremely Low Income Units",
      "Very.Low.Income.Units_sum" = "Very Low Income Units",
      "Low.Income.Units_sum" = "Low Income Units",
      "Moderate.Income.Units_sum" = "Moderate Income Units",
      "Middle.Income.Units_sum" = "Middle Income Units"
    ),
    income_band = factor(
      income_band,
      levels = c("Extremely Low Income Units", "Very Low Income Units", "Low Income Units",
                 "Moderate Income Units", "Middle Income Units")
    ))

##plot using a scatterplot matrix
ggplot(counts_table, aes(x = mean_tract_median_income, y = sum)) +
  geom_point() +
  facet_wrap(~ income_band) +
  labs(
    title = "Affordable Housing Distribution by Neighborhood Income",
    x = "Average Median Household Income ($)",
    y = "Affordable Housing Units"
  ) +
  geom_vline(xintercept = 111840,
             linetype = "dashed",
             color = "#8C2981") +
  annotate("text",
           x = 111840,
           y = Inf,
           label = "Low-Income Threshold (2024 80% AMI)",
           vjust = 1.5,
           hjust = -0.05,
           color = "#8C2981",
           size = 2.5) +
  theme_minimal() + 
  theme(plot.title = element_text(size = 14, face = "bold"))

#check if my building data is skewed
hist(counts_table$sum)


#correlation tests with spearman's rank since data is positively skewed
counts_table %>%
  group_by(income_band) %>%
  summarize(
    correlation = cor.test(mean_tract_median_income, sum,
                           method = "spearman",
                           exact = FALSE)$estimate, 
    p_value = cor.test(mean_tract_median_income, sum,
                       method = "spearman",
                       exact = FALSE)$p.value) %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "holm"))




#supporting analysis
##create a scatterplot to show relationship between affordable housing production and household income
ggplot(final, aes(x = mean_tract_median_income,
                  y = total_units_sum)) +
  geom_point() +
  labs(
    title = "Affordable Housing Production by Neighborhood Income",
    x = "Average Median Household Income ($)",
    y = "Affordable Housing Units"
  ) +
  geom_vline(xintercept = 111840,
             linetype = "dashed",
             color = "#8C2981") +
  annotate("text",
           x = 111840,
           y = Inf,
           label = "Low-Income Threshold (2024 80% AMI)",
           vjust = 1.5,
           hjust = -0.05,
           color = "#8C2981",
           size = 3.5) +
  theme_minimal() +
  theme(
  plot.title = element_text(size = 14, face = "bold"))


##check if data is skewed
hist(final$total_units_sum)


##correlation test with spearman's rank since data is positively skewed
cor.test(
  final$mean_tract_median_income,
  final$total_units_sum,
  method = "spearman",
  exact = FALSE
)

