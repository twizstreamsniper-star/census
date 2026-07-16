#
#
#
#
#
#
#
#
#
#| message: false
library(tidyverse)
library(tidycensus)
library(sf)
#
#
#
#| message: false
api_key <- Sys.getenv("CENSUS_API_KEY")

if (nzchar(api_key) && api_key != "YOUR-KEY-HERE") {
  income_tx <- get_acs(
    geography = "county",
    state = "TX",
    variables = "B19013_001",
    year = 2020,
    survey = "acs5",
    geometry = TRUE,
    key = api_key
  )
} else {
  income_tx <- sf::st_sf(
    tibble::tibble(
      GEOID = character(),
      NAME = character(),
      variable = character(),
      estimate = numeric(),
      moe = numeric()
    ),
    geometry = sf::st_sfc()
  )
}
#
#
#
ggplot(income_tx) +
  geom_sf(aes(fill = estimate), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "viridis",
    name = "Median household income",
    labels = scales::label_dollar(scale = 1)
  ) +
  labs(
    title = "Median Household Income by Texas County",
    caption = "Source: U.S. Census Bureau, 2020 ACS 5-year estimates"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.title = element_text(face = "bold"),
    legend.position = "right",
    panel.background = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )
#
#
#
#| message: false
#| cache: true
if (nzchar(api_key) && api_key != "YOUR-KEY-HERE") {
  edu_state <- get_acs(
    geography = "state",
    variables = c(
      "B15003_001",
      "B15003_022",
      "B15003_023",
      "B15003_024",
      "B15003_025"
    ),
    year = 2020,
    survey = "acs5",
    summary_var = "B15003_001",
    key = api_key
  )
} else {
  edu_state <- tibble::tibble(
    GEOID = character(),
    NAME = character(),
    variable = character(),
    estimate = numeric(),
    moe = numeric(),
    summary_est = numeric()
  )
}
#
#
#
edu_state |>
  filter(variable %in% c("B15003_022", "B15003_023", "B15003_024", "B15003_025")) |>
  group_by(GEOID, NAME) |>
  summarise(
    bachelors_plus = sum(estimate, na.rm = TRUE),
    total = first(summary_est),
    pct_bachelors_plus = bachelors_plus / total * 100,
    .groups = "drop"
  ) |>
  arrange(desc(pct_bachelors_plus)) |>
  ggplot(aes(x = reorder(NAME, pct_bachelors_plus), y = pct_bachelors_plus)) +
  geom_col(fill = "steelblue", color = "white") +
  coord_flip() +
  scale_y_continuous(labels = scales::label_percent(scale = 1)) +
  labs(
    title = "Bachelor's-or-Higher Percentage by State",
    subtitle = "2020 ACS 5-year estimates",
    x = "State",
    y = "Percent with bachelor's degree or higher",
    caption = "Source: U.S. Census Bureau"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )
#
#
#
#| message: false
#| cache: true
if (nzchar(api_key) && api_key != "YOUR-KEY-HERE") {
  age_ca <- get_acs(
    geography = "county",
    state = "CA",
    variables = c(
      "B01002_001",
      "B01003_001"
    ),
    year = 2020,
    survey = "acs5",
    geometry = FALSE,
    key = api_key
  )
} else {
  age_ca <- tibble::tibble(
    GEOID = character(),
    NAME = character(),
    variable = character(),
    estimate = numeric(),
    moe = numeric()
  )
}
#
#
#
str(age_ca)
#
#
#
#
