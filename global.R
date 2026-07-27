library(shiny)
library(tidyverse)
library(sf)
library(maps)
library(ggiraph)

shinyOptions(cache = cachem::cache_disk('./cache', max_size = 60e+6))

dataset <- readr::read_csv('US_Accidents_2017.csv')

required_cols <- c("Distance(mi)", "Temperature(F)", "Humidity(%)", "Visibility(mi)")
missing_cols <- setdiff(required_cols, colnames(dataset))
if (length(missing_cols) > 0) {
  stop(
    "global.R: brakuje oczekiwanych kolumn w CSV: ", paste(missing_cols, collapse = ", "),
    ". Sprawdz colnames(dataset) i dopasuj rename() ponizej."
  )
}

dataset <- dataset %>%
  rename(
    Distance_mi   = `Distance(mi)`,
    Temperature_F = `Temperature(F)`,
    Humidity      = `Humidity(%)`,
    Visibility    = `Visibility(mi)`
  )

state_mapping <- c(
  "AL" = "alabama", "AK" = "alaska", "AZ" = "arizona", "AR" = "arkansas", "CA" = "california",
  "CO" = "colorado", "CT" = "connecticut", "DE" = "delaware", "FL" = "florida", "GA" = "georgia",
  "HI" = "hawaii", "ID" = "idaho", "IL" = "illinois", "IN" = "indiana", "IA" = "iowa",
  "KS" = "kansas", "KY" = "kentucky", "LA" = "louisiana", "ME" = "maine", "MD" = "maryland",
  "MA" = "massachusetts", "MI" = "michigan", "MN" = "minnesota", "MS" = "mississippi", "MO" = "missouri",
  "MT" = "montana", "NE" = "nebraska", "NV" = "nevada", "NH" = "new hampshire", "NJ" = "new jersey",
  "NM" = "new mexico", "NY" = "new york", "NC" = "north carolina", "ND" = "north dakota", "OH" = "ohio",
  "OK" = "oklahoma", "OR" = "oregon", "PA" = "pennsylvania", "RI" = "rhode island", "SC" = "south carolina",
  "SD" = "south dakota", "TN" = "tennessee", "TX" = "texas", "UT" = "utah", "VT" = "vermont",
  "VA" = "virginia", "WA" = "washington", "WV" = "west virginia", "WI" = "wisconsin", "WY" = "wyoming",
  "DC" = "district of columbia"
)

dataset$State <- state_mapping[dataset$State]
dataset$Severity <- as.factor(dataset$Severity)
dataset <- dataset %>% mutate(date = as.Date(Start_Time))


us_states <- map_data("state")

min_long <- min(us_states$long)
max_long <- max(us_states$long)
min_lat <- min(us_states$lat)
max_lat <- max(us_states$lat)
ratio <- (max_long - min_long) / (max_lat - min_lat)
padding <- 100 / ratio

state_ratios <- us_states %>% group_by(region) %>% summarise(
  min_long = min(long),
  max_long = max(long),
  min_lat = min(lat),
  max_lat = max(lat)
) %>% mutate(width_height_ratio = (max_long - min_long) / (max_lat - min_lat))

acc_by_state <- dataset %>% group_by(State) %>% summarise(accidents = n())
us_map <- left_join(us_states, acc_by_state, by = c("region" = "State"))

dataset <- dataset %>% mutate(Hour = hour(ymd_hms(Start_Time))) %>% mutate(Hour = ifelse(Hour == 24, 0, Hour)) %>%
  filter(!is.na(Hour))
