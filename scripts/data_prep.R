library(tidyverse)
library(here)
library(janitor)

# Import data
person_og <- read_csv(here("Project/data/FARS2021NationalCSV/person.csv"))
vehicle_og <- read_csv(here("Project/data/FARS2021NationalCSV/vehicle.csv"))
accident_og <- read_csv(here("Project/data/FARS2021NationalCSV/accident.csv"))


old_drivers <-person_og |> 
  filter(AGE == 100) 

old_drivers|>
  count(BODY_TYPNAME) |>
  arrange(desc(n))

# Clean and combine the data sets -------------------------------------------

# Person Data
person <- person_og |>
  select(ST_CASE, VEH_NO, STATENAME, PER_TYP, SEXNAME, AGE, INJ_SEV, REST_USE, AIR_BAG) |>
  rename(
    case_id          = ST_CASE,
    vehicle_id       = VEH_NO,
    state            = STATENAME,
    person_type      = PER_TYP,
    gender           = SEXNAME,
    age              = AGE,
    injury_severity  = INJ_SEV,
    restraint_used   = REST_USE,
    air_bag          = AIR_BAG
  ) |>
mutate(
  # Replace 999 or 9999 with NA
  age = ifelse(age %in% c(998, 999), NA, age),
  # Restraint use recode (from FARS manual)
  restraint_used = case_when(
    restraint_used %in% c(1, 2, 3, 4, 5, 6, 8, 10:16) ~ "Used",
    restraint_used %in% c(0, 7, 17:20) ~ "Not Used",
    restraint_used %in% c(96:99) ~ "Unknown",
    TRUE ~ "Unknown"
  ),
  
  # --- Airbag Deployment ---
  air_bag = case_when(
    air_bag %in% c(1, 2, 3, 7, 8, 9) ~ "Deployed",
    air_bag %in% c(20) ~ "Not Deployed",
    air_bag %in% c(97, 98, 99) ~ "Unknown",
    TRUE ~ "Unknown"
  ),
  # --- Injury severity ---
  injury_severity = case_when(
    injury_severity == 0 ~ 0,  # No injury
    injury_severity == 1 ~ 1,  # Possible
    injury_severity == 2 ~ 2,  # Suspected minor
    injury_severity == 3 ~ 3,  # Suspected serious
    injury_severity == 4 ~ 4,  # Fatal
    TRUE ~ NA_real_
  ),
  # Ordered factor version (useful for tables/plots)
  injury_severity_fac = factor(
    case_when(
      injury_severity == 0 ~ "No injury",
      injury_severity == 1 ~ "Possible",
      injury_severity == 2 ~ "Minor",
      injury_severity == 3 ~ "Serious",
      injury_severity == 4 ~ "Fatal",
      TRUE ~ NA_character_
    ),
    levels = c("No injury","Possible","Minor","Serious","Fatal"),
    ordered = TRUE
  ),
  # Convert to factors for analysis
  gender = factor(gender, levels = c("Male", "Female")),
  restraint_used = factor(restraint_used, levels = c("Used", "Not Used", "Unknown")),
  air_bag = factor(air_bag, levels = c("Deployed","Not Deployed","Unknown"))
)

# Vehicle data ---------------------------
vehicle <- vehicle_og |>
  select(ST_CASE, VEH_NO, MAKENAME, MOD_YEAR, BODY_TYP) |>
  rename(
    case_id       = ST_CASE,
    vehicle_id    = VEH_NO,
    manufacturer  = MAKENAME,
    model_year    = MOD_YEAR,
    body_type     = BODY_TYP
  ) |>
  mutate(
    body_type = case_when(
      body_type %in% c(1:12) ~ "Car",
      body_type %in% c(14:16) ~ "SUV/Crossover",
      body_type %in% c(19:22, 27:29) ~ "Van/Minivan",
      body_type %in% c(30:35, 40:45, 67) ~ "Pickup/Light Truck",
      body_type %in% c(60:66, 71:79) ~ "Medium/Heavy Truck",
      body_type %in% c(80:90) ~ "Motorcycle/ATV",
      body_type %in% c(91:99) ~ "Other/Unknown",
      TRUE ~ NA_character_),
    
    manufacturer = str_remove_all(manufacturer, "\\s*/.*"), # remove everything after "/"
    manufacturer = str_trim(manufacturer)
  )
  
# Accident data -----------------------
accident <- accident_og |>
  select(ST_CASE, WEATHER, MONTHNAME, HOUR) |>
  rename(
    case_id     = ST_CASE,
    weather     = WEATHER,
    month       = MONTHNAME,
    crash_hour  = HOUR
  ) |>
  mutate(
    weather = case_when(
      weather %in% c(0, 1) ~ "Clear",
      weather %in% c(2, 3, 6, 7, 12) ~ "Rain",
      weather %in% c(4, 11) ~ "Snow",
      weather %in% c(5) ~ "Fog/Smog",
      weather %in% c(8, 10) ~ "Cloudy/Other",
      weather %in% c(98, 99) ~ "Unknown",
      TRUE ~ "Unknown"
  ),
  weather = factor(weather, levels = c("Clear", "Rain", "Snow", "Fog/Smog", "Cloudy/Other", "Unknown")
                   )
  )

# Join datasets together

driver_vehicle <- person |>
  left_join(vehicle, by = c("case_id", "vehicle_id"))

fars_full <- driver_vehicle |>
  left_join(accident, by = "case_id")

str(fars_full)


# Filter for drivers only with gender (female and male) specified.
drivers <- fars_full |>  
  filter(person_type == 1, 
         !is.na(gender),
         body_type != "Motorcycle/ATV"
         )

write_csv(drivers, here("project", "data", "fars_drivers.csv"))
