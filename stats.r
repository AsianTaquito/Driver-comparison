# How Bad Is Lance Stroll?
# Compares Stroll to his teammates, and to a group of weak F1 drivers, on finishing ahead of his teammate and on DNF rate.
library(readr)
library(dplyr)
library(ggplot2)

# Folder with the Kaggle CSVs (jtrotman/formula-1-race-dataset)
data_dir <- "C:/Users/sebst/Downloads/archive"

# Load the data
# Missing values are written as \N in these files
read_f1 <- function(file) {
  read_csv(file.path(data_dir, file), na = c("\\N", ""), guess_max = 1e5, show_col_types = FALSE)
}

races   <- read_f1("races.csv")
results <- read_f1("results.csv")
drivers <- read_f1("drivers.csv")
status  <- read_f1("status.csv")

# Build the dataset
# Comparison groups (driverRef -> group)
groups <- c(
  stroll     = "Stroll",
  maldonado  = "Historically bad", ericsson = "Historically bad", badoer = "Historically bad",
  cesaris    = "Historically bad", mazzacane = "Historically bad",
  hulkenberg = "Bad, 100+ starts", grosjean = "Bad, 100+ starts", kvyat = "Bad, 100+ starts",
  verstappen = "Bad, 100+ starts",
  latifi     = "Pay driver", mazepin = "Pay driver", perez = "Pay driver",
  yoong      = "Pay driver", petrov = "Pay driver"
)
focus_drivers <- names(groups)
incidents     <- c("Accident", "Collision", "Spun off", "Collision damage")

# Non-starts (DNS, Withdrew, DNQ, DSQ, ...) are kept and count as DNFs
starts <- results %>%
  left_join(status,  by = "statusId") %>%
  left_join(races,   by = "raceId") %>%
  left_join(drivers, by = "driverId") %>%
  mutate(
    # "Finished" or lapped ("+1 Lap", "+2 Laps", ...) counts as finished
    finished = status == "Finished" | grepl("^\\+[0-9]+ Laps?$", status),
    dnf      = as.integer(!finished),
    incident = as.integer(status %in% incidents)
  ) %>%
  select(raceId, year, constructorId, driverId, driverRef, surname,
         position = positionOrder, finished, dnf, incident)

# Same table again, renamed, so we can attach each driver's teammate
teammates <- starts %>%
  select(raceId, constructorId, tm_id = driverId, tm_surname = surname,
         tm_position = position, tm_finished = finished,
         tm_dnf = dnf, tm_incident = incident)

focus <- filter(starts, driverRef %in% focus_drivers)

# Teammate = other driver in the same race for the same team.
# Starts with no teammate in the race (teammate DNQ/DNS, one-car team) are kept
# with empty teammate columns: they count for DNF/incident, not head-to-head.
pairs <- focus %>%
  inner_join(teammates, by = c("raceId", "constructorId"), relationship = "many-to-many") %>%
  filter(tm_id != driverId) %>%
  bind_rows(anti_join(focus, ., by = c("raceId", "driverId"))) %>%
  mutate(
    both_finished = finished & !is.na(tm_id) & tm_finished,
    # gap and beat only count when both cars finished
    gap   = ifelse(both_finished, position - tm_position, NA),  # positive = behind
    beat  = ifelse(both_finished, as.integer(position < tm_position), NA),
    group = unname(groups[driverRef])
  )

# ---- 3. Summaries ----
summary_by_driver <- pairs %>%
  group_by(group, surname) %>%
  summarise(
    starts        = n(),
    both_finished = sum(both_finished),
    h2h_wins      = sum(beat, na.rm = TRUE),
    h2h_rate      = mean(beat, na.rm = TRUE),
    mean_gap      = mean(gap, na.rm = TRUE),
    dnf_rate      = mean(dnf),
    tm_dnf_rate   = mean(tm_dnf, na.rm = TRUE),
    incident_rate = mean(incident),
    tm_incident_rate = mean(tm_incident, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(group, desc(h2h_rate))
print(summary_by_driver, width = Inf)

# Same summaries pooled by group
summary_by_group <- pairs %>%
  group_by(group) %>%
  summarise(
    starts        = n(),
    both_finished = sum(both_finished),
    h2h_wins      = sum(beat, na.rm = TRUE),
    h2h_rate      = mean(beat, na.rm = TRUE),
    mean_gap      = mean(gap, na.rm = TRUE),
    dnf_rate      = mean(dnf),
    tm_dnf_rate   = mean(tm_dnf, na.rm = TRUE),
    incident_rate = mean(incident),
    tm_incident_rate = mean(tm_incident, na.rm = TRUE),
    .groups = "drop"
  )
print(summary_by_group, width = Inf)

stroll <- filter(pairs, driverRef == "stroll")

stroll_by_teammate <- stroll %>%
  filter(!is.na(tm_id)) %>%
  group_by(tm_surname) %>%
  summarise(first_year = min(year), n = sum(both_finished),
            wins = sum(beat, na.rm = TRUE), rate = mean(beat, na.rm = TRUE)) %>%
  arrange(first_year)
print(stroll_by_teammate)
