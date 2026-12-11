# Data prep and statistics for app.R, built on F1DB (https://github.com/f1db/f1db, CC BY 4.0).
# One set of definitions for every driver and season: non-starts are excluded, DNQ/DSQ count as DNFs, and a
# retirement is a head-to-head loss. Teammates are drivers entered by the same entrant (team) in the same
# chassis in the same race, so privateers in a customer car are never paired with the works team.
# Every statistic is a 0/1 outcome per race entry, so one tool (a rate with an exact CI) works for all of them.
# Run `Rscript prep.R` to self-check.
library(readr)
library(dplyr)
library(tidyr)

data_dir <- "../data/f1db" 
files    <- paste0("f1db-", c("races-race-results", "seasons-entrants-drivers", "drivers", "races", "entrants", "constructors", "circuits"), ".csv")
missing  <- files[!file.exists(file.path(data_dir, files))]
if (length(missing) > 0) {
  stop("Missing data file(s) in ", data_dir, ": ", paste(missing, collapse = ", "),
       " (download steps are in README.md).", call. = FALSE)
}
read_f1 <- function(name) read_csv(file.path(data_dir, paste0("f1db-", name, ".csv")),
                                   guess_max = 1e5, show_col_types = FALSE)
results         <- read_f1("races-race-results") %>% mutate(resultId = row_number())
season_entrants <- read_f1("seasons-entrants-drivers")
drivers         <- read_f1("drivers")
races           <- read_f1("races")
entrants        <- read_f1("entrants")
constructors    <- read_f1("constructors")
circuits        <- read_f1("circuits")

# Result classes
single_car <- "^(fatal )?accident( damage)?$|^spun off$|^spin$"
multi_car  <- "^(fatal )?collision( damage)?$|^caused collision"

# Entrant of each result: A driver listed for two entrants with the same car in one race (a few 1950s results) gets no entrant, so no teammate.
result_entrant <- season_entrants %>%
  mutate(round = strsplit(as.character(rounds), ";")) %>%
  unnest(round) %>%
  mutate(round = as.integer(round)) %>%
  inner_join(select(results, resultId, year, round, driverId, constructorId, engineManufacturerId),
             by = c("year", "round", "driverId", "constructorId", "engineManufacturerId"),
             relationship = "many-to-many") %>%
  group_by(resultId) %>%
  filter(testDriver == min(testDriver)) %>%  # a race-driver listing beats a test-driver one
  summarise(entrantId = if (n_distinct(entrantId) == 1) first(entrantId) else NA_character_)

# Display names, made unique where two drivers share one
driver_names <- drivers %>%
  transmute(driverId = id, driverRef = id, driver = name) %>%
  mutate(driver = if_else(driver %in% driver[duplicated(driver)],
                          paste0(driver, " (", driverRef, ")"), driver))

# Valid entries: everything except non-starts (DNS, DNP), with team size per race
valid <- results %>%
  filter(!positionText %in% c("DNS", "DNP")) %>%
  left_join(result_entrant, by = "resultId") %>%
  left_join(select(entrants, entrantId = id, entrant = name), by = "entrantId") %>%
  inner_join(select(races, raceId = id, date), by = "raceId") %>%
  inner_join(driver_names, by = "driverId") %>%
  mutate(
    retired = !is.na(reasonRetired) & !positionText %in% c("DSQ", "EX", "DNQ", "DNPQ"),
    class = case_when(
      # classified, or running at the end but too far behind to be classified
      (!is.na(positionNumber) | positionText == "NC") & is.na(reasonRetired) ~ "finished",
      retired & grepl(single_car, reasonRetired, ignore.case = TRUE)      ~ "incident_single",
      retired & grepl(multi_car, reasonRetired, ignore.case = TRUE)       ~ "incident_multi",
      TRUE                                                                ~ "dnf_other"
    ),
    positionOrder = positionDisplayOrder,  # classification order: retirements by laps, non-qualifiers last
    grid          = gridPositionNumber,    # NA = no grid slot (pit lane start, DNQ)
    # team = entrant + chassis; a result with no known entrant is a team of its own
    team          = if_else(is.na(entrantId), paste0("unknown-", resultId), paste(entrantId, constructorId))
  ) %>%
  group_by(raceId, team) %>%
  mutate(team_cars = n()) %>%
  ungroup()

# Teammate- Entries without a teammate keep NA teammate columns.
teammate <- valid %>%
  filter(team_cars >= 2, !sharedCar) %>%
  select(raceId, team, tm_driverId = driverId, tm_driver = driver,
         tm_grid = grid, tm_positionOrder = positionOrder, tm_class = class)
tm_links <- valid %>%
  filter(!sharedCar) %>%
  select(resultId, raceId, team, driverId) %>%
  inner_join(teammate, by = c("raceId", "team"), relationship = "many-to-many") %>%
  filter(tm_driverId != driverId) %>%  # never paired with himself (a 1950s driver with two cars in one race)
  select(resultId, starts_with("tm_"))

grid_slot <- function(grid) coalesce(as.numeric(grid), Inf)  # no grid slot: ranked last

pairs <- valid %>%
  left_join(tm_links, by = "resultId", relationship = "one-to-many") %>%
  mutate(
    paired        = !is.na(tm_driverId),
    both_finished = paired & class == "finished" & tm_class == "finished",
    beat          = as.integer(positionOrder < tm_positionOrder),  # retirement = loss
    gap           = positionOrder - tm_positionOrder,              # positive = behind
    grid_ahead    = as.integer(grid_slot(grid) < grid_slot(tm_grid))
  )
# Checks every entry kept, and each comparison has exactly one winner
stopifnot(n_distinct(pairs$resultId) == nrow(valid),
          sum(pairs$beat[pairs$paired]) * 2 == sum(pairs$paired))

# Statistic catalogue Each is a 0/1 per entry (per teammate comparison for head-to-head);
# NA = entry doesn't count for it.
stat_defs <- tribble(
  ~stat,      ~label,                                  ~category,
  "h2h",      "Beat teammate (race)",                  "Teammate head-to-head",
  "sens",     "Beat teammate (both cars finished)",    "Teammate head-to-head",
  "grid",     "Out-qualified teammate (grid)",         "Teammate head-to-head",
  "win",      "Race win rate",                         "Results",
  "podium",   "Podium rate",                           "Results",
  "front",    "Started from P1",                       "Results",
  "finish",   "Finish rate",                           "Results",
  "dnf",      "DNF rate",                              "Reliability and incidents",
  "mech",     "Mechanical / other DNF rate",           "Reliability and incidents",
  "incident", "Incident rate (crash, spin, collision)","Reliability and incidents",
  "single",   "Single-car incident rate",              "Reliability and incidents",
  "multi",    "Multi-car incident rate",               "Reliability and incidents"
)
stat_label <- setNames(stat_defs$label, stat_defs$stat)

# Long table: one row per (comparison or entry, statistic) where the statistic applies.
# Head-to-head: one row per teammate comparison.
h2h_obs <- pairs %>%
  filter(paired) %>%
  transmute(driverId, driver, raceId, year, date, entrant, tm_driver,
            h2h  = beat,
            sens = if_else(both_finished, beat, NA_integer_),
            grid = grid_ahead)
# Everything else: one row per entry. tm_driver is kept only when there was exactly one teammate.
entry_obs <- pairs %>%
  distinct(resultId, .keep_all = TRUE) %>%
  transmute(
    driverId, driver, raceId, year, date, entrant,
    tm_driver = if_else(team_cars == 2 & paired, tm_driver, NA_character_),
    win      = as.integer(positionOrder == 1),
    podium   = as.integer(positionOrder <= 3),
    front    = as.integer(coalesce(grid == 1, FALSE)),
    finish   = as.integer(class == "finished"),
    dnf      = 1L - finish,
    mech     = as.integer(class == "dnf_other"),
    incident = as.integer(class %in% c("incident_single", "incident_multi")),
    single   = as.integer(class == "incident_single"),
    multi    = as.integer(class == "incident_multi")
  )
obs <- bind_rows(h2h_obs, entry_obs) %>%
  pivot_longer(all_of(stat_defs$stat), names_to = "stat", values_to = "value", values_drop_na = TRUE)

fold <- function(x) tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
driver_list <- valid %>%
  group_by(driverId, driverRef, driver) %>%
  summarise(first = min(year), last = max(year), .groups = "drop") %>%
  left_join(transmute(drivers, driverId = id, titles = totalChampionshipWins, wins = totalRaceWins,
                      nationality = tools::toTitleCase(gsub("-", " ", nationalityCountryId))),
            by = "driverId") %>%
  mutate(search = fold(driver)) %>%
  arrange(search)  # alphabetical
# Every constructor (chassis maker) each driver raced for, by name, for the team filter. Names shared by two
# constructors (Lotus, ATS) are one choice that matches both.
driver_teams <- valid %>%
  distinct(driverId, constructorId) %>%
  inner_join(select(constructors, constructorId = id, team = name), by = "constructorId") %>%
  distinct(driverId, team)
# Circuit of every race, by name, for the Circuits tab
race_circuit <- races %>%
  inner_join(select(circuits, circuitId = id, circuit = name), by = "circuitId") %>%
  select(raceId = id, circuit)
# Every start with its official finishing position (NA = not classified: retired, disqualified or too far behind).
# Non-qualifiers never started, so they are left out.
starts <- valid %>%
  filter(!positionText %in% c("DNQ", "DNPQ")) %>%
  transmute(driverId, driver, raceId, year, pos = positionNumber)

# Statistics helpers 
exact_ci <- function(x, n, conf = 0.95) {
  a <- (1 - conf) / 2
  list(lo = qbeta(a, x, n - x + 1), hi = qbeta(1 - a, x + 1, n - x))
}
summarise_rate <- function(grouped, conf = 0.95) {
  grouped %>%
    summarise(x = sum(value), n = n(), .groups = "drop") %>%
    mutate(rate = x / n, lo = exact_ci(x, n, conf)$lo, hi = exact_ci(x, n, conf)$hi)
}

# Self-check against F1DB v2026.23.0
if (sys.nframe() == 0) {
  got <- obs %>% filter(driverId == "lance-stroll", date <= as.Date("2026-11-08")) %>%
    group_by(stat) %>% summarise_rate()
  chk <- function(s, x, n) {
    r <- got[got$stat == s, ]
    if (r$x != x || r$n != n) stop(sprintf("%s: got %d/%d, expected %d/%d", s, r$x, r$n, x, n))
  }
  chk("h2h", 78, 208); chk("sens", 50, 142); chk("grid", 51, 208)
  chk("dnf", 44, 209); chk("incident", 17, 209); chk("single", 4, 209); chk("multi", 13, 209)

  # Teammates are real teammates: 1957 Argentine GP, works Maserati vs Scuderia Centro Sud (both Maserati chassis)
  arg57 <- pairs %>% filter(year == 1957, round == 1, driverId == "juan-manuel-fangio", paired)
  stopifnot(setequal(arg57$tm_driverId, c("jean-behra", "carlos-menditeguy", "stirling-moss")))

  # Every race has a known circuit
  stopifnot(nrow(race_circuit) == nrow(races))
  cat("prep.R self-check passed:", nrow(driver_list), "drivers,", nrow(obs), "observations,",
      sum(is.na(valid$entrantId)), "entries without a known entrant
")
}
