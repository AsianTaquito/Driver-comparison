# Data prep and statistics for app.R, built on F1DB (https://github.com/f1db/f1db, CC BY 4.0).
# One set of definitions for every driver and season: non-starts are excluded, DNQ/DSQ count as DNFs, and a
# retirement is a head-to-head loss. Teammates are drivers entered by the same entrant (team) in the same
# chassis in the same race, so privateers in a customer car are never paired with the works team.
# Every statistic is a 0/1 outcome per race entry, so one set of tools (exact CI, Binomial / Beta-Binomial
# simulation, model checks) works for all of them. Run `Rscript prep.R` to self-check.
library(readr)
library(dplyr)
library(tidyr)

data_dir <- "data/f1db"
files    <- paste0("f1db-", c("races-race-results", "seasons-entrants-drivers", "drivers", "races", "entrants"), ".csv")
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

# Result classes. A driver who retired is a DNF even if he was still classified; incidents count only for race
# retirements (never a DSQ, DNQ or exclusion).
single_car <- "^(fatal )?accident( damage)?$|^spun off$|^spin$"
multi_car  <- "^(fatal )?collision( damage)?$|^caused collision"

# Entrant of each result: the season entry whose driver, chassis, engine and rounds match. A driver listed
# for two entrants with the same car in one race (a few 1950s results) gets no entrant, so no teammate.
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

# Teammate = any other car of the same team in the same race. In a team of k cars each entry is paired with
# all k - 1 teammates (one head-to-head comparison each). Shared cars (two drivers credited with one car,
# 1950s) are not head-to-heads. Entries without a teammate keep NA teammate columns.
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
# Checks: every entry kept, and each comparison has exactly one winner
stopifnot(n_distinct(pairs$resultId) == nrow(valid),
          sum(pairs$beat[pairs$paired]) * 2 == sum(pairs$paired))

# Statistic catalogue: id, label, category. Each is a 0/1 per entry (per teammate comparison for head-to-head);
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

# One row per driver, with what the driver picker shows and filters on. `search` / `teams` are lower-case,
# accent-free text for searching (teams = every entrant name and chassis maker he raced for).
fold <- function(x) tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
driver_list <- valid %>%
  group_by(driverId, driverRef, driver) %>%
  summarise(first = min(year), last = max(year),
            teams = fold(paste(c(unique(na.omit(entrant)), unique(constructorId)), collapse = " ")),
            .groups = "drop") %>%
  left_join(transmute(drivers, driverId = id, titles = totalChampionshipWins, wins = totalRaceWins,
                      nationality = tools::toTitleCase(gsub("-", " ", nationalityCountryId))),
            by = "driverId") %>%
  mutate(search = fold(driver)) %>%
  arrange(search)  # alphabetical, ignoring accents and case

# Statistics helpers ---------------------------------------------------------------------------
exact_ci <- function(x, n, conf = 0.95) {
  a <- (1 - conf) / 2
  list(lo = qbeta(a, x, n - x + 1), hi = qbeta(1 - a, x + 1, n - x))
}
wilson_ci <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  list(lo = centre - half, hi = centre + half)
}
summarise_rate <- function(grouped, conf = 0.95) {
  grouped %>%
    summarise(x = sum(value), n = n(), .groups = "drop") %>%
    mutate(rate = x / n, lo = exact_ci(x, n, conf)$lo, hi = exact_ci(x, n, conf)$hi)
}
sim_p_two_sided <- function(sim, obs) {
  lower <- (sum(sim <= obs) + 1) / (length(sim) + 1)
  upper <- (sum(sim >= obs) + 1) / (length(sim) + 1)
  min(1, 2 * min(lower, upper))
}

# Beta fit to a group of drivers' counts (x events in n races each), by maximum likelihood on the Beta-Binomial.
# Working from counts, not rates, means a one-race driver adds one race of evidence instead of a 0% or 100% rate.
# All 0s or all 1s gives a point mass. Bounds keep alpha and beta in exp(-8)..exp(12); the upper end means "no
# spread between drivers beyond chance".
beta_fit <- function(x, n) {
  m <- sum(x) / sum(n)
  if (m %in% c(0, 1)) return(c(alpha = Inf, beta = Inf, mean = m))
  nll <- function(par) -sum(lbeta(x + exp(par[1]), n - x + exp(par[2])) - lbeta(exp(par[1]), exp(par[2])))
  o <- optim(log(10 * c(m, 1 - m)), nll, method = "L-BFGS-B", lower = -8, upper = 12)
  a <- exp(o$par[1]); b <- exp(o$par[2])
  c(alpha = a, beta = b, mean = a / (a + b))
}

# Simulated event counts over n races: Binomial(n, p0) if p0 is given, else Beta-Binomial from `fit`
simulate_counts <- function(n, B, p0 = NULL, fit = NULL) {
  p <- if (!is.null(p0)) p0
       else if (is.infinite(fit[["alpha"]])) fit[["mean"]]
       else rbeta(B, fit[["alpha"]], fit[["beta"]])
  rbinom(B, n, p)
}

# Binomial model checks for one driver's 0/1 sequence (rows of `d` in date order).
longest_streak <- function(b, val) { r <- rle(b); max(0, r$lengths[r$values == val]) }
count_runs     <- function(b) length(rle(b)$lengths)
model_check <- function(d, B) {
  v <- d$value; n <- length(v); p <- mean(v)
  na_row <- c(observed = NA, sim_lo = NA, sim_hi = NA, p_value = NA)

  # Constant p across teammates (simulated chi-square p-value)
  ok <- !is.na(d$tm_driver)
  chi <- if (length(unique(d$tm_driver[ok])) >= 2 && length(unique(v[ok])) == 2) {
    t <- chisq.test(table(d$tm_driver[ok], v[ok]), simulate.p.value = TRUE, B = B)
    c(observed = unname(t$statistic), sim_lo = NA, sim_hi = NA, p_value = t$p.value)
  } else na_row

  # Constant p across seasons: overdispersion of season rates
  seasons <- d %>% group_by(year) %>% summarise(n = n(), x = sum(value))
  season <- if (nrow(seasons) >= 2) {
    obs_var <- var(seasons$x / seasons$n)
    sim_var <- replicate(B, var(rbinom(nrow(seasons), seasons$n, p) / seasons$n))
    c(observed = obs_var, quantile(sim_var, c(0.025, 0.975), names = FALSE) |> setNames(c("sim_lo", "sim_hi")),
      p_value = mean(sim_var >= obs_var))
  } else na_row

  # Independence: streaks and runs against independent Bernoulli(p) sequences
  sim  <- matrix(rbinom(n * B, 1, p), nrow = n)
  test <- function(stat_fn, obs, upper) {
    s <- apply(sim, 2, stat_fn)
    c(observed = obs, quantile(s, c(0.025, 0.975), names = FALSE) |> setNames(c("sim_lo", "sim_hi")),
      p_value = if (upper) mean(s >= obs) else mean(s <= obs))
  }
  tibble(
    check = c("Homogeneity of rate across teammates (chi-square)", "Variance of season rates",
              "Longest streak of 1s", "Longest streak of 0s", "Number of runs"),
    small_p_means = c("rate differs by teammate", "more spread than Binomial (overdispersion)",
                      "1s cluster", "0s cluster", "fewer runs than chance (clustering)"),
    as_tibble(rbind(chi, season,
                    test(function(b) longest_streak(b, 1), longest_streak(v, 1), TRUE),
                    test(function(b) longest_streak(b, 0), longest_streak(v, 0), TRUE),
                    test(count_runs, count_runs(v), FALSE)))
  )
}

# Self-check against F1DB v2026.23.0: one driver's counts (hand-verified, up to the 2026 Brazilian GP), a
# 1950s race where works and privateer cars share a chassis, and the Beta fit. Update the counts with the data.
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

  # Beta fit: recovers a known Beta(30, 20) from simulated careers, and one-race drivers don't break it
  set.seed(1)
  n <- rep(c(150, 1), c(40, 10)); x <- rbinom(50, n, rbeta(50, 30, 20))
  fit <- beta_fit(x, n)
  stopifnot(abs(fit[["mean"]] - 0.6) < 0.03, fit[["alpha"]] + fit[["beta"]] > 15, fit[["alpha"]] + fit[["beta"]] < 150,
            beta_fit(c(0, 0), c(5, 1))[["mean"]] == 0)
  cat("prep.R self-check passed:", nrow(driver_list), "drivers,", nrow(obs), "observations,",
      sum(is.na(valid$entrantId)), "entries without a known entrant
")
}
