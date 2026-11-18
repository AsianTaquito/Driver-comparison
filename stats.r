# How Bad Is Lance Stroll?
# Compares Stroll's results against his teammates with those of two groups of
# historically weak F1 drivers (1990 - latest race in the data).
#   1. Load and clean the data     
#   2. Comparison groups            
#   3. Explore (tables, figures)    
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

options(width = 200)  # wide terminal tables
set.seed(2026)
B <- 10000            # Monte Carlo repetitions

data_dir   <- "data/formula-1-race-data"
first_year <- 1990
stroll_ref <- "stroll"

# Load and clean the data 
files   <- c("races.csv", "results.csv", "drivers.csv", "status.csv", "driver_standings.csv")
missing <- files[!file.exists(file.path(data_dir, files))]
if (length(missing) > 0) {
  stop("Missing data file(s) in ", data_dir, ": ", paste(missing, collapse = ", "),
       "\nDownload Kaggle dataset jtrotman/formula-1-race-data with kagglehub and copy",
       "\nthese files into that folder (steps are in README.md).", call. = FALSE)
}

# Missing values are written as \N in these files
read_f1 <- function(file) {
  read_csv(file.path(data_dir, file), na = c("\\N", ""), guess_max = 1e5, show_col_types = FALSE)
}
races     <- read_f1("races.csv")
results   <- read_f1("results.csv")
drivers   <- read_f1("drivers.csv")
status    <- read_f1("status.csv")
standings <- read_f1("driver_standings.csv")

# Timeframe 
races_in <- races %>%
  filter(year >= first_year, raceId %in% results$raceId) %>%
  arrange(date) %>%
  select(raceId, year, round, race = name, date)

cat("==== Timeframe:", nrow(races_in), "races ====\n")
print(slice(races_in, c(1, n())))

# Status mapping 
# Every status string goes into exactly one class. The same mapping is applied
# to every driver, so nobody gets a custom definition of "DNF".
single_car <- c("Accident", "Spun off", "Fatal accident")  # driver went off on his own
multi_car  <- c("Collision", "Collision damage")           # another car was involved

status_map <- status %>%
  mutate(class = case_when(
    status == "Finished" | grepl("^\\+[0-9]+ Laps?$", status) ~ "finished",
    status %in% single_car                                  ~ "incident_single",
    status %in% multi_car                                   ~ "incident_multi",
    # everything else is a DNF that was not a crash: mechanical failures, but
    # also Did not qualify / Did not prequalify / 107% Rule / Disqualified / Excluded, which are treated as performance failures
    TRUE                                                    ~ "dnf_other"
  ))

entries <- results %>%
  inner_join(races_in, by = "raceId") %>%
  left_join(status_map, by = "statusId") %>%
  left_join(transmute(drivers, driverId, driverRef, driver = paste(forename, surname)),
            by = "driverId") %>%
  mutate(class = if_else(positionText == "W", "non_start", class))

stopifnot(!anyNA(entries$class), !anyNA(entries$driverRef))

cat("\n Status mapping (statuses that occur in the timeframe) \n")
entries %>%
  group_by(status, class_if_started = status_map$class[match(statusId, status_map$statusId)]) %>%
  summarise(entries = n(), of_which_non_starts = sum(class == "non_start"), .groups = "drop") %>%
  arrange(class_if_started, desc(entries)) %>%
  print(n = Inf)

# Valid entries 
valid <- entries %>%
  filter(class != "non_start") %>%
  mutate(
    dnf      = as.integer(class != "finished"),
    incident = as.integer(class %in% c("incident_single", "incident_multi"))
  ) %>%
  # team size is counted on valid entries: a teammate who did not start is not someone you can be compared against
  group_by(raceId, constructorId) %>%
  mutate(team_cars = n()) %>%
  ungroup() %>%
  select(raceId, year, round, race, date, constructorId, driverId, driverRef, driver,
         grid, positionOrder, status, class, dnf, incident, team_cars)

# Teammate pairs- same table again, renamed, so each entry can be matched to its teammate.
teammate <- valid %>%
  filter(team_cars == 2) %>%
  select(raceId, constructorId, tm_driverId = driverId, tm_driver = driver,
         tm_grid = grid, tm_positionOrder = positionOrder,
         tm_class = class, tm_dnf = dnf, tm_incident = incident)

# grid == 0 means no grid slot (pit-lane start, or did not qualify): rank it last
grid_slot <- function(grid) if_else(grid == 0, Inf, grid)

# Entries without exactly one teammate are kept with empty teammate columns: they count for DNF / incident rates, not for H2H.
all_pairs <- valid %>%
  left_join(teammate, by = c("raceId", "constructorId"), relationship = "many-to-many") %>%
  filter(is.na(tm_driverId) | tm_driverId != driverId) %>%
  mutate(
    paired        = !is.na(tm_driverId),
    both_finished = paired & class == "finished" & tm_class == "finished",
    # Primary outcome. positionOrder ranks retirements by laps completed and
    # DNQs last, so a retirement is (deliberately) a loss.
    beat          = as.integer(positionOrder < tm_positionOrder),
    gap           = positionOrder - tm_positionOrder,              # positive = behind
    grid_ahead    = as.integer(grid_slot(grid) < grid_slot(tm_grid))
  )

# Checks: one row per valid entry, and every paired race has exactly one winner
stopifnot(
  nrow(all_pairs) == nrow(valid),
  sum(all_pairs$beat, na.rm = TRUE) * 2 == sum(all_pairs$paired)
)

# 2. Comparison groups
season_final <- races %>%
  group_by(year) %>%
  mutate(scheduled_rounds = max(round)) %>%
  filter(raceId %in% standings$raceId) %>%
  filter(round == max(round)) %>%
  ungroup() %>%
  select(raceId, year, round, scheduled_rounds)

cat("\n==== Seasons where the top-5 rule uses provisional standings ====\n")
print(filter(season_final, round < scheduled_rounds))

# Whole career, including seasons before 1990
best_wdc <- standings %>%
  inner_join(season_final, by = "raceId") %>%
  group_by(driverId) %>%
  summarise(best_wdc = min(position))

career_wins <- results %>%
  group_by(driverId) %>%
  summarise(career_wins = sum(positionOrder == 1))

# A "full season" = a valid entry in every race of that season
full_seasons <- valid %>%
  count(driverId, year, name = "entered") %>%
  left_join(count(races_in, year, name = "season_races"), by = "year") %>%
  group_by(driverId) %>%
  summarise(full_seasons = sum(entered == season_races))

metrics <- all_pairs %>%
  group_by(driverId, driverRef, driver) %>%
  summarise(
    first_year     = min(year),
    last_year      = max(year),
    valid_entries  = n(),
    paired_entries = sum(paired),
    grid_h2h_n     = sum(!is.na(grid_ahead)),
    grid_h2h_wins  = sum(grid_ahead, na.rm = TRUE),
    grid_h2h_rate  = grid_h2h_wins / grid_h2h_n,
    .groups = "drop"
  ) %>%
  left_join(career_wins, by = "driverId") %>%
  left_join(best_wdc, by = "driverId") %>%
  left_join(full_seasons, by = "driverId")

eligible <- metrics %>%
  filter(
    driverRef != stroll_ref,
    paired_entries >= 20,
    is.na(best_wdc) | best_wdc > 5   # NA = never appeared in a standings table
  )


bad_cutoff <- quantile(eligible$grid_h2h_rate, 0.15)

group_bad  <- "Historically bad"
group_long <- "Long career, never contended"

qualified <- eligible %>%
  mutate(group = case_when(
    grid_h2h_rate <= bad_cutoff                                  ~ group_bad,
    full_seasons >= 3 & career_wins == 0 & grid_h2h_rate < 0.5   ~ group_long
  )) %>%
  filter(!is.na(group))


picked_bad  <- c("mazepin", "sargeant", "latifi", "piquet_jr", "zonta")
picked_long <- c("kevin_magnussen", "tsunoda", "ericsson", "kvyat", "zhou")
stopifnot(
  all(picked_bad  %in% qualified$driverRef[qualified$group == group_bad]),
  all(picked_long %in% qualified$driverRef[qualified$group == group_long])
)

comparison_groups <- qualified %>%
  mutate(selected = driverRef %in% c(picked_bad, picked_long)) %>%
  arrange(group != group_bad, grid_h2h_rate) %>%
  select(group, selected, driverRef, driver, first_year, last_year, valid_entries,
         paired_entries, full_seasons, grid_h2h_n, grid_h2h_wins, grid_h2h_rate,
         career_wins, best_wdc)

cat("\n Comparison groups \nEligible comparison drivers:", nrow(eligible),
    "\nBottom-15% cutoff for grid H2H rate:", round(bad_cutoff, 4),
    "\nQualified drivers (selected = used in the analysis):\n")
print(comparison_groups, n = Inf, width = Inf)
cat("\nStroll on the same metrics (not part of any group):\n")
print(filter(metrics, driverRef == stroll_ref), width = Inf)


group_levels <- c("Stroll", group_bad, group_long)
focus <- bind_rows(
  tibble(driverRef = stroll_ref, group = "Stroll"),
  comparison_groups %>% filter(selected) %>% select(driverRef, group)
) %>%
  mutate(group = factor(group, levels = group_levels))

pairs <- inner_join(all_pairs, focus, by = "driverRef")

# Every race that drops out of a denominator is counted here, with the reason.
exclusions <- entries %>%
  inner_join(focus, by = "driverRef") %>%
  group_by(group, driver) %>%
  summarise(entries = n(), excl_non_start = sum(class == "non_start"), .groups = "drop") %>%
  left_join(
    pairs %>%
      group_by(driver) %>%
      summarise(
        valid_entries          = n(),
        excl_no_teammate       = sum(team_cars == 1),
        excl_3plus_car_team    = sum(team_cars >= 3),
        h2h_primary_n          = sum(paired),
        excl_not_both_finished = sum(paired & !both_finished),
        h2h_sensitivity_n      = sum(both_finished),
        grid_missing           = sum(paired & is.na(grid_ahead))
      ),
    by = "driver"
  )

stopifnot(with(exclusions, entries == excl_non_start + valid_entries),
          with(exclusions, valid_entries == excl_no_teammate + excl_3plus_car_team + h2h_primary_n))

cat("\n==== Exclusions by driver ====\n")
print(exclusions, n = Inf, width = Inf)

# 3. Explore 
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

# One summary function, used per driver and per group, so both tables are guaranteed to use the same definitions.
summarise_entries <- function(grouped_pairs) {
  grouped_pairs %>%
    summarise(
      entries     = n(),
      h2h_n       = sum(paired),
      h2h_wins    = sum(beat, na.rm = TRUE),
      sens_n      = sum(both_finished),
      sens_wins   = sum(beat[both_finished]),
      mean_gap    = mean(gap, na.rm = TRUE),
      median_gap  = median(gap, na.rm = TRUE),
      sd_gap      = sd(gap, na.rm = TRUE),
      n_dnf       = sum(dnf),
      n_single    = sum(class == "incident_single"),
      n_multi     = sum(class == "incident_multi"),
      n_other     = sum(class == "dnf_other"),
      tm_n_dnf    = sum(tm_dnf, na.rm = TRUE),
      tm_n_single = sum(tm_class == "incident_single", na.rm = TRUE),
      tm_n_multi  = sum(tm_class == "incident_multi", na.rm = TRUE),
      tm_n_other  = sum(tm_class == "dnf_other", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      n_incident        = n_single + n_multi,
      tm_n_incident     = tm_n_single + tm_n_multi,
      h2h_rate          = h2h_wins / h2h_n,
      h2h_lo            = exact_ci(h2h_wins, h2h_n)$lo,
      h2h_hi            = exact_ci(h2h_wins, h2h_n)$hi,
      sens_rate         = sens_wins / sens_n,
      dnf_rate          = n_dnf / entries,
      tm_dnf_rate       = tm_n_dnf / h2h_n,
      other_dnf_rate    = n_other / entries,
      tm_other_dnf_rate = tm_n_other / h2h_n,
      incident_rate     = n_incident / entries,
      incident_lo       = exact_ci(n_incident, entries)$lo,
      incident_hi       = exact_ci(n_incident, entries)$hi,
      tm_incident_rate  = tm_n_incident / h2h_n,
      single_rate       = n_single / entries,
      single_lo         = exact_ci(n_single, entries)$lo,
      single_hi         = exact_ci(n_single, entries)$hi,
      tm_single_rate    = tm_n_single / h2h_n,
      multi_rate        = n_multi / entries,
      multi_lo          = exact_ci(n_multi, entries)$lo,
      multi_hi          = exact_ci(n_multi, entries)$hi,
      tm_multi_rate     = tm_n_multi / h2h_n
    )
}

by_driver <- pairs %>% group_by(group, driverRef, driver) %>% summarise_entries()

# Every race counts once, so long careers weigh more. The driver-level mean weighs every driver equally instead.
by_group <- pairs %>%
  group_by(group) %>%
  summarise_entries() %>%
  left_join(
    by_driver %>%
      group_by(group) %>%
      summarise(drivers = n(),
                h2h_rate_driver_mean      = mean(h2h_rate),
                sens_rate_driver_mean     = mean(sens_rate),
                incident_rate_driver_mean = mean(incident_rate)),
    by = "group"
  )

stroll <- pairs %>% filter(driverRef == stroll_ref, paired) %>% arrange(date)

stroll_by_teammate <- stroll %>%
  group_by(teammate = tm_driver) %>%
  summarise(first_year = min(year), last_year = max(year),
            races = n(), wins = sum(beat), rate = wins / races,
            both_finished = sum(both_finished),
            both_finished_wins = sum(beat & both_finished)) %>%
  arrange(first_year, desc(races))

stroll_by_season <- stroll %>%
  group_by(year) %>%
  summarise(races = n(), wins = sum(beat),
            # the teammate he raced most that season, for labelling
            main_teammate = names(which.max(table(tm_driver)))) %>%
  mutate(rate = wins / races,
         lo = exact_ci(wins, races)$lo,
         hi = exact_ci(wins, races)$hi)

cat("\n Head-to-head by driver (primary; sens_ = both cars finished) \n")
print(select(by_driver, group, driver, entries, h2h_n, h2h_wins, h2h_rate, h2h_lo, h2h_hi,
             sens_n, sens_wins, sens_rate, mean_gap, median_gap, sd_gap), n = Inf, width = Inf)
cat("\n DNF and incident rates by driver (tm_ = his teammates, same races) \n")
print(select(by_driver, group, driver, entries, dnf_rate, tm_dnf_rate, other_dnf_rate,
             tm_other_dnf_rate, incident_rate, incident_lo, incident_hi, tm_incident_rate),
      n = Inf, width = Inf)
print(select(by_driver, group, driver, n_single, single_rate, single_lo, single_hi, tm_single_rate,
             n_multi, multi_rate, multi_lo, multi_hi, tm_multi_rate), n = Inf, width = Inf)
cat("\n By group: pooled rates, plus driver-level (unweighted) means \n")
print(select(by_group, group, drivers, entries, h2h_n, h2h_wins, h2h_rate, h2h_rate_driver_mean,
             sens_rate, sens_rate_driver_mean, mean_gap, median_gap, sd_gap), width = Inf)
print(select(by_group, group, dnf_rate, other_dnf_rate, incident_rate, incident_rate_driver_mean,
             single_rate, multi_rate), width = Inf)
cat("\n Stroll by teammate / by season \n")
print(stroll_by_teammate, width = Inf)
print(stroll_by_season, width = Inf)

# ---- Figures ----------------------------------------------------------------
group_colours <- setNames(c("blue", "red", "green"), group_levels)
ink   <- "black"
muted <- "grey"
theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          legend.title = element_blank(), plot.title.position = "plot",
          plot.subtitle = element_text(colour = ink))
)
pct <- scales::label_percent(accuracy = 1)
# Under Rscript, printing a plot would write an Rplots.pdf file, so figures are
# only drawn when the script is run interactively. Each one opens in its own
# native window (the VS Code plot pane only refreshes once R is idle, so it
# would stay blank while waiting) and closes when Enter is pressed.
show_fig <- function(plot) if (interactive()) {
  if (.Platform$OS.type == "windows") grDevices::windows() else grDevices::x11()
  print(plot)
  invisible(readline("Press Enter for the next figure "))
  dev.off()
}
surname <- function(name) sub("^\\S+ ", "", name)

stroll_row <- filter(by_driver, driverRef == stroll_ref)
others     <- filter(by_driver, driverRef != stroll_ref)

# Figure 1: primary H2H rate per driver with exact 95% CI
fig <- mutate(by_driver, label = sprintf("%s  (%d/%d)", driver, h2h_wins, h2h_n))
fig_h2h <- ggplot(fig, aes(h2h_rate, reorder(label, h2h_rate), colour = group)) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = muted) +
  geom_pointrange(aes(xmin = h2h_lo, xmax = h2h_hi), linewidth = 0.8, size = 0.6) +
  scale_colour_manual(values = group_colours) +
  scale_x_continuous(labels = pct, limits = c(0, 0.75)) +
  labs(title = "Share of races finished ahead of the teammate",
       subtitle = "Point = head-to-head win rate (wins/races), bar = exact 95% CI, dashed line = equal teammates",
       x = NULL, y = NULL)
show_fig(fig_h2h)

# Figure 2: where Stroll sits among the drivers of each group
fig <- others %>% group_by(group) %>% mutate(above = rank(h2h_rate) %% 2 == 1) %>% ungroup()
show_fig(
  ggplot(fig, aes(h2h_rate, group, colour = group)) +
    geom_vline(xintercept = stroll_row$h2h_rate, colour = group_colours[["Stroll"]], linewidth = 0.8) +
    stat_summary(fun = mean, geom = "point", shape = 124, size = 9, colour = muted) +
    geom_point(size = 3.5, alpha = 0.9) +
    annotate("text", x = stroll_row$h2h_rate, y = Inf, hjust = -0.08, vjust = 1.5, colour = ink,
             size = 3.5, label = sprintf("Stroll %.1f%%", 100 * stroll_row$h2h_rate)) +
    geom_text(data = filter(fig, above), aes(label = surname(driver)), colour = ink, size = 3,
              angle = 40, hjust = 0, vjust = 0, nudge_y = 0.1) +
    geom_text(data = filter(fig, !above), aes(label = surname(driver)), colour = ink, size = 3,
              angle = -40, hjust = 0, vjust = 1, nudge_y = -0.1) +
    scale_colour_manual(values = group_colours, guide = "none") +
    scale_x_continuous(labels = pct, expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = "Stroll's head-to-head rate against the drivers of each group",
         subtitle = "One dot per driver; grey tick = driver-level mean of the group; blue line = Stroll",
         x = "Head-to-head win rate vs teammate", y = NULL))

# Figure 3: finishing-position gap to the teammate
show_fig(
  ggplot(filter(pairs, paired), aes(gap, fill = group)) +
    geom_histogram(aes(y = after_stat(density)), binwidth = 1, colour = "white", linewidth = 0.2) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = muted) +
    facet_wrap(~group, ncol = 1) +
    scale_fill_manual(values = group_colours, guide = "none") +
    labs(title = "Gap to the teammate in classification order",
         subtitle = "Driver's position minus teammate's position: left of the line = ahead, right = behind",
         x = "Positions behind the teammate", y = "Share of races"))

# Figure 4: how races end - driver vs his teammates, incidents vs everything else
dnf_long <- by_driver %>%
  select(group, driver, Driver_Incident = incident_rate, Driver_Other = other_dnf_rate,
         Teammates_Incident = tm_incident_rate, Teammates_Other = tm_other_dnf_rate) %>%
  pivot_longer(-c(group, driver), names_to = c("who", "type"), names_sep = "_", values_to = "rate") %>%
  mutate(type = recode(type, Incident = "Incident (crash, spin, collision)",
                       Other = "Mechanical / other (incl. DNQ, DSQ)"),
         driver = factor(surname(driver), levels = surname(by_driver$driver)))
show_fig(
  ggplot(dnf_long, aes(who, rate, fill = type)) +
    geom_col(width = 0.7, colour = "white", linewidth = 0.4) +
    facet_wrap(~driver, nrow = 2) +
    scale_fill_manual(values = c("#e34948", "#c3c2b7")) +
    scale_y_continuous(labels = pct) +
    labs(title = "DNF rate: each driver against his teammates",
         subtitle = "Share of entries that did not finish. Panels: Stroll, then the Historically bad five, then the Long career five",
         x = NULL, y = "DNF rate") +
    theme(axis.text.x = element_text(angle = 40, hjust = 1)))

# Figure 5: accident-proneness, single-car vs multi-car
incident_long <- bind_rows(
  transmute(by_driver, group, driver, type = "Single-car (accident, spin)",
            rate = single_rate, lo = single_lo, hi = single_hi, tm_rate = tm_single_rate),
  transmute(by_driver, group, driver, type = "Multi-car (collision)",
            rate = multi_rate, lo = multi_lo, hi = multi_hi, tm_rate = tm_multi_rate)
) %>%
  mutate(type = factor(type, levels = unique(type)),
         driver = factor(driver, levels = by_driver$driver[order(by_driver$incident_rate)]))
show_fig(
  ggplot(incident_long, aes(rate, driver, colour = group)) +
    geom_pointrange(aes(xmin = lo, xmax = hi), linewidth = 0.8, size = 0.6) +
    geom_point(aes(x = tm_rate), shape = 4, size = 3, stroke = 1.2, colour = ink) +
    facet_wrap(~type) +
    scale_colour_manual(values = group_colours) +
    scale_x_continuous(labels = pct) +
    labs(title = "Accident-proneness: race-ending incidents per entry",
         subtitle = "Point = driver's rate, bar = exact 95% CI, cross = his teammates' rate in the same races",
         x = "Incident retirements / valid entries", y = NULL))

# Figure 6: Stroll season by season
show_fig(
  ggplot(stroll_by_season, aes(factor(year), rate)) +
    geom_hline(yintercept = 0.5, linetype = "dashed", colour = muted) +
    geom_pointrange(aes(ymin = lo, ymax = hi), colour = group_colours[["Stroll"]],
                    linewidth = 0.8, size = 0.7) +
    geom_text(aes(y = hi, label = sprintf("%d/%d", wins, races)), vjust = -0.7, size = 3.2, colour = ink) +
    scale_x_discrete(labels = sprintf("%d\n%s", stroll_by_season$year,
                                      surname(stroll_by_season$main_teammate))) +
    scale_y_continuous(labels = pct, limits = c(0, 1)) +
    labs(title = "Stroll's head-to-head rate by season",
         subtitle = "Point = wins/races that season, bar = exact 95% CI, name = main teammate",
         x = NULL, y = "Head-to-head win rate"))

# ==== 4. Is the Binomial model reasonable for Stroll's H2H? ==================
# Model: each paired race is Bernoulli(p) with the same p, independent of the
# others, so career wins ~ Binomial(n, p).
n_stroll <- nrow(stroll)
x_stroll <- sum(stroll$beat)
p_hat    <- x_stroll / n_stroll

# (a) Constant p: does the win rate differ between teammates? Some teammates
# have only a race or two, so the p-value is simulated rather than taken from
# the chi-square approximation.
chi_teammate <- chisq.test(table(stroll$tm_driver, stroll$beat), simulate.p.value = TRUE, B = B)

# (b) Constant p: do the season win rates vary more than Binomial seasons of
# the same lengths would? (more = overdispersion, i.e. p moves between seasons)
obs_season_var <- var(stroll_by_season$rate)
sim_season_var <- replicate(B, var(rbinom(nrow(stroll_by_season), stroll_by_season$races, p_hat) /
                                     stroll_by_season$races))

# (c) Independence: do losses cluster? Compare the longest losing streak and
# the number of runs with sequences of n independent Bernoulli(p_hat) races.
longest_losing <- function(b) { r <- rle(b); max(0, r$lengths[r$values == 0]) }
count_runs     <- function(b) length(rle(b)$lengths)
sim_races  <- matrix(rbinom(n_stroll * B, 1, p_hat), nrow = n_stroll)
sim_streak <- apply(sim_races, 2, longest_losing)
sim_runs   <- apply(sim_races, 2, count_runs)

model_check <- tibble(
  check     = c("Homogeneity of p across teammates (chi-square statistic)",
                "Variance of season win rates",
                "Longest losing streak",
                "Number of runs"),
  observed  = c(chi_teammate$statistic, obs_season_var,
                longest_losing(stroll$beat), count_runs(stroll$beat)),
  sim_2.5   = c(NA, quantile(sim_season_var, 0.025), quantile(sim_streak, 0.025), quantile(sim_runs, 0.025)),
  sim_97.5  = c(NA, quantile(sim_season_var, 0.975), quantile(sim_streak, 0.975), quantile(sim_runs, 0.975)),
  # one-sided: the direction that would signal a violation
  p_value   = c(chi_teammate$p.value, mean(sim_season_var >= obs_season_var),
                mean(sim_streak >= longest_losing(stroll$beat)),
                mean(sim_runs <= count_runs(stroll$beat))),
  violation_if = c("rates differ by teammate", "more spread than Binomial (overdispersion)",
                   "longer streak than chance", "fewer runs than chance (clustering)")
)

# (d) Fit: season win counts against Binomial(n_season, p_hat)
season_fit <- stroll_by_season %>%
  transmute(year, races, wins, expected = races * p_hat,
            p_this_few_or_fewer = pbinom(wins, races, p_hat),
            p_this_many_or_more = 1 - pbinom(wins - 1, races, p_hat))

# Observed vs fitted CDF of the season win count. Seasons differ in length, so
# the fitted CDF is the average of the Binomial(n_season, p_hat) CDFs.
cdf <- tibble(wins = 0:(max(stroll_by_season$wins) + 3)) %>%
  rowwise() %>%
  mutate(Observed = mean(stroll_by_season$wins <= wins),
         `Binomial model` = mean(pbinom(wins, stroll_by_season$races, p_hat))) %>%
  ungroup() %>%
  pivot_longer(-wins, names_to = "cdf", values_to = "prob")
show_fig(
  ggplot(cdf, aes(wins, prob, colour = cdf)) +
    geom_step(linewidth = 0.9, direction = "hv") +
    scale_colour_manual(values = c("Observed" = "#2a78d6", "Binomial model" = "#eb6834")) +
    scale_y_continuous(labels = pct) +
    labs(title = "Model check: Stroll's head-to-head wins per season",
         subtitle = sprintf("Observed CDF over %d seasons vs the CDF implied by Binomial(races that season, %.3f)",
                            nrow(stroll_by_season), p_hat),
         x = "Head-to-head wins in a season", y = "Cumulative share of seasons"))

cat("\n==== Model check: Stroll's wins ~ Binomial(", n_stroll, ", p), p-hat =", round(p_hat, 4), "====\n")
print(model_check, width = Inf)
print(season_fit, width = Inf)

# ==== 5. Simulation ==========================================================
# Simulation p-value with the +1 correction, so it can never be exactly 0.
sim_p_two_sided <- function(sim, obs) {
  lower <- (sum(sim <= obs) + 1) / (length(sim) + 1)
  upper <- (sum(sim >= obs) + 1) / (length(sim) + 1)
  min(1, 2 * min(lower, upper))
}

# (a) Benchmark: what would a driver from the group do over a career as long as
# Stroll's? The Beta is fitted by method of moments to the group drivers' own
# H2H rates, so it carries the driver-to-driver spread, not just the average.
beta_mom <- function(rates) {
  m <- mean(rates)
  k <- m * (1 - m) / var(rates) - 1
  stopifnot(k > 0)
  c(alpha = m * k, beta = (1 - m) * k)
}
cat("\n==== Simulation (B =", B, ") ====\n",
    "(a) One repetition = one hypothetical driver from the group: his true win probability p is\n",
    "    drawn from the group's fitted Beta, then he races", n_stroll, "times (Stroll's career length).\n",
    "(b) One repetition = Stroll's", n_stroll, "races replayed against a teammate of equal ability (p = 0.5).\n",
    "(c) One repetition = a replayed Stroll career with p = p-hat, from which a 95% CI is rebuilt.\n")

benchmark_sims <- bind_rows(lapply(c(group_bad, group_long), function(g) {
  fit <- beta_mom(others$h2h_rate[others$group == g])
  p   <- rbeta(B, fit[["alpha"]], fit[["beta"]])
  tibble(group = factor(g, levels = group_levels), alpha = fit[["alpha"]], beta = fit[["beta"]],
         sim_wins = rbinom(B, n_stroll, p))
}))

benchmark <- benchmark_sims %>%
  group_by(group, alpha, beta) %>%
  summarise(sim_median  = median(sim_wins),
            sim_2.5     = quantile(sim_wins, 0.025),
            sim_97.5    = quantile(sim_wins, 0.975),
            percentile  = mean(sim_wins <= x_stroll),
            p_two_sided = sim_p_two_sided(sim_wins, x_stroll),
            .groups = "drop")

# (b) Equal teammate
equal_sims  <- rbinom(B, n_stroll, 0.5)
p_equal_sim <- (sum(abs(equal_sims - n_stroll / 2) >= abs(x_stroll - n_stroll / 2)) + 1) / (B + 1)

# (c) Do the 95% intervals really cover 95% of the time at Stroll's n and p-hat?
cover_x  <- rbinom(B, n_stroll, p_hat)
covers   <- function(ci) mean(ci$lo <= p_hat & p_hat <= ci$hi)
coverage <- c(exact = covers(exact_ci(cover_x, n_stroll)), wilson = covers(wilson_ci(cover_x, n_stroll)))

bind_rows(
  transmute(benchmark, simulation = paste("(a) Benchmark:", group), alpha, beta,
            sim_median, sim_2.5, sim_97.5, stroll_wins = x_stroll, percentile, p_two_sided),
  tibble(simulation = "(b) Equal teammate (p = 0.5)", sim_median = median(equal_sims),
         sim_2.5 = quantile(equal_sims, 0.025), sim_97.5 = quantile(equal_sims, 0.975),
         stroll_wins = x_stroll, percentile = mean(equal_sims <= x_stroll), p_two_sided = p_equal_sim)
) %>%
  print(width = Inf)
cat("(c) Coverage of the 95% CI at n =", n_stroll, ": exact", coverage[["exact"]],
    ", Wilson", coverage[["wilson"]], "\n")

# ==== 6. Inference ===========================================================
# The tests below were fixed before looking at the results; Holm's adjustment
# is applied across all of them.
two_prop <- function(test, x1, n1, x2, n2) {
  # prop.test() warns when an expected count is below 5. The warning is turned
  # into a column, so the results table itself says which p-values are rough.
  t <- suppressWarnings(prop.test(c(x1, x2), c(n1, n2)))
  pooled_rate <- (x1 + x2) / (n1 + n2)
  tibble(test, method = "two-proportion test", stroll = x1 / n1, comparison = x2 / n2,
         diff_lo = t$conf.int[1], diff_hi = t$conf.int[2], p_raw = t$p.value,
         small_counts = min(pooled_rate, 1 - pooled_rate) * min(n1, n2) < 5)
}

# Primary: Stroll's p. H0: p = 0.5 only asks "is he different from an equal
# teammate?" - it says nothing about "historically bad"; the benchmark tests do.
binom_equal <- binom.test(x_stroll, n_stroll, p = 0.5)
stroll_ci <- tibble(
  interval = c("Exact (Clopper-Pearson)", "Wilson"),
  lo = c(binom_equal$conf.int[1], wilson_ci(x_stroll, n_stroll)$lo),
  hi = c(binom_equal$conf.int[2], wilson_ci(x_stroll, n_stroll)$hi)
)

pooled <- function(g) filter(by_group, group == g)
tests <- bind_rows(
  tibble(test = "H2H: Stroll vs an equal teammate (p = 0.5)", method = "exact binomial test",
         stroll = p_hat, comparison = 0.5,
         diff_lo = binom_equal$conf.int[1] - 0.5, diff_hi = binom_equal$conf.int[2] - 0.5,
         p_raw = binom_equal$p.value),
  # driver-level comparison: Stroll's wins against the simulated group drivers
  transmute(benchmark, test = paste("H2H: Stroll vs", group, "drivers (driver level)"),
            method = "Beta-Binomial simulation", stroll = p_hat,
            comparison = alpha / (alpha + beta), p_raw = p_two_sided),
  # pooled comparison: secondary, because pooling lets long careers dominate
  bind_rows(lapply(c(group_bad, group_long), function(g) {
    two_prop(paste("H2H: Stroll vs", g, "(pooled)"),
             x_stroll, n_stroll, pooled(g)$h2h_wins, pooled(g)$h2h_n)
  })),
  two_prop("DNF rate: Stroll vs his teammates",
           stroll_row$n_dnf, stroll_row$entries, stroll_row$tm_n_dnf, stroll_row$h2h_n),
  two_prop("Incident rate: Stroll vs his teammates",
           stroll_row$n_incident, stroll_row$entries, stroll_row$tm_n_incident, stroll_row$h2h_n),
  two_prop("Single-car incident rate: Stroll vs his teammates",
           stroll_row$n_single, stroll_row$entries, stroll_row$tm_n_single, stroll_row$h2h_n),
  two_prop("Multi-car incident rate: Stroll vs his teammates",
           stroll_row$n_multi, stroll_row$entries, stroll_row$tm_n_multi, stroll_row$h2h_n),
  bind_rows(lapply(c(group_bad, group_long), function(g) {
    two_prop(paste("Incident rate: Stroll vs", g, "(pooled)"),
             stroll_row$n_incident, stroll_row$entries, pooled(g)$n_incident, pooled(g)$entries)
  }))
) %>%
  mutate(p_holm = p.adjust(p_raw, method = "holm"),
         small_counts = coalesce(small_counts, FALSE))

# Accident-proneness at driver level: Stroll's place among each group's drivers
# (1 = highest incident rate)
incident_rank <- bind_rows(lapply(c(group_bad, group_long), function(g) {
  rates <- c(stroll_row$incident_rate, others$incident_rate[others$group == g])
  tibble(group = g, stroll_rank = rank(-rates)[1], out_of = length(rates))
}))

cat("\n==== Inference ====\n95% intervals for Stroll's H2H probability p:\n")
print(stroll_ci)
cat("\nPre-specified tests (diff_lo / diff_hi = 95% CI for Stroll minus comparison;",
    "\nsmall_counts = expected count below 5, p-value only approximate):\n")
print(tests, n = Inf, width = Inf)
cat("\nStroll's incident rate ranked among each group's drivers (1 = most incidents):\n")
print(incident_rank)