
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