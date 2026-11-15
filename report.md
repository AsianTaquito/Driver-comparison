# How Bad Is Lance Stroll? Milestone report

**Question.** How does Lance Stroll's race performance relative to his teammates compare with drivers who are classified, by rule, as historically weak (1990 to present)?

## 1. Data preparation

- **Data:** Kaggle `jtrotman/formula-1-race-data`, races from 1990 to the latest race with results (685 races).
- **Exclusions:** entries where the driver did not start (2 for Stroll) and races without exactly one teammate (1 for Stroll), leaving Stroll 208 paired races.
- **Derived variables:** `beat` = 1 if the driver is classified ahead of his teammate (a retirement counts as a loss), plus `gap`, `dnf` and `incident`, all from one status mapping applied to every driver.
- **Comparison groups:** five drivers each, who qualify by rule on their *grid* head-to-head rate, not on the race outcome being tested: "Historically bad" (bottom 15%) and "Long career, never contended" (three or more full seasons, no wins, grid rate below 0.5).

## 2. Exploratory visualization

Figure 1 of `stats.r` plots each driver's head-to-head win rate with its exact 95% confidence interval, coloured by group, against the 50% line of an equal teammate.

Stroll finished ahead of his teammate in 78 of 208 races (37.5%, exact 95% CI 30.9% to 44.5%). The Historically bad drivers average 24.9% and the Long career drivers 40.9%.

## 3. Preliminary probability model

Each paired race has two outcomes and no ties, so `beat` ~ Bernoulli(p) on {0, 1}, and wins over a fixed n races ~ **Binomial(n, p)** if p is constant and races are independent. For Stroll n = 208 and p-hat = 0.375. The data shows p is not constant (27.6% against Alonso, 57.1% against Sirotkin), so across the drivers of a group p is given a Beta distribution, which makes wins **Beta-Binomial**.

## 4. Model-checking plan

Section 3 already shows that Stroll's p changes with the teammate, so the checks below don't assume a constant p. They measure how far his record is from a single Binomial(208, 0.375), which shows whether that extra spread is real and whether the Beta-Binomial is needed:

1. **Variation by teammate:** a chi-square test of wins and losses by teammate, to check whether the differences in section 3 are larger than chance. Some teammates only shared a race or two with him, so the p-value is simulated (10,000 tables) instead of taken from the chi-square approximation.
2. **Variation by season (overdispersion):** I simulate his seasons from Binomial(races that season, 0.375) and check whether his real season win rates vary more than the simulated ones. More spread than the Binomial allows supports the Beta-Binomial.
3. **Independence:** his longest losing streak and his number of win/loss runs, compared with 10,000 simulated sequences of 208 independent races. A longer streak or fewer runs than chance would mean losses cluster.
4. **Fit:** his observed wins per season against the Binomial expected counts, and the observed CDF of season wins against the CDF the model implies.

## 5. Simulation and inference plan

**Simulation.** I run three simulations of 10,000 repetitions each, with `set.seed(2026)`. The main one benchmarks Stroll against each group: I fit a Beta distribution (method of moments) to the head-to-head rates of the group's five drivers, then simulate hypothetical drivers from that group with careers as long as Stroll's, drawing p from the Beta and wins from `rbinom(1, 208, p)`. Where Stroll's 78 wins fall in that distribution gives his percentile and a two-sided simulation p-value; this weighs each group driver equally and keeps the driver-to-driver spread. The second simulates 208 races against a teammate of equal ability, `rbinom(1, 208, 0.5)`, and takes the share of careers with 78 or fewer wins, or the equally extreme 130 or more, as a simulation p-value to compare with the exact binomial test. The third replays Stroll's career at p = 0.375 to check how often the exact and Wilson 95% intervals actually contain the true p.

**Inference:**

- Exact binomial test of H0: p = 0.5, and an exact (Clopper-Pearson) and Wilson 95% confidence interval for Stroll's p. Because p varies by teammate, this p is his career average over the teammates he actually had, not one fixed value. The test only asks whether he differs from an equal teammate; the group comparisons are what speak to "historically bad".
- Two-proportion tests of Stroll's head-to-head rate (0.375) against each group's pooled rate. These are secondary, since pooling lets the longest careers dominate.
- DNF, incident, single-car and multi-car incident rates compared with his own teammates' rates in the same races (raw DNF rates mostly reflect the era), and his incident rate against each group's pooled rate, each as a difference in proportions with a 95% interval. I also rank his incident rate among each group's drivers.
- All tests were fixed in advance and are Holm-adjusted together. Tests with expected counts below 5 are flagged as approximate.
