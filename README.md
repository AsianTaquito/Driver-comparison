# How Bad Is Lance Stroll?

Probability and statistical inference course project. The question: **how does Lance Stroll's race performance relative to his teammates compare with drivers who are classified, by rule, as historically weak (1990 to present)?**

All code is in [stats.r](stats.r). The one-page milestone report is in [report.md](report.md). This README has the detail behind it: how to reproduce the analysis, the full definitions, and the results of the first complete run.

**Result so far:** Stroll finishes ahead of his teammate in 37.5% of races (78 of 208), clearly less often than an equal teammate would. That is well above the 24.9% average of the "Historically bad" drivers and a little below the 40.9% average of the "Long career, never contended" drivers. The data cannot firmly separate him from either group.

## Reproducing the analysis

### Getting the data

The data is the Kaggle dataset [`jtrotman/formula-1-race-data`](https://www.kaggle.com/datasets/jtrotman/formula-1-race-data) (Ergast-format CSVs). It is not stored in this repository. Download it with `kagglehub` and copy the five files the script needs into `data/formula-1-race-data/`. Run this from the project folder:

```python
# pip install kagglehub
import kagglehub, os, shutil

path = kagglehub.dataset_download("jtrotman/formula-1-race-data")
print(path)  # the last folder of this path is the dataset version

os.makedirs("data/formula-1-race-data", exist_ok=True)
for f in ["races.csv", "results.csv", "drivers.csv", "status.csv", "driver_standings.csv"]:
    shutil.copy(os.path.join(path, f), "data/formula-1-race-data")
```

- Dataset version used for this report: **136**, downloaded **2026-11-15**. It runs to the 2026 Brazilian Grand Prix (round 20 of 23).
- The dataset is updated after every race. To reproduce these exact numbers, download `"jtrotman/formula-1-race-data/versions/136"` instead.
- Missing values are written as `\N` in the files.

### Running it

```
Rscript stats.r
```

Run it from the project folder. It prints every table to the terminal and saves nothing to disk. The figures are drawn only when the script is run interactively, for example with `source("stats.r")` in RStudio. If the CSVs are missing it stops with a message saying which files it needs.

- R 4.6.1
- Packages (all part of the tidyverse): readr 2.2.0, dplyr 1.2.1, tidyr 1.3.2, ggplot2 4.0.3
- `set.seed(2026)`; every simulation uses B = 10,000 repetitions

## Driver comparison app

[app.R](app.R) is a Shiny app that compares any drivers on any of 12 statistics (teammate head-to-head, results, reliability and incidents), over any range of seasons, with the same definitions as `stats.r`. Its Simulation tab runs the `stats.r` simulations for every selected driver: a Binomial benchmark at a chosen p, or a Beta-Binomial benchmark fitted to a group of drivers the user picks, plus interval coverage and the Binomial model checks.

```
install.packages("shiny")   # once
shiny::runApp()              # from the project folder
```

**Data.** The app uses [F1DB](https://github.com/f1db/f1db) (CC BY 4.0), release `v2026.23.0`, not the Kaggle data used by `stats.r`. F1DB records the *entrant* (the team that entered the car), which the Kaggle/Ergast data does not: there, cars are grouped by chassis maker, so before the 1980s a privateer in a customer Maserati or Cooper is indistinguishable from the works team. In the app, **teammates are drivers entered by the same entrant in the same chassis in the same race**; in a team of three or more cars each driver is compared with every teammate. Shared cars (1950s) are not head-to-heads, and 51 1950s entries whose entrant is ambiguous get no teammate. To update the data, download `f1db-csv.zip` from the [F1DB releases](https://github.com/f1db/f1db/releases) and copy these five files into `data/f1db/`: `f1db-races-race-results.csv`, `f1db-seasons-entrants-drivers.csv`, `f1db-drivers.csv`, `f1db-races.csv`, `f1db-entrants.csv`.

The data prep is in [prep.R](prep.R). `Rscript prep.R` runs a self-check. Up to the same race (2026 Brazil), it reproduces Stroll's head-to-head (78/208), grid, DNF and single-car incident numbers below exactly. Both-finished (50/142) and multi-car incidents (13) are each one race off, because the two sources record two races differently (for example, 2025 Abu Dhabi: Puncture in F1DB, Collision damage in Ergast). Grid has 208 races instead of 206 because F1DB has the two grids missing from the Kaggle data.

## Statistical framing

- **Population / process:** the process that generates teammate-relative race outcomes for F1 drivers in equal machinery, 1990 to present.
- **Timeframe:** every race from 1990 to the latest race with results in the dataset. All counts use only these races.
- **Observational unit:** one race entry by a driver, paired with his teammate's entry in the same race.
- **Primary random variable:** `beat` = 1 if the driver is classified ahead of his teammate. Each race is modelled as Bernoulli(p), so career wins are Binomial(n, p).
- **Secondary variables:** `dnf` (did not finish), `incident` (race ended in a crash, spin or collision), and `gap` (driver's classified position minus his teammate's; positive = behind).
- **Parameters:** Stroll's p; the distribution of p across the drivers of each comparison group; Stroll's DNF and incident rates against his teammates'.

## Definitions

The same definitions are applied to every driver.

| Term | Definition |
| --- | --- |
| Non-start | The driver did not take the start. Excluded entirely, and counted. |
| Valid entry | Every other entry. This is the denominator for DNF and incident rates. |
| Finished | Status `Finished` or `+n Lap(s)`. |
| DNF | A valid entry that did not finish. This includes `Did not qualify`, `Did not prequalify`, `107% Rule`, `Disqualified` and `Excluded`, which are treated as performance failures, plus all retirements. |
| Single-car incident | Status `Accident` or `Spun off`: the driver went off on his own. |
| Multi-car incident | Status `Collision` or `Collision damage`: another car was involved. |
| Mechanical / other DNF | Every other DNF. |
| Incident rate | Incident retirements / valid entries. Reported separately from the head-to-head result. |

**Head-to-head (H2H).**

- **Primary:** every race where the driver and exactly one teammate both have a valid entry. The winner is the driver with the lower `positionOrder`, the dataset's classification order, which ranks retirements by laps completed and non-qualifiers last. Retirements therefore count as losses. This is a deliberate choice: retirements are treated as part of a driver's performance.
- **Sensitivity:** the same, restricted to races where both cars finished.

**Where the data forced a choice.**

- The dataset has no "Did not start" status. A driver who did not start is marked `W` in the `positionText` column and keeps the reason (for example `Gearbox`) as his status. Non-starts are identified from that marker.
- Nine `Withdrew` entries are cars that raced and were retired during the race. They are valid entries and count as DNFs.
- Two races (2025 Qatar, 2026 Brazil) have no grid positions in this version of the dataset. They are left out of the grid rate used to choose the groups; they are still used for every result.
- A grid position of 0 means no grid slot (pit-lane start or did not qualify) and is ranked last. If both teammates have no grid slot, neither counts as starting ahead.
- The 2026 season is unfinished, so the 2026 championship positions are the standings after round 20.

## Comparison groups

Group membership is decided in two steps.

**Step 1: who qualifies, by rule.** A comparison driver must have:

- at least 20 head-to-head entries since 1990;
- never finished in the top 5 of the World Drivers' Championship in any season of his career (pre-1990 seasons included);
- and he cannot be Stroll.

The selection metric is the **grid H2H rate**: the share of head-to-head entries in which the driver started ahead of his teammate. It is deliberately different from the race H2H rate tested below, so drivers are not selected on the outcome being tested.

1. **Historically bad:** eligible drivers whose grid H2H rate is in the bottom 15% of all eligible drivers.
2. **Long career, never contended:** eligible drivers not in group 1, with at least three full seasons (a valid entry in every race of the season), zero race wins, and a grid H2H rate below 0.5.

**Step 2: five drivers per group, chosen by hand** from the drivers who qualify. The script stops if a chosen driver does not qualify for his group. There is no "pay driver" group, because the dataset has no objective way to identify one.

## Results

Every number below comes from the terminal output of `stats.r` run on dataset version 136. If the data is updated, re-run the script and update this section.

### Data used

- 685 races, from the 1990 United States Grand Prix (1990-03-11) to the 2026 Brazilian Grand Prix (2026-11-08).
- Stroll has 211 entries. 2 non-starts are excluded, leaving 209 valid entries (the denominator for DNF and incident rates). 1 of those had no teammate with a valid entry and 0 were in a team of three or more cars, leaving **208 head-to-head races**. Both cars finished in 141 of them.
- The 2 non-starts are the 2023 Singapore and 2024 São Paulo Grands Prix. The race without a teammate is the 2020 British Grand Prix, where his teammate did not start.
- 2 of Stroll's head-to-head races have no grid positions in the dataset. This only affects the grid rate used to choose the groups, not any result below.
- The script prints the same counts for every comparison driver, and the class given to every status string.

### Comparison groups

104 drivers are eligible. 16 qualify as *Historically bad* (grid head-to-head rate of 20.3% or lower, the bottom 15%) and 17 as *Long career, never contended*. Five drivers per group were then chosen by hand from those lists; the script prints every qualifier with a `selected` column. For reference, Stroll's own grid head-to-head rate is 24.8% (51/206).

| Group | Driver | Years | Valid entries | Full seasons | Grid H2H | Grid rate | Best championship finish |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Historically bad | Nelson Piquet Jr. | 2008-2009 | 28 | 1 | 1/28 | 3.6% | 12 |
| Historically bad | Logan Sargeant | 2023-2024 | 36 | 1 | 2/36 | 5.6% | 21 |
| Historically bad | Ricardo Zonta | 1999-2004 | 37 | 1 | 4/37 | 10.8% | 14 |
| Historically bad | Nikita Mazepin | 2021-2021 | 21 | 0 | 3/21 | 14.3% | 21 |
| Historically bad | Nicholas Latifi | 2020-2022 | 61 | 3 | 10/61 | 16.4% | 17 |
| Long career, never contended | Guanyu Zhou | 2022-2024 | 68 | 3 | 19/68 | 27.9% | 18 |
| Long career, never contended | Yuki Tsunoda | 2021-2026 | 116 | 4 | 45/115 | 39.1% | 12 |
| Long career, never contended | Daniil Kvyat | 2014-2020 | 110 | 3 | 45/110 | 40.9% | 7 |
| Long career, never contended | Marcus Ericsson | 2014-2018 | 97 | 4 | 39/95 | 41.1% | 17 |
| Long career, never contended | Kevin Magnussen | 2014-2024 | 185 | 8 | 86/183 | 47.0% | 9 |

### 1. Head-to-head against the teammate (primary outcome)

Stroll was classified ahead of his teammate in **78 of 208 races (37.5%, exact 95% CI 30.9% to 44.5%)**. His interval lies entirely below the 50% line of an equal teammate. The *Historically bad* drivers range from 13.9% to 37.8% and the *Long career, never contended* drivers from 36.2% to 45.3%.

| Group | Driver | H2H wins/races | Rate | Exact 95% CI | Both finished: wins/races | Both finished: rate | Mean gap |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Stroll | Lance Stroll | 78/208 | 37.5% | 30.9% to 44.5% | 49/141 | 34.8% | +1.68 |
| Historically bad | Ricardo Zonta | 14/37 | 37.8% | 22.5% to 55.2% | 0/8 | 0.0% | +1.41 |
| Historically bad | Nikita Mazepin | 6/21 | 28.6% | 11.3% to 52.2% | 3/14 | 21.4% | +0.71 |
| Historically bad | Nicholas Latifi | 16/61 | 26.2% | 15.8% to 39.1% | 4/37 | 10.8% | +1.52 |
| Historically bad | Nelson Piquet Jr. | 5/28 | 17.9% | 6.1% to 36.9% | 3/15 | 20.0% | +5.25 |
| Historically bad | Logan Sargeant | 5/36 | 13.9% | 4.7% to 29.5% | 0/23 | 0.0% | +3.08 |
| Long career, never contended | Marcus Ericsson | 43/95 | 45.3% | 35.0% to 55.8% | 23/55 | 41.8% | +0.63 |
| Long career, never contended | Daniil Kvyat | 47/110 | 42.7% | 33.3% to 52.5% | 31/73 | 42.5% | +1.06 |
| Long career, never contended | Kevin Magnussen | 77/183 | 42.1% | 34.8% to 49.6% | 52/126 | 41.3% | +0.35 |
| Long career, never contended | Guanyu Zhou | 26/68 | 38.2% | 26.7% to 50.8% | 17/49 | 34.7% | +0.63 |
| Long career, never contended | Yuki Tsunoda | 42/116 | 36.2% | 27.5% to 45.6% | 30/87 | 34.5% | +2.59 |

Stroll's rate is higher than that of 4 of the 5 *Historically bad* drivers and 1 of the 5 *Long career, never contended* drivers. The driver-level (unweighted) mean rate is 24.9% for *Historically bad* and 40.9% for *Long career, never contended*; the pooled rates are 25.1% and 41.1%. Pooling adds all races together, so it weights each driver by his number of races, while the driver-level mean counts every driver once.

| Group | Drivers | H2H wins/races | Pooled rate | Driver-level mean | Both finished: pooled | Both finished: driver-level mean | Gap: mean / median / SD |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Stroll | 1 | 78/208 | 37.5% | 37.5% | 34.8% | 34.8% | +1.68 / +1.5 / 5.84 |
| Historically bad | 5 | 46/183 | 25.1% | 24.9% | 10.3% | 10.4% | +2.28 / +2.0 / 5.20 |
| Long career, never contended | 5 | 235/572 | 41.1% | 40.9% | 39.2% | 38.9% | +1.02 / +1.0 / 5.32 |

**Sensitivity (both cars finished).** Stroll won 49 of 141 (34.8%), against driver-level means of 10.4% (*Historically bad*) and 38.9% (*Long career, never contended*). Counting retirements as losses therefore moves Stroll's rate by +2.7 percentage points. The first version of this project reported this both-finished number.

The gap is the driver's classified position minus his teammate's, so positive means behind. Stroll is on average 1.68 positions behind (median +1.5, SD 5.84). The pooled *Historically bad* races average 2.28 positions behind and the *Long career, never contended* races 1.02. The spread is similar in all three (SD 5.2 to 5.8), because one retirement can move the gap by ten places or more.

Stroll's season rate runs from 19.0% in 2023 (4/21, mainly against Alonso) to 59.1% in 2021 (13/22, mainly against Vettel). A season has only about 20 races, so every seasonal interval is wide; the table below shows the same record by teammate.

| Teammate | Seasons | H2H wins/races | Rate | Both finished: wins/races |
| --- | --- | --- | --- | --- |
| Felipe Massa | 2017 | 6/19 | 31.6% | 6/12 |
| Paul di Resta | 2017 | 1/1 | 100.0% | - |
| Sergey Sirotkin | 2018 | 12/21 | 57.1% | 12/16 |
| Sergio Pérez | 2019-2020 | 10/35 | 28.6% | 10/24 |
| Nico Hülkenberg | 2020-2022 | 2/3 | 66.7% | 2/3 |
| Sebastian Vettel | 2021-2022 | 23/42 | 54.8% | 23/30 |
| Fernando Alonso | 2023-2026 | 24/87 | 27.6% | 24/56 |

### 2. Is the Binomial model reasonable for Stroll?

The model says each of Stroll's 208 races is an independent Bernoulli(p) trial with one constant p, so his wins are Binomial(208, p) with p-hat = 0.375. Each check compares what happened with 10,000 simulated careers from that model.

| Check | Observed | Model: middle 95% of simulations | p-value | A small p-value means |
| --- | --- | --- | --- | --- |
| Homogeneity of p across teammates (chi-square statistic) | 16.7 | - | 0.006 | rates differ by teammate |
| Variance of season win rates | 0.0194 | 0.00349 to 0.0239 | 0.082 | more spread than Binomial (overdispersion) |
| Longest losing streak | 9 | 6 to 16 | 0.684 | longer streak than chance |
| Number of runs | 85 | 83 to 113 | 0.053 | fewer runs than chance (clustering) |

- **Constant p, by teammate:** his win rate is not the same against every teammate (p = 0.006). Against teammates he raced at least 10 times his rate runs from 27.6% (Fernando Alonso) to 57.1% (Sergey Sirotkin).
- **Constant p, by season:** his season win rates have variance 0.0194; Binomial seasons of the same lengths give 0.0035 to 0.0239 (p = 0.082), so the season-to-season spread is within what the model allows.
- **Independence:** his longest losing streak is 9 races (p = 0.684) and his results form 85 runs (p = 0.053), so his losses do not clearly cluster more than independent races would.
- **Fit:** the season furthest from the model is 2021, with 13 wins where 8.2 were expected. The observed CDF of season win counts moves in large steps because there are only 10 seasons.

**Verdict.** The Binomial model is a useful summary of Stroll's *average* head-to-head rate, but its assumptions do not fully hold: p is not one fixed number, it depends on the teammate (and the car). The practical consequence is that Binomial intervals and p-values for Stroll are somewhat too confident. It is also why the benchmark comparison below lets p vary from driver to driver (a Beta-Binomial) instead of treating a whole group as one pooled p.

### 3. Simulation

All simulations use B = 10,000 repetitions and `set.seed(2026)`.

- **(a) Benchmark.** One repetition is one hypothetical driver from the group with a career as long as Stroll's: his p is drawn from the Beta distribution fitted (method of moments) to the group drivers' head-to-head rates, then his wins are drawn from Binomial(208, p).
- **(b) Equal teammate.** One repetition is Stroll's 208 races replayed against a teammate of equal ability: wins ~ Binomial(208, 0.5).
- **(c) Interval coverage.** One repetition is a replayed career with p = p-hat = 0.375, from which the 95% interval is rebuilt and checked for whether it contains 0.375.

| Simulation | Fitted Beta (alpha, beta) | Simulated wins: median (middle 95%) | Stroll's wins | Share of simulations at or below Stroll | Two-sided p |
| --- | --- | --- | --- | --- | --- |
| (a) Benchmark: Historically bad | 5.0, 15.1 | 50 (17 to 97) | 78 | 89.7% | 0.225 |
| (a) Benchmark: Long career, never contended | 74.4, 107.5 | 85 (65 to 106) | 78 | 26.8% | 0.536 |
| (b) Equal teammate (p = 0.5) | - | 104 (90 to 118) | 78 | 0.0% | < 0.001 |

A simulated *Historically bad* driver wins a median of 50 of 208 races (middle 95%: 17 to 97). Stroll's 78 wins are at the 90th percentile of that distribution (89.7% of simulated careers have 78 wins or fewer; two-sided p = 0.225), so his record is better than most of this group but inside the range a driver from it could produce.

A simulated *Long career, never contended* driver wins a median of 85 of 208 races (middle 95%: 65 to 106). Stroll's 78 wins are at the 27th percentile of that distribution (26.8%; two-sided p = 0.536), so his record is a little below the middle of this group and well inside its range.

Against an equal teammate the simulated median is 104 wins, and a result as far from that as Stroll's occurs with probability < 0.001. The exact interval covered the true value in 96.4% of replayed careers and the Wilson interval in 95.0% (nominal 95%). The exact interval is built to cover at least 95%, so it tends to be a little conservative.

### 4. Inference

Stroll's head-to-head probability p: p-hat = 78/208 = 0.375.

| 95% interval for p | Lower | Upper |
| --- | --- | --- |
| Exact (Clopper-Pearson) | 30.9% | 44.5% |
| Wilson | 31.2% | 44.2% |

The tests below were chosen before looking at the results. Holm's adjustment is applied across all of them.

| Test | Method | Stroll | Comparison | 95% CI for the difference | Raw p | Holm p |
| --- | --- | --- | --- | --- | --- | --- |
| H2H: Stroll vs an equal teammate (p = 0.5) | exact binomial test | 37.5% | 50.0% | -19.1 to -5.5 pts | < 0.001 | 0.004 |
| H2H: Stroll vs Historically bad drivers (driver level) | Beta-Binomial simulation | 37.5% | 24.9% | - | 0.225 | 1.000 |
| H2H: Stroll vs Long career, never contended drivers (driver level) | Beta-Binomial simulation | 37.5% | 40.9% | - | 0.536 | 1.000 |
| H2H: Stroll vs Historically bad (pooled) | two-proportion test | 37.5% | 25.1% | +2.8 to +22.0 pts | 0.012 | 0.120 |
| H2H: Stroll vs Long career, never contended (pooled) | two-proportion test | 37.5% | 41.1% | -11.6 to +4.5 pts | 0.412 | 1.000 |
| DNF rate: Stroll vs his teammates | two-proportion test | 21.1% | 15.9% | -2.7 to +13.1 pts | 0.215 | 1.000 |
| Incident rate: Stroll vs his teammates | two-proportion test | 8.6% | 3.8% | -0.3 to +9.9 pts | 0.070 | 0.494 |
| Single-car incident rate: Stroll vs his teammates (*) | two-proportion test | 1.9% | 1.4% | -2.5 to +3.4 pts | 1.000 | 1.000 |
| Multi-car incident rate: Stroll vs his teammates | two-proportion test | 6.7% | 2.4% | -0.2 to +8.8 pts | 0.062 | 0.494 |
| Incident rate: Stroll vs Historically bad (pooled) | two-proportion test | 8.6% | 17.5% | -16.1 to -1.7 pts | 0.013 | 0.120 |
| Incident rate: Stroll vs Long career, never contended (pooled) | two-proportion test | 8.6% | 7.1% | -3.2 to +6.2 pts | 0.583 | 1.000 |

(*) An expected count is below 5, so this p-value is only approximate.

- **Equal teammate.** H0: p = 0.5 is rejected (exact binomial test, raw p < 0.001, Holm p = 0.004). This only says whether Stroll differs from a teammate of equal ability; it says nothing about "historically bad".
- **Benchmark, driver level (main comparison).** Stroll's 37.5% compares with a group mean of 24.9% for *Historically bad* (two-sided p = 0.225) and 40.9% for *Long career, never contended* (p = 0.536). This treats each driver as one observation and carries the driver-to-driver spread, so with five drivers per group it has little power.
- **Benchmark, pooled (secondary).** Against the pooled *Historically bad* races the difference is +12.4 points (raw p = 0.012, Holm p = 0.120: not significant after adjustment); against the pooled *Long career, never contended* races it is -3.6 points (raw p = 0.412, Holm p = 1.000). Pooling treats every race as independent with one common p and lets long careers dominate, so it overstates the evidence.

### 5. DNF rate (secondary)

Stroll failed to finish 44 of 209 valid entries (21.1%); his teammates failed to finish 15.9% of the same races. The difference is +5.2 points (95% CI -2.7 to +13.1, raw p = 0.215, Holm p = 1.000). Split by cause, mechanical and other non-crash DNFs are 12.4% for Stroll and 12.0% for his teammates, and incidents 8.6% and 3.8%. For comparison, the pooled DNF rate is 31.7% for *Historically bad* and 18.9% for *Long career, never contended*.

### 6. Accident-proneness (separate from the head-to-head result)

Model: each valid entry ends in an incident with probability r, so a career count is Binomial(n, r). Stroll has **18 incident retirements in 209 valid entries (8.6%, exact 95% CI 5.2% to 13.3%)**: 4 single-car (1.9%, CI 0.5% to 4.8%) and 14 multi-car (6.7%, CI 3.7% to 11.0%).

- **Against his teammates:** 3.8% for them in the same races (1.4% single-car, 2.4% multi-car). The difference in total incident rate is +4.8 points (95% CI -0.3 to +9.9, raw p = 0.070, Holm p = 0.494). Single-car incidents, the clearer sign of driver error, differ by +0.5 points; multi-car collisions, where blame is unknown, by +4.3 points.
- **Against the groups, driver level:** Stroll's incident rate ranks 6 of 6 when placed among the *Historically bad* drivers and 2 of 6 among the *Long career, never contended* drivers (1 = most incidents). Group driver-level means are 18.1% and 6.9%.
- **Against the groups, pooled:** 17.5% for *Historically bad* (difference -8.9 points, raw p = 0.013, Holm p = 0.120) and 7.1% for *Long career, never contended* (difference +1.5 points, raw p = 0.583, Holm p = 1.000). The pooling caveat applies here too.
- A higher rate is a starting point for spotting an accident-prone driver, not proof of fault: status codes do not record blame, and only incidents that ended the race are counted.

### Summary

- Stroll beats his teammate in 37.5% of races (95% CI 30.9% to 44.5%), which is significantly different from an equal teammate after Holm adjustment.
- The driver-level average is 24.9% for *Historically bad* and 40.9% for *Long career, never contended*. Stroll's record sits at the 90th percentile of a simulated driver from the first group (p = 0.225) and at the 27th percentile of the second (p = 0.536). Neither is statistically significant, so the data cannot place him firmly inside or outside either group, but his record looks more like the second group than the first.
- His DNF rate is 21.1% against 15.9% for his teammates, and his incident rate 8.6% against 3.8%; neither difference is significant after Holm adjustment.
- Statistical significance alone does not establish "historically bad", and none of this is an all-time ranking.

## Assumptions and limitations

- **Retirements as performance.** The primary H2H counts retirements and failures to qualify as losses. Some retirements are mechanical and not the driver's fault. The both-finished sensitivity result and the incident / mechanical split show how much this choice matters.
- **Accident-proneness.** The incident rate measures how often a driver's race ends in a crash, spin or collision. Status codes do not record blame, so a higher rate flags a possible pattern and does not prove fault. Single-car incidents are the clearer sign of driver error. Only incidents that ended the race are counted.
- **Dependence.** Races within a season and against the same teammate are not independent, and p changes with the teammate and the car (section 2 of the results). Binomial intervals for a single driver are therefore somewhat too narrow.
- **Paired comparisons.** Stroll and his teammates are compared with a two-proportion test, which treats the two samples as independent although they come from the same races.
- **Comparability.** Teams, teammates and regulations differ across 1990 to present. Teammate-relative measures reduce this problem and do not remove it. Being paired with a very strong teammate lowers a driver's rate.
- **Selection.** The rules and their cutoffs (bottom 15%, three full seasons) were chosen by the analyst, and the final five drivers per group were picked by hand from the qualifying lists. Other reasonable choices would give different groups and could change the comparison.
- **Small groups.** Each benchmark distribution is fitted to five drivers. Several of the Historically bad drivers have 21 to 61 races, so their observed rates are noisy and the fitted spread is wider than the true spread of ability. This makes the driver-level comparison conservative.
- **Pooling and multiplicity.** Pooled rates give long careers more weight and treat all races as independent. All pre-specified tests are Holm-adjusted.
- **Unfinished season.** The data stops three races before the end of 2026. Results will move slightly when the season is complete.
- **Interpretation.** Statistical significance does not by itself establish "historically bad" and does not justify an all-time ranking.
