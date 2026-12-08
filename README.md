# F1 Driver Comparison

A Shiny app for comparing Formula 1 drivers against each other. Pick any number of drivers, any of 12 statistics and any range of seasons from 1950 to the end of 2026. The app shows each driver's rate with a confidence interval, tests whether the drivers differ, and runs a simulation that benchmarks each driver against a probability or a group of drivers you choose.

## Running it

```r
install.packages("shiny")   # once; also installs bslib
shiny::runApp()              # from the project folder
```

The app also needs readr, dplyr, tidyr and ggplot2 (all part of the tidyverse). It was built with R 4.6.1, shiny 1.15.0, bslib 0.12.0, readr 2.2.0, dplyr 1.2.1, tidyr 1.3.2 and ggplot2 4.0.3.

## Using the app

The sidebar applies to every tab:

- **Drivers:** type to search, and add as many as you like.
- **Statistic:** one of the 12 below.
- **Seasons:** the range of years to count.
- **Confidence level:** used for every interval (90%, 95% or 99%).

| Tab | What it shows |
| --- | --- |
| Compare | Each driver's rate with its exact (Clopper-Pearson) interval; a table of all 12 statistics side by side, plus mean finishing gap to the teammate; a chi-square test of whether all drivers share one rate, and Holm-adjusted pairwise tests. |
| Seasons | Any statistics you pick (its own picker; one panel each) season by season, by calendar year or by year of career (to compare careers from different eras). |
| Teammates | The chosen statistic split by team and teammate. |
| Simulation | Benchmarks every selected driver (see below). Settings are applied when you press **Run simulation**. |

Every rate is shown with its count (for example 78/208), so small samples are visible.

## Statistics

Each statistic is a yes/no outcome per race. The rate is the share of "yes" outcomes.

| Statistic | Counts as "yes" | Out of |
| --- | --- | --- |
| Beat teammate (race) | Classified ahead of the teammate | Every comparison with a teammate |
| Beat teammate (both cars finished) | Classified ahead of the teammate | Comparisons where both cars finished |
| Out-qualified teammate (grid) | Started ahead of the teammate | Every comparison with a teammate |
| Race win rate | Won | Valid entries |
| Podium rate | Finished in the top 3 | Valid entries |
| Started from P1 | Started from the first grid slot | Valid entries |
| Finish rate | Finished | Valid entries |
| DNF rate | Did not finish | Valid entries |
| Mechanical / other DNF rate | DNF that was not an incident | Valid entries |
| Incident rate | Retired after a crash, spin or collision | Valid entries |
| Single-car incident rate | Retired after an accident or spin | Valid entries |
| Multi-car incident rate | Retired after a collision | Valid entries |

## Definitions

The same definitions are applied to every driver.

| Term | Definition |
| --- | --- |
| Non-start | Did not start (`DNS`) or did not practise (`DNP`). Excluded entirely. |
| Valid entry | Every other entry, including non-qualifiers. |
| Finished | Classified with no retirement reason, or running at the end but too far behind to be classified. |
| DNF | Every other valid entry: retirements (even if the driver was still classified), `DNQ`, `DNPQ`, `DSQ` and `EX`. Failing to qualify or being disqualified counts as a performance failure. |
| Single-car incident | A race retirement given as Accident, Accident damage, Spun off, Spin or Fatal accident. |
| Multi-car incident | A race retirement given as Collision, Collision damage or Fatal collision. |
| Teammates | Drivers entered by the same team (the *entrant*) in the same chassis in the same race. A privateer in a customer car is never compared with the works team, and a team running different makes of car is split by chassis. |
| Head-to-head | One comparison per teammate per race; in a three-car team, each driver has two comparisons in that race. The winner is the driver ranked higher in the classification order, which ranks retirements by laps completed and non-qualifiers last, so a retirement counts as a loss. |
| Grid head-to-head | The driver who started higher. No grid slot (pit-lane start, non-qualifier) ranks last; if neither driver had a slot, neither started ahead. |

Two kinds of entry are left out of head-to-heads:

- **Shared cars.** Two drivers credited with one car, which happened in the 1950s, are not compared.
- **Unknown team.** 51 entries from the 1950s, mostly at the Indianapolis 500, belong to a driver listed with several teams in the same car, so his team in that race is unknown. They still count for the other statistics.

## Tests and simulation

**Compare tab.** A chi-square test asks whether all selected drivers share one rate. With three or more drivers, pairwise two-proportion tests follow, with Holm-adjusted p-values.

**Simulation tab.** Each selected driver is tested on the chosen statistic and seasons, with B repetitions (default 10,000) and a seed you set, so results can be reproduced.

- **Benchmark against a fixed probability.** Each repetition replays the driver's career, with the same number of races, as Binomial(n, p0). 0.5 is an equal teammate on head-to-head statistics. An exact binomial test is reported alongside.
- **Benchmark against a group of drivers.** You pick the drivers and a minimum number of races per driver.
  - A Beta distribution is fitted to their rates by the method of moments.
  - Each repetition draws a p from it, then simulates a career as long as the tested driver's (Beta-Binomial).
  - Every group driver counts once, however long his career.
  - A tested driver who is also in the group is left out of his own benchmark.
- **Benchmark output.** The middle 95% of simulated rates, the share of simulations at or below the driver's rate, a two-sided simulation p-value, and Holm-adjusted p-values across the tested drivers.
- **Interval coverage.** How often the exact and Wilson intervals contain the true rate when the driver's career is replayed at his observed rate.
- **Model check.** Whether one Binomial(n, p) is a fair model for each driver. It tests:
  - whether the rate differs by teammate (chi-square with a simulated p-value);
  - whether season rates vary more than a Binomial allows;
  - whether the longest streaks and the number of runs suggest clustering.

## Data

The data is [F1DB](https://github.com/f1db/f1db), release `v2026.23.0` (CC BY 4.0). It runs from the 1950 British Grand Prix to the end of the 2026 season. F1DB is used because it records the entrant of every car, which is needed to find real teammates; many other F1 datasets only record the chassis maker.

The five files the app reads are in [data/f1db/](data/f1db/). To update them:

1. Download `f1db-csv.zip` from the [F1DB releases](https://github.com/f1db/f1db/releases).
2. Copy these files into `data/f1db/`: `f1db-races-race-results.csv`, `f1db-seasons-entrants-drivers.csv`, `f1db-drivers.csv`, `f1db-races.csv` and `f1db-entrants.csv`.
3. Run `Rscript prep.R` (see below) and update its expected counts if the data has changed.

## Files

- [app.R](app.R): the user interface, tables, charts and simulation.
- [prep.R](prep.R): loads the data and applies the definitions above, plus the statistics helpers. Run `Rscript prep.R` from the project folder for a self-check. It checks one driver's counts against hand-verified values, checks that a 1950s works driver is never paired with a privateer in the same chassis, and checks the Beta fit.

## Limitations

- **Retirements as performance.** The main head-to-head counts every retirement as a loss, including mechanical ones that were not the driver's fault. "Beat teammate (both cars finished)" and the mechanical / incident split show how much this matters.
- **Blame.** Incident rates show how often a race ended in a crash, spin or collision. Retirement reasons do not record who was at fault, and only incidents that ended the race are counted. Single-car incidents are the clearer sign of driver error.
- **Dependence.** A driver's rate changes with the car and the teammate, and races are not independent; the Model check tab shows this for most long careers. Binomial intervals and p-values are therefore somewhat too confident. This is stronger for drivers from three-car teams, whose comparisons within one race are linked.
- **Comparisons between drivers.** The Compare tab's tests treat every race as independent. Two drivers who were teammates share races, so their test is approximate.
- **Eras.** Cars, teams, reliability and regulations differ across eras. Teammate-relative statistics reduce this problem but do not remove it, and a very strong teammate lowers a driver's head-to-head rate.
- **Benchmark groups.** A group's fitted Beta reflects the drivers picked. Drivers with few races have noisy rates, which widens the benchmark; the minimum-races setting limits this.
- **Recording.** Retirement reasons and early grid positions are recorded as in F1DB. Other sources sometimes give a different reason for the same retirement.
- **Interpretation.** A significant difference says the rates differ, not why, and none of this is an all-time ranking.
