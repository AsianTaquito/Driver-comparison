# F1 driver comparison: compare any drivers on any statistic, with a customizable simulation.
# Run from the project folder:  shiny::runApp()
library(shiny)
library(bslib)
library(ggplot2)
source("prep.R")

theme_set(theme_minimal(base_size = 14) +
            theme(panel.grid.minor = element_blank(), legend.position = "bottom", plot.title.position = "plot"))
pct     <- scales::label_percent(accuracy = 0.1)
fmt_pct <- function(x) ifelse(is.na(x), NA, sprintf("%.1f%%", 100 * x))
fmt_p   <- function(p) ifelse(is.na(p), NA, ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))
fmt_yrs <- function(y) if (min(y) == max(y)) as.character(min(y)) else paste0(min(y), "-", max(y))

driver_choices <- setNames(driver_list$driverId,
                           sprintf("%s (%d-%d)", driver_list$driver, driver_list$first, driver_list$last))
ids_of <- function(refs) driver_list$driverId[match(refs, driver_list$driverRef)]
stat_choices <- lapply(split(stat_defs, factor(stat_defs$category, unique(stat_defs$category))),
                       function(d) setNames(d$stat, d$label))
teammate_stats <- c("h2h", "sens", "grid")
yr <- range(obs$year)

ui <- page_navbar(
  title = "F1 driver comparison",
  id = "nav",
  header = tags$style(HTML(
    "#pick .shiny-options-group { margin: 0; }
     #pick .checkbox { margin: 0; padding: .45rem .25rem; border-bottom: 1px solid var(--bs-border-color); }
     #pick .checkbox label { width: 100%; }")),

  nav_panel("Choose drivers",
    layout_columns(
      col_widths = c(3, 6, 3),
      card(card_header("1. Filter the list"),
        textInput("q", "Name", placeholder = "e.g. Senna"),
        textInput("team", "Team", placeholder = "e.g. Ferrari, Williams"),
        selectizeInput("nat", "Nationality", sort(unique(na.omit(driver_list$nationality))), multiple = TRUE,
                       options = list(plugins = list("remove_button"), placeholder = "Any")),
        radioButtons("show", "Show", c("All drivers" = "all", "Race winners" = "winners",
                                       "World champions" = "champions")),
        sliderInput("years", "Seasons", yr[1], yr[2], value = yr, step = 1, sep = ""),
        helpText("Lists drivers who raced in these seasons. The comparison also counts only these seasons.")
      ),
      card(card_header(textOutput("pick_title", inline = TRUE),
                       actionLink("pick_all", "Tick all shown", class = "float-end")),
           uiOutput("pick_list")),
      card(card_header("2. Compare"),
        selectizeInput("drivers", "Selected drivers", driver_choices, multiple = TRUE,
                       selected = ids_of(c("max-verstappen", "lewis-hamilton", "michael-schumacher")),
                       options = list(plugins = list("remove_button"),
                                      placeholder = "Tick drivers in the list, or type a name")),
        actionLink("clear", "Clear all"),
        selectInput("stat", "Statistic", stat_choices, selected = "h2h"),
        actionButton("go", "Compare drivers", class = "btn-primary btn-lg"),
        helpText("Teammates = drivers entered by the same team in the same chassis in the same race, so ",
                 "privateers in a customer car are not compared with the works team. Head-to-head counts one ",
                 "comparison per teammate per race (a race in a three-car team counts twice). A retirement ",
                 "counts as a loss; 'both cars finished' drops those races.")
      )
    )
  ),

  nav_panel("Compare",
    card(card_header(textOutput("compare_title")), plotOutput("compare_plot", height = "auto")),
    card(card_header("All statistics: rate (events / races)"), tableOutput("all_stats")),
    card(card_header("Do the rates differ?"),
         textOutput("equality"), tableOutput("pairwise"),
         helpText("Pairwise two-proportion tests, Holm-adjusted p-values. These treat every race as independent ",
                  "with one rate per driver; drivers who were teammates share races, so their tests are approximate."))
  ),

  nav_panel("Seasons",
    card(
      layout_columns(
        col_widths = c(8, 4),
        selectizeInput("season_stats", "Statistics to plot", stat_choices, selected = "h2h", multiple = TRUE,
                       options = list(plugins = list("remove_button"), placeholder = "Pick one or more statistics")),
        radioButtons("season_x", "X axis", c("Calendar year" = "year", "Year of career (1 = debut season)" = "career_year"))
      ),
      plotOutput("season_plot", height = "auto"))
  ),

  nav_panel("Teammates",
    card(card_header(textOutput("teammate_title")), tableOutput("teammates"))
  ),

  nav_panel("Simulation",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        helpText("Tests every driver selected on the Choose drivers page, on the statistic and seasons chosen there."),
        radioButtons("bench", "Compare each driver with",
                     c("A fixed probability (Binomial)" = "fixed",
                       "A benchmark group of drivers (Beta-Binomial)" = "group")),
        conditionalPanel("input.bench == 'fixed'",
          numericInput("p0", "Probability p0", 0.5, min = 0, max = 1, step = 0.01),
          helpText("0.5 = an equal teammate on head-to-head statistics.")),
        conditionalPanel("input.bench == 'group'",
          selectizeInput("group", "Benchmark drivers", driver_choices, multiple = TRUE,
                         options = list(plugins = list("remove_button"), placeholder = "Pick 2 or more drivers")),
          numericInput("min_n", "Minimum races for a benchmark driver", 20, min = 1, step = 1),
          helpText("A Beta distribution is fitted (method of moments) to the benchmark drivers' rates. ",
                   "Each repetition draws p from it, then simulates a career as long as the tested driver's. ",
                   "A tested driver who is also in the group is left out of his own benchmark.")),
        numericInput("B", "Repetitions (B)", 10000, min = 1000, max = 50000, step = 1000),
        numericInput("seed", "Seed", 2026),
        actionButton("run", "Run simulation", class = "btn-primary")
      ),
      navset_card_tab(
        nav_panel("Benchmark",
          textOutput("sim_settings"),
          tableOutput("sim_table"),
          plotOutput("sim_plot", height = "auto"),
          tableOutput("sim_group")),
        nav_panel("Interval coverage",
          helpText("Each repetition replays the driver's career with p = his observed rate and rebuilds the CI. ",
                   "Coverage = share of replays whose interval contains that p (nominal = 95%)."),
          tableOutput("sim_coverage")),
        nav_panel("Model check",
          helpText("Is a single Binomial(n, p) a fair model for each driver? Observed values against ",
                   "simulated independent races with his observed p. Small p-values flag a violation."),
          tableOutput("sim_check"))
      )
    )
  ),
  nav_spacer(),
  nav_item(tags$a("Data: F1DB (CC BY 4.0)", href = "https://github.com/f1db/f1db", target = "_blank"))
)

server <- function(input, output, session) {
  conf     <- 0.95  # every interval is 95%
  sel      <- reactive({
    validate(need(length(input$drivers) > 0, "Pick at least one driver."))
    input$drivers
  })
  in_years <- reactive(filter(obs, year >= input$years[1], year <= input$years[2]))
  stat_obs <- reactive(filter(in_years(), stat == input$stat, driverId %in% sel()))

  # Choose drivers -----------------------------------------------------------------------------
  # The "drivers" box holds the selection; the checklist mirrors it for the drivers currently listed.
  shown <- reactive({
    d <- filter(driver_list, first <= input$years[2], last >= input$years[1])
    if (nzchar(trimws(input$q)))    d <- filter(d, grepl(fold(trimws(input$q)), search, fixed = TRUE))
    if (nzchar(trimws(input$team))) d <- filter(d, grepl(fold(trimws(input$team)), teams, fixed = TRUE))
    if (length(input$nat))          d <- filter(d, nationality %in% input$nat)
    if (input$show == "winners")    d <- filter(d, wins > 0)
    if (input$show == "champions")  d <- filter(d, titles > 0)
    d  # alphabetical (driver_list is sorted by name)
  })
  output$pick_title <- renderText(sprintf("%d drivers listed, %d selected", nrow(shown()), length(input$drivers)))
  output$pick_list <- renderUI({
    d <- shown()
    if (nrow(d) == 0) return(helpText("No drivers match these filters."))
    years <- ifelse(d$first == d$last, d$first, sprintf("%d-%d", d$first, d$last))
    checkboxGroupInput("pick", NULL, width = "100%",
      choiceNames = unname(Map(function(n, y) tagList(tags$strong(n), " ", tags$span(class = "text-muted", y)),
                               d$driver, years)),
      choiceValues = d$driverId,
      selected = isolate(intersect(input$drivers, d$driverId)))
  })
  set_drivers <- function(ids) if (!setequal(ids, input$drivers))
    updateSelectizeInput(session, "drivers", selected = if (length(ids)) ids else character(0))
  # Ticking a box adds or removes that driver; drivers hidden by the filters stay selected
  observeEvent(input$pick, {
    vis  <- shown()$driverId
    keep <- input$drivers[!input$drivers %in% vis | input$drivers %in% input$pick]
    set_drivers(c(keep, setdiff(input$pick, keep)))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  observeEvent(input$drivers, updateCheckboxGroupInput(session, "pick",
    selected = intersect(input$drivers, shown()$driverId)), ignoreNULL = FALSE)
  observeEvent(input$pick_all, {
    if (nrow(shown()) > 20) showNotification("Narrow the list to 20 drivers or fewer first.", type = "warning")
    else set_drivers(union(input$drivers, shown()$driverId))
  })
  observeEvent(input$clear, set_drivers(character(0)))
  observeEvent(input$go, nav_select("nav", "Compare"))

  # One row per selected driver for the chosen statistic, in selection order
  stat_summary <- reactive({
    s <- stat_obs() %>% group_by(driverId, driver) %>% summarise_rate(conf) %>%
      arrange(match(driverId, sel()))
    validate(need(nrow(s) > 0, "No races count for the selected drivers, statistic and seasons."))
    s
  })
  dropped <- reactive({
    gone <- setdiff(sel(), stat_summary()$driverId)
    if (length(gone)) paste("No races count for:", paste(driver_list$driver[match(gone, driver_list$driverId)],
                                                       collapse = ", "))
  })

  # Compare ------------------------------------------------------------------------------------
  output$compare_title <- renderText(sprintf("%s, %d-%d", stat_label[[input$stat]], input$years[1], input$years[2]))

  output$compare_plot <- renderPlot({
    s <- stat_summary()
    ggplot(s, aes(rate, reorder(driver, rate))) +
      (if (input$stat %in% teammate_stats) geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey60")) +
      geom_pointrange(aes(xmin = lo, xmax = hi), colour = "#2a78d6", linewidth = 0.9, size = 0.7) +
      geom_text(aes(x = hi, label = sprintf("%d/%d", x, n)), hjust = -0.2, size = 4) +
      scale_x_continuous(labels = pct, expand = expansion(mult = c(0.02, 0.15))) +
      labs(x = NULL, y = NULL,
           caption = paste(c(sprintf("Point = rate, bar = exact %g%% CI", 100 * conf), dropped()), collapse = ". "))
  }, height = function() 140 + 45 * length(input$drivers))

  output$all_stats <- renderTable({
    d <- in_years() %>% filter(driverId %in% sel()) %>% group_by(driverId, driver, stat) %>% summarise_rate()
    validate(need(nrow(d) > 0, "No races in the selected seasons."))
    cols <- unique(d$driver[order(match(d$driverId, sel()))])
    rates <- d %>%
      transmute(driver, Statistic = factor(stat_label[stat], stat_defs$label),
                cell = sprintf("%.1f%% (%d/%d)", 100 * rate, x, n))
    gaps <- pairs %>%
      filter(driverId %in% sel(), paired, year >= input$years[1], year <= input$years[2]) %>%
      group_by(driver) %>%
      summarise(cell = sprintf("%+.2f", mean(gap))) %>%
      mutate(Statistic = "Mean gap to teammate (positions, + = behind)")
    seasons <- in_years() %>% filter(driverId %in% sel()) %>% group_by(driver) %>%
      summarise(cell = fmt_yrs(year)) %>% mutate(Statistic = "Seasons")
    bind_rows(seasons, arrange(rates, Statistic) %>% mutate(Statistic = as.character(Statistic)), gaps) %>%
      pivot_wider(names_from = driver, values_from = cell) %>%
      select(Statistic, any_of(cols))
  }, na = "-")

  rates_2plus <- reactive({
    s <- stat_summary()
    validate(need(nrow(s) >= 2, "Pick at least two drivers to test whether their rates differ."))
    s
  })
  output$equality <- renderText({
    s <- rates_2plus()
    pooled <- sum(s$x) / sum(s$n)
    if (pooled %in% c(0, 1)) return("Every driver has the same rate (all 0 or all 1); there is nothing to test.")
    t <- suppressWarnings(prop.test(s$x, s$n))
    approx <- min(pooled, 1 - pooled) * min(s$n) < 5
    sprintf("Chi-square test that all %d drivers share one rate: X² = %.2f, df = %d, p = %s.%s",
            nrow(s), t$statistic, t$parameter, fmt_p(t$p.value),
            if (approx) " Some expected counts are below 5, so this p-value is only approximate." else "")
  })
  output$pairwise <- renderTable({
    s <- rates_2plus()
    req(nrow(s) >= 3, !(sum(s$x) / sum(s$n)) %in% c(0, 1))
    pw <- suppressWarnings(pairwise.prop.test(s$x, s$n, p.adjust.method = "holm"))$p.value
    dimnames(pw) <- list(s$driver[-1], s$driver[-nrow(s)])
    pw[] <- fmt_p(pw)
    pw
  }, rownames = TRUE, na = "")

  # Seasons ------------------------------------------------------------------------------------
  # One panel per chosen statistic (its own picker, independent of the sidebar statistic)
  output$season_plot <- renderPlot({
    stats <- input$season_stats
    validate(need(length(stats) > 0, "Pick at least one statistic to plot."))
    panels <- stat_label[stats]
    d <- in_years() %>%
      filter(driverId %in% sel(), stat %in% stats) %>%
      group_by(driverId, driver, stat, year) %>%
      summarise_rate(conf) %>%
      left_join(select(driver_list, driverId, first), by = "driverId") %>%
      mutate(career_year = year - first + 1, panel = factor(stat_label[stat], panels))
    validate(need(nrow(d) > 0, "No races count for the selected drivers, statistics and seasons."))
    even <- tibble(panel = factor(stat_label[intersect(stats, teammate_stats)], panels))  # 50% = equal teammates
    ggplot(d, aes(.data[[input$season_x]], rate, colour = driver)) +
      geom_hline(data = even, aes(yintercept = 0.5), linetype = "dashed", colour = "grey60") +
      geom_line(linewidth = 0.8) +
      geom_point(aes(size = n)) +
      facet_wrap(~panel, ncol = min(2, length(stats)), scales = "free_y") +
      scale_size_area(max_size = 5, name = "Races") +
      scale_y_continuous(labels = pct, limits = c(0, NA)) +
      labs(x = NULL, y = NULL, colour = NULL,
           caption = "Point size = races counted that season. One season is ~20 races, so season rates are noisy.") +
      theme(strip.text = element_text(face = "bold", size = 13, hjust = 0))
  }, height = function() 160 + 380 * ceiling(max(1, length(input$season_stats)) / 2))

  # Teammates ----------------------------------------------------------------------------------
  output$teammate_title <- renderText(paste(stat_label[[input$stat]], "by teammate",
    if (!input$stat %in% teammate_stats) "(races where he had exactly one teammate)"))
  output$teammates <- renderTable({
    d <- stat_obs() %>% filter(!is.na(tm_driver))
    validate(need(nrow(d) > 0, "No races with a teammate for the selected drivers and seasons."))
    d %>%
      group_by(driverId, Driver = driver, Team = entrant, Teammate = tm_driver) %>%
      summarise(Seasons = fmt_yrs(year), first = min(year), x = sum(value), n = n(), .groups = "drop") %>%
      mutate(`Events / races` = sprintf("%d/%d", x, n), Rate = fmt_pct(x / n),
             CI = sprintf("%s to %s", fmt_pct(exact_ci(x, n, conf)$lo), fmt_pct(exact_ci(x, n, conf)$hi))) %>%
      arrange(match(driverId, sel()), first) %>%
      select(Driver, Team, Teammate, Seasons, `Events / races`, Rate, CI)
  })

  # Simulation ---------------------------------------------------------------------------------
  sim <- eventReactive(input$run, {
    B <- as.integer(input$B)
    validate(need(!is.na(B) && B >= 100 && B <= 50000, "Repetitions must be between 100 and 50,000."),
             need(!is.na(input$seed), "Enter a seed."))
    set.seed(input$seed)
    targets <- stat_summary()
    seqs    <- stat_obs() %>% arrange(date)

    if (input$bench == "fixed") {
      validate(need(!is.na(input$p0) && input$p0 >= 0 && input$p0 <= 1, "p0 must be between 0 and 1."))
    } else {
      group <- in_years() %>%
        filter(stat == input$stat, driverId %in% input$group) %>%
        group_by(driverId, driver) %>% summarise_rate() %>%
        filter(n >= input$min_n)
    }

    out <- withProgress(message = "Simulating", value = 0, lapply(seq_len(nrow(targets)), function(i) {
      t <- targets[i, ]
      if (input$bench == "fixed") {
        p0 <- input$p0; fit <- NULL; bench_mean <- p0
      } else {
        g <- filter(group, driverId != t$driverId)
        validate(need(nrow(g) >= 2, sprintf(
          "The benchmark group needs at least 2 drivers (other than %s) with %d+ races on this statistic.",
          t$driver, input$min_n)))
        fit <- tryCatch(beta_mom(g$rate), error = function(e) validate(need(FALSE, conditionMessage(e))))
        p0 <- NULL; bench_mean <- fit[["mean"]]
      }
      sims    <- simulate_counts(t$n, B, p0, fit)
      cover_x <- rbinom(B, t$n, t$rate)
      covers  <- function(ci) mean(ci$lo <= t$rate & t$rate <= ci$hi)
      check   <- if (t$rate > 0 && t$rate < 1) model_check(filter(seqs, driverId == t$driverId), B)
      incProgress(1 / nrow(targets), detail = t$driver)

      list(
        bench = tibble(
          Driver = t$driver, `Observed` = sprintf("%d/%d (%s)", t$x, t$n, fmt_pct(t$rate)),
          `Benchmark mean` = fmt_pct(bench_mean),
          `Fitted Beta (alpha, beta)` = if (is.null(fit)) NA else sprintf("%.1f, %.1f", fit[["alpha"]], fit[["beta"]]),
          `Simulated: median (middle 95%)` = sprintf("%s (%s to %s)", fmt_pct(median(sims) / t$n),
                                                     fmt_pct(quantile(sims, 0.025) / t$n),
                                                     fmt_pct(quantile(sims, 0.975) / t$n)),
          `Share of simulations at or below observed` = fmt_pct(mean(sims <= t$x)),
          p_two_sided = sim_p_two_sided(sims, t$x),
          exact_p = if (is.null(p0)) NA else binom.test(t$x, t$n, p0)$p.value
        ),
        sims = tibble(driver = t$driver, rate = sims / t$n, observed = t$rate),
        coverage = tibble(Driver = t$driver, Races = t$n, `Observed rate` = fmt_pct(t$rate),
                          `Exact (Clopper-Pearson)` = fmt_pct(covers(exact_ci(cover_x, t$n, conf))),
                          Wilson = fmt_pct(covers(wilson_ci(cover_x, t$n, conf)))),
        check = if (is.null(check)) tibble(Driver = t$driver, check = "Skipped: observed rate is 0 or 1",
                                           small_p_means = NA, observed = NA, sim_lo = NA, sim_hi = NA, p_value = NA)
                else mutate(check, Driver = t$driver, .before = 1)
      )
    }))

    pick <- function(k) bind_rows(lapply(out, `[[`, k))
    list(
      settings = sprintf("%s, %d-%d, %s. B = %s, seed = %s.", stat_label[[input$stat]], input$years[1],
                         input$years[2],
                         if (input$bench == "fixed") paste("Binomial with p0 =", input$p0)
                         else "Beta-Binomial benchmark group",
                         format(B, big.mark = ","), input$seed),
      bench = pick("bench") %>%
        mutate(`Two-sided p` = fmt_p(p_two_sided), `Holm p` = fmt_p(p.adjust(p_two_sided, "holm")),
               `Exact binomial p` = fmt_p(exact_p)) %>%
        select(-p_two_sided, -exact_p) %>%
        select(where(~ !all(is.na(.x)))),
      sims = pick("sims"),
      coverage = pick("coverage"),
      check = pick("check"),
      group = if (input$bench == "group") group
    )
  })

  output$sim_settings <- renderText({
    validate(need(input$run > 0, "Choose the settings and press Run simulation."))
    paste("Settings used:", sim()$settings)
  })
  output$sim_table <- renderTable(sim()$bench, na = "-")
  output$sim_plot <- renderPlot({
    s <- sim()$sims
    ggplot(s, aes(rate)) +
      geom_histogram(bins = 40, fill = "grey70", colour = "white") +
      geom_vline(data = distinct(s, driver, observed), aes(xintercept = observed), colour = "#e34948", linewidth = 1) +
      facet_wrap(~driver, scales = "free_y") +
      scale_x_continuous(labels = pct) +
      labs(x = "Simulated rate over the driver's own number of races", y = "Simulations",
           caption = "Red line = observed rate")
  }, height = function() {
    n <- tryCatch(length(unique(sim()$sims$driver)), error = function(e) 0)  # 0 before a run or after an error
    if (n == 0) 1 else 160 + 220 * ceiling(n / 3)
  })
  output$sim_group <- renderTable({
    g <- sim()$group
    req(g)
    transmute(g, `Benchmark driver` = driver, `Events / races` = sprintf("%d/%d", x, n), Rate = fmt_pct(rate))
  })
  output$sim_coverage <- renderTable(sim()$coverage)
  output$sim_check <- renderTable({
    sim()$check %>%
      transmute(Driver, Check = check, Observed = signif(observed, 3),
                `Simulated: middle 95%` = ifelse(is.na(sim_lo), NA, sprintf("%.3g to %.3g", sim_lo, sim_hi)),
                p = fmt_p(p_value), `A small p means` = small_p_means)
  }, na = "-")
}

shinyApp(ui, server)
