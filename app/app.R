# F1 driver comparison: compare any drivers on any statistic, with a customizable simulation.
# Run from the project folder:  shiny::runApp("app")
library(shiny)
library(bslib)
library(ggplot2)
source("prep.R")

# Design tokens (also in www/styles.css): paper-grey page, white panels, asphalt ink, timing-screen
# purple ("fastest") for actions and the observed mark; drivers keep one colour each, in selection order.
ink <- "#15171c"; ink2 <- "#5d6470"; hair <- "#e2e4e8"; accent <- "#6b2ff2"
series <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
# ponytail: past 8 drivers fall back to ggplot's hue palette, which is not checked for colour blindness
pal_for <- function(n) if (n <= length(series)) series[seq_len(n)] else scales::hue_pal()(n)

theme_set(theme_minimal(base_size = 14) +
            theme(text = element_text(colour = ink), axis.text = element_text(colour = ink2),
                  plot.caption = element_text(colour = ink2, size = 11),
                  panel.grid.major = element_line(colour = hair, linewidth = 0.4), panel.grid.minor = element_blank(),
                  strip.text = element_text(face = "bold", size = 13, hjust = 0, colour = ink),
                  legend.position = "bottom", plot.title.position = "plot"))
pct     <- scales::label_percent(accuracy = 0.1)
fmt_pct <- function(x) ifelse(is.na(x), NA, sprintf("%.1f%%", 100 * x))
fmt_p   <- function(p) ifelse(is.na(p), NA, ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))
fmt_yrs <- function(y) if (min(y) == max(y)) as.character(min(y)) else paste0(min(y), "-", max(y))

driver_choices <- setNames(driver_list$driverId,
                           sprintf("%s (%d-%d)", driver_list$driver, driver_list$first, driver_list$last))
stat_choices <- lapply(split(stat_defs, factor(stat_defs$category, unique(stat_defs$category))),
                       function(d) setNames(d$stat, d$label))
teammate_stats <- c("h2h", "sens", "grid")
yr <- range(obs$year)

segmented   <- function(...) div(class = "segmented", radioButtons(..., inline = TRUE))
choice_list <- function(...) div(class = "choice-list", radioButtons(...))
more        <- function(summary, ...) tags$details(class = "more", tags$summary(summary), ...)
# Dropdowns open at the top level of the page, so no panel or slider can cover or clip them
pick_opts   <- function(placeholder) list(plugins = list("remove_button"), placeholder = placeholder, dropdownParent = "body")

ui <- page_navbar(
  title = tags$span(class = "brand", tags$span(class = "brand-flag"), "F1 driver comparison"),
  window_title = "F1 driver comparison",
  id = "nav",
  fillable = "Choose drivers",  # the chooser fits the window; result pages scroll like a document
  theme = bs_theme(version = 5, bg = "#ffffff", fg = ink, primary = accent, secondary = ink2,
                   base_font = font_google("Barlow", local = FALSE, wght = c(400, 500, 600)),
                   heading_font = font_google("Barlow Condensed", local = FALSE, wght = c(600, 700)),
                   "border-color" = hair),
  navbar_options = navbar_options(bg = "#ffffff", theme = "light", underline = FALSE),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
    # What the result pages are showing, with a way back to change it
    conditionalPanel("input.nav !== 'Choose drivers'", class = "context-bar",
      uiOutput("context", class = "context"),
      actionButton("edit", "Edit selection", class = "btn-quiet"))),

  nav_panel("Choose drivers",
    div(class = "page-title",
      h1("Who do you want to compare?"),
      p("Tick drivers, choose what to measure, then compare.")),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(8, 4)),
      card(
        card_body(fill = FALSE, class = "filters",
          sliderInput("years", "Seasons", yr[1], yr[2], value = yr, step = 1, sep = "", width = "100%"),
          helpText("Only drivers who raced in these seasons are listed, and only these seasons are counted."),
          # One filter bar, below the slider so its dropdowns open over the list; the placeholders name each dropdown
          div(class = "filter-bar",
            segmented("show", NULL, c("All" = "all", "Race winners" = "winners", "Champions" = "champions")),
            selectizeInput("team", NULL, sort(unique(driver_teams$team)), multiple = TRUE,
                           options = pick_opts("Any team")),
            selectizeInput("nat", NULL, sort(unique(na.omit(driver_list$nationality))), multiple = TRUE,
                           options = pick_opts("Any nationality")))),
        card_body(fill = FALSE, padding = 0,
          div(class = "list-head", textOutput("pick_title", inline = TRUE), actionLink("pick_all", "Tick all shown"))),
        card_body(uiOutput("pick_list"), padding = 0, class = "driver-list")),
      card(
        card_body(
          h2(class = "panel-title", "Your selection"),
          selectizeInput("drivers", NULL, driver_choices, multiple = TRUE, width = "100%",
                         options = pick_opts("Tick drivers in the list, or type a name")),
          actionLink("clear", "Clear all", class = "clear-link"),
          selectizeInput("stat", "What to measure", stat_choices, selected = "h2h", multiple = TRUE, width = "100%",
                         options = pick_opts("Pick one or more statistics")),
          actionButton("go", "Compare drivers", class = "btn-primary btn-go w-100", disabled = TRUE),
          more("How teammates are counted",
            helpText("Teammates = drivers entered by the same team in the same chassis in the same race, so ",
                     "privateers in a customer car are not compared with the works team. Head-to-head counts one ",
                     "comparison per teammate per race (a race in a three-car team counts twice). A retirement ",
                     "counts as a loss; 'both cars finished' drops those races."))))
    )
  ),

  nav_panel("Compare",
    card(card_header(textOutput("compare_title")), plotOutput("compare_plot", height = "auto")),
    card(card_header("Every statistic", tags$small("rate (events / races)")), tableOutput("all_stats"))
  ),

  nav_panel("Seasons",
    card(
      card_header(class = "header-with-control", "Season by season",
        segmented("season_x", NULL, c("Calendar year" = "year", "Year of career" = "career_year"))),
      plotOutput("season_plot", height = "auto"),
      helpText("Year of career: 1 = debut season, so careers from different eras line up."))
  ),

  nav_panel("Teammates",
    card(card_header(textOutput("teammate_title")), tableOutput("teammates"))
  ),

  nav_panel("Simulation",
    layout_sidebar(
      sidebar = sidebar(
        title = "Settings", width = 330, bg = "#ffffff",
        helpText("Tests every driver selected on the Choose drivers page, on each statistic and the seasons chosen there."),
        choice_list("bench", "Compare each driver with",
                    c("His teammates (Beta-Binomial)" = "teammates",
                      "A fixed probability (Binomial)" = "fixed")),
        conditionalPanel("input.bench == 'fixed'",
          numericInput("p0", "Probability p0", 0.5, min = 0, max = 1, step = 0.01),
          helpText("0.5 = an equal teammate on head-to-head statistics.")),
        conditionalPanel("input.bench == 'teammates'",
          choice_list("mates", "Teammates to include", c("All teammates" = "all", "Only teammates with at least" = "min")),
          conditionalPanel("input.mates == 'min'",
            numericInput("min_n", NULL, 20, min = 1, step = 1), helpText("races in the chosen seasons.")),
          helpText("Each driver is measured against his teammates in the chosen seasons. Every run ",
                   "picks a rate from the teammates' spread and simulates a career as long as the longest selected one.")),
        layout_columns(col_widths = c(6, 6), gap = ".75rem",
          numericInput("B", "Repetitions (B)", 10000, min = 1000, max = 50000, step = 1000),
          numericInput("seed", "Seed", 2026)),
        actionButton("run", "Run simulation", class = "btn-primary btn-go w-100")
      ),
      navset_card_pill(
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
  nav_item(tags$a(class = "credit", "Data: F1DB (CC BY 4.0)", href = "https://github.com/f1db/f1db", target = "_blank"))
)

server <- function(input, output, session) {
  conf     <- 0.95  # every interval is 95%
  sel      <- reactive({
    validate(need(length(input$drivers) > 0, "Pick at least one driver."))
    input$drivers
  })
  in_years <- reactive(filter(obs, year >= input$years[1], year <= input$years[2]))
  sel_obs  <- reactive({ ids <- sel(); filter(in_years(), driverId %in% ids) })  # sel() outside dplyr keeps validate() messages clean
  stats    <- reactive({
    validate(need(length(input$stat) > 0, "Pick at least one statistic."))
    input$stat
  })
  stat_obs <- reactive({ s <- stats(); filter(sel_obs(), stat %in% s) })
  panel_of <- function(s) factor(stat_label[s], stat_label[stats()])  # facet label, in the order picked
  # 50% reference line (equal teammates) for the head-to-head panels among the chosen statistics
  even_line <- function() tibble(panel = panel_of(intersect(stats(), teammate_stats)))
  # One colour per driver, by display name and in selection order: the same in every chart and in the context bar
  driver_cols <- function(ids) setNames(pal_for(length(ids)), driver_list$driver[match(ids, driver_list$driverId)])
  sel_cols    <- reactive(driver_cols(sel()))

  output$context <- renderUI({
    ids <- input$drivers
    if (!length(ids)) return(span(class = "ctx-empty", "No drivers selected yet."))
    cols <- driver_cols(ids)
    tagList(
      lapply(seq_along(cols), function(i) span(class = "chip", style = paste0("--c:", cols[[i]]), names(cols)[i])),
      span(class = "ctx-meta", sprintf("%d-%d", input$years[1], input$years[2])),
      span(class = "ctx-meta", if (length(input$stat)) paste(stat_label[input$stat], collapse = ", ")
                               else "No statistic chosen"))
  })
  observeEvent(input$edit, nav_select("nav", "Choose drivers"))

  # Choose drivers 
  # The "drivers" box holds the selection; the checklist mirrors it for the drivers currently listed.
  shown <- reactive({
    d <- filter(driver_list, first <= input$years[2], last >= input$years[1])
    if (length(input$team))         d <- filter(d, driverId %in% driver_teams$driverId[driver_teams$team %in% input$team])
    if (length(input$nat))          d <- filter(d, nationality %in% input$nat)
    if (input$show == "winners")    d <- filter(d, wins > 0)
    if (input$show == "champions")  d <- filter(d, titles > 0)
    d  # alphabetical (driver_list is sorted by name)
  })
  output$pick_title <- renderText(sprintf("%d listed, %d selected", nrow(shown()), length(input$drivers)))
  output$pick_list <- renderUI({
    d <- shown()
    if (nrow(d) == 0) return(div(class = "p-3", helpText("No drivers match these filters. Clear a filter or widen the seasons.")))
    years <- ifelse(d$first == d$last, d$first, sprintf("%d-%d", d$first, d$last))
    wins   <- ifelse(d$wins > 0, sprintf("%d win%s", d$wins, ifelse(d$wins == 1, "", "s")), "")
    titles <- ifelse(d$titles > 0, sprintf("%d× champion", d$titles), "")
    # One grid row per driver: name over years + wins + championships (blank when none) | nationality
    checkboxGroupInput("pick", NULL, width = "100%",
      choiceNames = unname(Map(function(n, y, nat, w, t) tagList(
        tags$span(class = "who", tags$span(class = "dn", n),
                  tags$span(class = "dy", tags$span(y), tags$span(class = "wins", w), tags$span(class = "titles", t))),
        tags$span(class = "nat", nat)),
        d$driver, years, d$nationality, wins, titles)),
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
  # The button says what it will do, and waits until there is something to compare
  observeEvent(input$drivers, {
    n <- length(input$drivers)
    updateActionButton(session, "go", disabled = n == 0,
                       label = if (n == 0) "Compare drivers" else sprintf("Compare %d driver%s", n, if (n == 1) "" else "s"))
  }, ignoreNULL = FALSE)

  # One row per (chosen statistic, selected driver), in the order picked
  stat_summary <- reactive({
    s <- stat_obs() %>% group_by(stat, driverId, driver) %>% summarise_rate(conf) %>%
      arrange(match(stat, stats()), match(driverId, sel()))
    validate(need(nrow(s) > 0, "No races count for the selected drivers, statistics and seasons."))
    s
  })
  dropped <- reactive({
    gone <- setdiff(sel(), stat_summary()$driverId)
    if (length(gone)) paste("No races count for:", paste(driver_list$driver[match(gone, driver_list$driverId)],
                                                       collapse = ", "))
  })
  n_panel_rows <- function() ceiling(max(1, length(input$stat)) / 2)  # two panels per row

  # Compare 
  output$compare_title <- renderText(sprintf("%s, %d-%d",
    if (length(input$stat) == 1) stat_label[[input$stat]] else "Selected statistics", input$years[1], input$years[2]))

  output$compare_plot <- renderPlot({
    s <- stat_summary() %>%
      mutate(panel = panel_of(stat), driver = factor(driver, rev(unique(driver))))  # same driver order in every panel
    ggplot(s, aes(rate, driver, colour = driver)) +
      geom_vline(data = even_line(), aes(xintercept = 0.5), linetype = "dashed", colour = "#b5bac3") +
      geom_pointrange(aes(xmin = lo, xmax = hi), linewidth = 0.9, size = 0.7) +
      scale_colour_manual(values = sel_cols(), guide = "none") +
      geom_text(aes(x = hi, label = sprintf("%d/%d", x, n)), hjust = -0.2, size = 4, colour = ink2) +
      facet_wrap(~panel, ncol = min(2, length(stats())), scales = "free_x") +
      scale_x_continuous(labels = pct, expand = expansion(mult = c(0.02, 0.25))) +
      labs(x = NULL, y = NULL,
           caption = paste(c(sprintf("Point = rate, bar = exact %g%% CI", 100 * conf), dropped()), collapse = ". "))
  }, height = function() 100 + n_panel_rows() * (60 + 45 * length(input$drivers)))

  output$all_stats <- renderTable({
    d <- sel_obs() %>% group_by(driverId, driver, stat) %>% summarise_rate()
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
    seasons <- sel_obs() %>% group_by(driver) %>%
      summarise(cell = fmt_yrs(year)) %>% mutate(Statistic = "Seasons")
    bind_rows(seasons, arrange(rates, Statistic) %>% mutate(Statistic = as.character(Statistic)), gaps) %>%
      pivot_wider(names_from = driver, values_from = cell) %>%
      select(Statistic, any_of(cols))
  }, na = "-")

  # Seasons 
  output$season_plot <- renderPlot({
    d <- stat_obs() %>%
      group_by(driverId, driver, stat, year) %>%
      summarise_rate(conf) %>%
      left_join(select(driver_list, driverId, first), by = "driverId") %>%
      mutate(career_year = year - first + 1, panel = panel_of(stat))
    validate(need(nrow(d) > 0, "No races count for the selected drivers, statistics and seasons."))
    ggplot(d, aes(.data[[input$season_x]], rate, colour = driver)) +
      geom_hline(data = even_line(), aes(yintercept = 0.5), linetype = "dashed", colour = "#b5bac3") +
      geom_line(linewidth = 0.8) +
      geom_point(aes(size = n)) +
      facet_wrap(~panel, ncol = min(2, length(stats())), scales = "free_y") +
      scale_size_area(max_size = 5, name = "Races") +
      scale_colour_manual(values = sel_cols(), breaks = names(sel_cols())) +
      scale_y_continuous(labels = pct, limits = c(0, NA)) +
      labs(x = NULL, y = NULL, colour = NULL,
           caption = "Point size = races counted that season. One season is ~20 races, so season rates are noisy.")
  }, height = function() 160 + 380 * n_panel_rows())

  # Teammates 
  output$teammate_title <- renderText(paste("Results by teammate",
    if (!all(input$stat %in% teammate_stats)) "(statistics other than head-to-head: races with exactly one teammate)"))
  output$teammates <- renderTable({
    d <- stat_obs() %>% filter(!is.na(tm_driver))
    validate(need(nrow(d) > 0, "No races with a teammate for the selected drivers and seasons."))
    d %>%
      group_by(driverId, stat, Driver = driver, Team = entrant, Teammate = tm_driver) %>%
      summarise(Seasons = fmt_yrs(year), first = min(year), x = sum(value), n = n(), .groups = "drop") %>%
      mutate(Statistic = stat_label[stat], `Events / races` = sprintf("%d/%d", x, n), Rate = fmt_pct(x / n),
             CI = sprintf("%s to %s", fmt_pct(exact_ci(x, n, conf)$lo), fmt_pct(exact_ci(x, n, conf)$hi))) %>%
      arrange(match(driverId, sel()), first, Teammate, match(stat, stats())) %>%
      select(Driver, Team, Teammate, Seasons, Statistic, `Events / races`, Rate, CI)
  })

  # Simulation 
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
      min_n <- if (input$mates == "min") input$min_n else 1
      validate(need(!is.na(min_n) && min_n >= 1, "Enter a minimum number of races of 1 or more."))
      ids <- sel(); st <- stats()
      mates <- pairs %>%  # every teammate of each tested driver in the chosen seasons
        filter(paired, driverId %in% ids, year >= input$years[1], year <= input$years[2]) %>%
        distinct(driverId, tm_driverId)
      mate_rates <- in_years() %>%
        filter(stat %in% st, driverId %in% mates$tm_driverId) %>%
        group_by(stat, driverId, driver) %>% summarise_rate() %>%
        filter(n >= min_n)
    }

    out <- withProgress(message = "Simulating", value = 0, lapply(seq_len(nrow(targets)), function(i) {
      t <- targets[i, ]
      label <- stat_label[[t$stat]]
      if (input$bench == "fixed") {
        p0 <- input$p0; fit <- NULL; bench_mean <- p0
      } else {
        g <- filter(mate_rates, stat == t$stat, driverId %in% mates$tm_driverId[mates$driverId == t$driverId])
        if (nrow(g) < 2) return(list(skip = sprintf("%s (%s): fewer than 2 teammates%s", t$driver, label,
                                                    if (min_n > 1) sprintf(" with %d+ races", min_n) else "")))
        fit <- beta_fit(g$x, g$n)
        p0 <- NULL; bench_mean <- fit[["mean"]]
      }
      N       <- max(targets$n[targets$stat == t$stat])  # longest selected career on this statistic
      sims    <- simulate_counts(N, B, p0, fit) / N       # simulated rates
      cover_x <- rbinom(B, t$n, t$rate)
      covers  <- function(ci) mean(ci$lo <= t$rate & t$rate <= ci$hi)
      check   <- if (t$rate > 0 && t$rate < 1) model_check(filter(seqs, driverId == t$driverId, stat == t$stat), B)
      incProgress(1 / nrow(targets), detail = paste(t$driver, "-", label))

      list(
        group = if (is.null(p0)) mutate(g, Tested = t$driver, label = label),
        bench = tibble(
          Driver = t$driver, Statistic = label, `Observed` = sprintf("%d/%d (%s)", t$x, t$n, fmt_pct(t$rate)),
          `Benchmark mean` = fmt_pct(bench_mean),
          `Fitted Beta (alpha, beta)` = if (is.null(fit)) NA else sprintf("%.1f, %.1f", fit[["alpha"]], fit[["beta"]]),
          `Races simulated` = N,
          `Simulated: median (middle 95%)` = sprintf("%s (%s to %s)", fmt_pct(median(sims)),
                                                     fmt_pct(quantile(sims, 0.025)), fmt_pct(quantile(sims, 0.975))),
          `Share of simulations at or below observed` = fmt_pct(mean(sims <= t$rate)),
          p_two_sided = sim_p_two_sided(sims, t$rate),
          exact_p = if (is.null(p0)) NA else binom.test(t$x, t$n, p0)$p.value
        ),
        sims = tibble(panel = paste0(t$driver, ": ", label), rate = sims, observed = t$rate),
        coverage = tibble(Driver = t$driver, Statistic = label, Races = t$n, `Observed rate` = fmt_pct(t$rate),
                          `Exact (Clopper-Pearson)` = fmt_pct(covers(exact_ci(cover_x, t$n, conf))),
                          Wilson = fmt_pct(covers(wilson_ci(cover_x, t$n, conf)))),
        check = if (is.null(check)) tibble(Driver = t$driver, Statistic = label, check = "Skipped: observed rate is 0 or 1",
                                           small_p_means = NA, observed = NA, sim_lo = NA, sim_hi = NA, p_value = NA)
                else mutate(check, Driver = t$driver, Statistic = label, .before = 1)
      )
    }))

    pick <- function(k) bind_rows(lapply(out, `[[`, k))
    skipped <- unlist(lapply(out, `[[`, "skip"))
    validate(need(length(skipped) < length(out), paste0("Nothing to simulate. ", paste(skipped, collapse = "; "), ".")))
    list(
      settings = paste0(sprintf("%s, %d-%d, %s. B = %s, seed = %s.", paste(stat_label[stats()], collapse = "; "),
                                input$years[1], input$years[2],
                                if (input$bench == "fixed") paste("Binomial with p0 =", input$p0)
                                else paste("Beta-Binomial fitted to each driver's teammates",
                                           if (input$mates == "min") sprintf("(%d+ races)", input$min_n) else "(all)"),
                                format(B, big.mark = ","), input$seed),
                        if (length(skipped)) paste0(" Skipped: ", paste(skipped, collapse = "; "), ".")),
      bench = pick("bench") %>%
        mutate(`Two-sided p` = fmt_p(p_two_sided), `Holm p` = fmt_p(p.adjust(p_two_sided, "holm")),
               `Exact binomial p` = fmt_p(exact_p)) %>%
        select(-p_two_sided, -exact_p) %>%
        select(where(~ !all(is.na(.x)))),
      sims = pick("sims"),
      coverage = pick("coverage"),
      check = pick("check"),
      group = pick("group")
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
      geom_histogram(bins = 40, fill = "#c9ced6", colour = "white") +
      geom_vline(data = distinct(s, panel, observed), aes(xintercept = observed), colour = accent, linewidth = 1) +
      facet_wrap(~panel, scales = "free", ncol = 3) +
      scale_x_continuous(labels = pct) +
      labs(x = "Simulated rate over the longest selected career", y = "Simulations",
           caption = "Red line = observed rate")
  }, height = function() {
    n <- tryCatch(length(unique(sim()$sims$panel)), error = function(e) 0)  # 0 before a run or after an error
    if (n == 0) 1 else 160 + 220 * ceiling(n / 3)
  })
  output$sim_group <- renderTable({
    g <- sim()$group
    req(nrow(g) > 0)
    transmute(g, Driver = Tested, Statistic = label, `Teammate (benchmark)` = driver,
              `Events / races` = sprintf("%d/%d", x, n), Rate = fmt_pct(rate))
  })
  output$sim_coverage <- renderTable(sim()$coverage)
  output$sim_check <- renderTable({
    sim()$check %>%
      transmute(Driver, Statistic, Check = check, Observed = signif(observed, 3),
                `Simulated: middle 95%` = ifelse(is.na(sim_lo), NA, sprintf("%.3g to %.3g", sim_lo, sim_hi)),
                p = fmt_p(p_value), `A small p means` = small_p_means)
  }, na = "-")
}

shinyApp(ui, server)
