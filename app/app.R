# F1 driver comparison: compare any drivers on any statistic, overall, by season, by teammate and by circuit.
# Run from the project folder:  shiny::runApp("app")
library(shiny)
library(bslib)
library(ggplot2)
source("prep.R")

# Design tokens: the Pitwall design language (DESIGN_LANGUAGE.md in the simwall repo); CSS copies live in styles.css.
# Dark, sharp, hairline borders; red accent. Purple, green, yellow and red carry fixed meanings, so drivers
# never wear them: each driver keeps one colour, in selection order.
C <- list(
  bg = "#0a0a0a", 
  bg2 = "#111111", 
  bg3 = "#181818", 
  border = "#2a2a2a", 
  border2 = "#333333",
  text = "#e8e8e8", 
  text2 = "#999999", 
  text3 = "#555555", 
  red = "#cc2200"
)
series <- c(
  "#338ced", 
  "#e76624", 
  "#00a888"
)  # blue, orange, aqua: pass every colour-blindness check on bg2
# ponytail: drivers past the third get generated hues (not colour-blind checked); the first three keep theirs
pal_for <- function(n) if (n <= 3) series[seq_len(n)] else c(series, scales::hue_pal(l = 60)(n - 3))

theme_set(theme_minimal(base_size = 13) +
            theme(text = element_text(colour = C$text2), axis.text = element_text(colour = C$text2),
                  plot.background = element_rect(fill = C$bg2, colour = NA), panel.background = element_blank(),
                  plot.caption = element_text(colour = C$text3, size = 10),
                  panel.grid.major = element_line(colour = C$border, linewidth = 0.4), panel.grid.minor = element_blank(),
                  strip.text = element_text(face = "bold", size = 12, hjust = 0, colour = C$text),
                  legend.text = element_text(colour = C$text2), legend.title = element_text(colour = C$text3),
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
more        <- function(summary, ...) tags$details(class = "more", tags$summary(summary), ...)
# Dropdowns open at the top level of the page, so no panel or slider can cover or clip them
pick_opts   <- function(placeholder) list(plugins = list("remove_button"), placeholder = placeholder, dropdownParent = "body")

ui <- page_navbar(
  title = tags$span(class = "brand", tags$span(class = "brand-mark"), "F1 driver comparison"),
  window_title = "F1 driver comparison",
  id = "nav",
  fillable = "Choose drivers",  # the chooser fits the window; result pages scroll like a document
  theme = bs_theme(version = 5, bg = C$bg, fg = C$text, primary = C$red, secondary = C$text2,
                   base_font = font_google("Barlow", local = FALSE, wght = c(300, 400, 500)),
                   heading_font = font_google("Barlow Condensed", local = FALSE, wght = c(300, 400, 500, 600, 700)),
                   code_font = font_google("IBM Plex Mono", local = FALSE, wght = c(300, 400, 500, 600)),
                   "border-color" = C$border, "enable-rounded" = FALSE, "font-size-base" = "0.8125rem"),
  navbar_options = navbar_options(bg = C$bg2, theme = "dark", underline = FALSE),
  header = tagList(
    tags$head(includeCSS("styles.css")),  # styles.css sits beside app.R, read in when the app starts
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

  nav_panel("Circuits",
    card(
      # One comparison at a time; the circuit switch applies to both
      card_header(class = "header-with-control", "By circuit",
        div(class = "header-switches",
          segmented("circ_view", NULL, c("Beating their teammate" = "h2h", "Finishing positions" = "pos")),
          segmented("circ_set", NULL, c("Raced by all" = "shared", "All circuits" = "all")))),
      conditionalPanel("input.circ_view == 'h2h'",
        helpText("How many times each driver finished ahead of his teammate at each circuit."),
        plotOutput("circ_h2h_plot", height = "auto"),
        more("Show the numbers", tableOutput("circ_h2h_table"))),
      conditionalPanel("input.circ_view == 'pos'",
        helpText("The drivers against each other, not their teammates: official finishing positions at each circuit. ",
                 "They need not have raced each other."),
        plotOutput("circ_pos_plot", height = "auto"),
        more("Show the numbers", tableOutput("circ_pos_table"))))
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
      geom_vline(data = even_line(), aes(xintercept = 0.5), linetype = "dashed", colour = C$text3) +
      geom_pointrange(aes(xmin = lo, xmax = hi), linewidth = 0.9, size = 0.7) +
      scale_colour_manual(values = sel_cols(), guide = "none") +
      geom_text(aes(x = hi, label = sprintf("%d/%d", x, n)), hjust = -0.2, size = 3.6, colour = C$text2) +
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
  }, na = "\u2014")

  # Seasons 
  output$season_plot <- renderPlot({
    d <- stat_obs() %>%
      group_by(driverId, driver, stat, year) %>%
      summarise_rate(conf) %>%
      left_join(select(driver_list, driverId, first), by = "driverId") %>%
      mutate(career_year = year - first + 1, panel = panel_of(stat))
    validate(need(nrow(d) > 0, "No races count for the selected drivers, statistics and seasons."))
    ggplot(d, aes(.data[[input$season_x]], rate, colour = driver)) +
      geom_hline(data = even_line(), aes(yintercept = 0.5), linetype = "dashed", colour = C$text3) +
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
  }, na = "\u2014")

  # Circuits
  # Keep circuits where every driver in d has a row; order circuits by races (column n), most first
  keep_shared <- function(d) {
    k <- n_distinct(d$driverId)
    d %>% group_by(circuit) %>% filter(n_distinct(driverId) == k) %>% ungroup()
  }
  by_races <- function(d) {
    ord <- d %>% group_by(circuit) %>% summarise(n = sum(n)) %>% arrange(desc(n), circuit) %>% pull(circuit)
    mutate(d, circuit = factor(circuit, ord))
  }
  circ_wide <- function(d) d %>%  # circuits down, drivers across, one text cell each
    select(circuit, driver, cell) %>%
    pivot_wider(names_from = driver, values_from = cell) %>%
    arrange(circuit) %>%
    mutate(circuit = as.character(circuit)) %>%
    select(Circuit = circuit, any_of(names(sel_cols())))
  circ_height <- function(r) function() {
    k <- tryCatch(nlevels(r()$circuit), error = function(e) 0)  # 0 while a message is shown instead
    if (k == 0) 1 else 160 + k * max(26, 10 * length(input$drivers))
  }
  dodge <- position_dodge(width = 0.6, orientation = "y")
  plural <- function(n, word) sprintf("%d %s%s", n, word, ifelse(n == 1, "", "s"))

  # 1. Beating the teammate: head-to-head wins per circuit (independent of the statistics picked)
  circ_h2h <- reactive({
    d <- sel_obs() %>%
      filter(stat == "h2h") %>%
      inner_join(race_circuit, by = "raceId") %>%
      group_by(circuit, driverId, driver) %>%
      summarise_rate(conf)
    if (input$circ_set == "shared") d <- keep_shared(d)
    validate(need(nrow(d) > 0, if (input$circ_set == "shared")
      "No circuit where all these drivers raced against a teammate in the chosen seasons. Switch to All circuits."
      else "None of these drivers raced against a teammate in the chosen seasons."))
    by_races(d)
  })
  output$circ_h2h_plot <- renderPlot({
    d <- circ_h2h() %>% mutate(circuit = factor(circuit, rev(levels(circuit))))  # most-raced circuit at the top
    ggplot(d, aes(rate, circuit, colour = driver)) +
      geom_vline(xintercept = 0.5, linetype = "dashed", colour = C$text3) +
      geom_point(aes(size = n), position = dodge) +
      scale_colour_manual(values = sel_cols(), breaks = names(sel_cols())) +
      scale_size_area(max_size = 5, name = "Races") +
      scale_x_continuous(labels = pct, limits = c(0, 1)) +
      labs(x = "Share of races finished ahead of the teammate", y = NULL, colour = NULL,
           caption = "Dashed line = level with the teammate. Point size = races against a teammate at that circuit.")
  }, height = circ_height(circ_h2h))
  output$circ_h2h_table <- renderTable(
    circ_h2h() %>% mutate(cell = sprintf("%d of %d (%.0f%%)", x, n, 100 * rate)) %>% circ_wide(), na = "\u2014")

  # 2. Against each other: official finishing positions per circuit (Raced by all: circuits every driver started at)
  circ_pos <- reactive({
    ids <- sel()
    d <- starts %>%
      filter(driverId %in% ids, year >= input$years[1], year <= input$years[2]) %>%
      inner_join(race_circuit, by = "raceId") %>%
      group_by(circuit, driverId, driver) %>%
      summarise(n = n(), finishes = sum(!is.na(pos)),
                best = if (any(!is.na(pos))) min(pos, na.rm = TRUE) else NA_real_,
                avg  = mean(pos, na.rm = TRUE), .groups = "drop")
    if (input$circ_set == "shared") d <- keep_shared(d)
    validate(need(nrow(d) > 0, if (input$circ_set == "shared")
      "These drivers never started a race at the same circuit in the chosen seasons. Switch to All circuits."
      else "None of these drivers started a race in the chosen seasons."))
    by_races(d)
  })
  output$circ_pos_plot <- renderPlot({
    d <- circ_pos() %>% filter(finishes > 0) %>% mutate(circuit = factor(circuit, rev(levels(circuit))))
    ggplot(d, aes(avg, circuit, colour = driver)) +
      geom_point(aes(size = finishes), position = dodge) +
      scale_colour_manual(values = sel_cols(), breaks = names(sel_cols())) +
      scale_size_area(max_size = 5, name = "Finishes") +
      scale_x_continuous(limits = c(1, NA), breaks = scales::breaks_pretty()) +
      labs(x = "Average finishing position (lower is better)", y = NULL, colour = NULL,
           caption = "Average over classified finishes. Point size = classified finishes; retirements are counted in the table.")
  }, height = circ_height(circ_pos))
  output$circ_pos_table <- renderTable(
    circ_pos() %>%
      mutate(cell = ifelse(finishes == 0, sprintf("no finish (%s)", plural(n, "start")),
                           sprintf("avg %.1f, best P%d (%s, %d DNF)", avg, as.integer(best), plural(n, "start"), n - finishes))) %>%
      circ_wide(), na = "\u2014")
  # The tables sit in closed fold-aways, which Shiny cannot see opening: render them even while hidden.
  # (outputOptions only works after the output is defined, so this comes last.)
  outputOptions(output, "circ_h2h_table", suspendWhenHidden = FALSE)
  outputOptions(output, "circ_pos_table", suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
