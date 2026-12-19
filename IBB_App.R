# Shiny front end for the Retrosheet-backed intentional-walk model.
# Run from the project directory with shiny::runApp() or RStudio's Run App.

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("Install Shiny first with install.packages('shiny').", call. = FALSE)
}

source("app_model.R", local = TRUE)

bundle_path <- file.path("data", "app_bundle.rds")
player_lookup_path <- file.path("data", "player_lookup.rds")
if (!file.exists(bundle_path) || !file.exists(player_lookup_path)) {
  stop("Hosted app data is missing. Run build_hosted_app.R from the project directory first.",
       call. = FALSE)
}
app_bundle <- readRDS(bundle_path)
app_data <- app_bundle$analysis_data
app_wp_model <- app_bundle$wp_model
app_transitions <- app_bundle$transition_values
app_players <- readRDS(player_lookup_path)
needed_ids <- unique(c(as.character(app_data$pa$batter_id),
                       as.character(app_data$pa$pitcher_id)))
if (!all(needed_ids %in% app_players$player_id)) {
  stop("Player lookup does not cover the bundled PA data. Rebuild the hosted app bundle.",
       call. = FALSE)
}
player_choices <- stats::setNames(app_players$player_id, app_players$label)

team_choices <- c(
  "Arizona Diamondbacks" = "109", "Atlanta Braves" = "144",
  "Baltimore Orioles" = "110", "Boston Red Sox" = "111",
  "Chicago White Sox" = "145", "Chicago Cubs" = "112",
  "Cincinnati Reds" = "113", "Cleveland Guardians" = "114",
  "Colorado Rockies" = "115", "Detroit Tigers" = "116",
  "Houston Astros" = "117", "Kansas City Royals" = "118",
  "Los Angeles Angels" = "108", "Los Angeles Dodgers" = "119",
  "Miami Marlins" = "146", "Milwaukee Brewers" = "158",
  "Minnesota Twins" = "142", "New York Yankees" = "147",
  "New York Mets" = "121", "Athletics" = "133",
  "Philadelphia Phillies" = "143", "Pittsburgh Pirates" = "134",
  "San Diego Padres" = "135", "Seattle Mariners" = "136",
  "San Francisco Giants" = "137", "St. Louis Cardinals" = "138",
  "Tampa Bay Rays" = "139", "Texas Rangers" = "140",
  "Toronto Blue Jays" = "141", "Washington Nationals" = "120"
)

default_player_hand <- function(pa, id, role, opposing_hand = NULL) {
  id_column <- if (role == "pitcher") "pitcher_id" else "batter_id"
  hand_column <- if (role == "pitcher") "pitcher_hand" else "batter_hand"
  x <- pa |>
    dplyr::filter(as.character(.data[[id_column]]) == id,
                  !is.na(.data[[hand_column]]))
  if (!is.null(opposing_hand) && role == "batter") {
    x <- x |>
      dplyr::filter(as.character(pitcher_hand) == opposing_hand)
  }
  values <- as.character(x[[hand_column]])
  values <- values[values %in% c("L", "R")]
  if (!length(values)) return("R")
  counts <- table(values)
  names(counts)[which.max(counts)]
}

ui <- shiny::fluidPage(
  shiny::titlePanel("Intentional walk decision tool"),
  shiny::tags$p(
    "Positive values favor an intentional walk for the fielding team. ",
    "The interval shows player outcome-rate uncertainty; it does not include ",
    "uncertainty in the win-probability table or event-transition estimates."
  ),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h4("Players"),
      shiny::selectizeInput("batter_id", "Hitter due up", choices = NULL,
                            options = list(placeholder = "Search player name...",
                                           maxOptions = 1000)),
      shiny::selectInput("batter_hand", "Hitter's batting side", choices = c("Right" = "R", "Left" = "L"), selected = "R"),
      shiny::selectizeInput("on_deck_id", "On-deck hitter", choices = NULL,
                            options = list(placeholder = "Search player name...",
                                           maxOptions = 1000)),
      shiny::selectInput("on_deck_hand", "On-deck hitter's batting side", choices = c("Right" = "R", "Left" = "L"), selected = "R"),
      shiny::selectizeInput("pitcher_id", "Pitcher", choices = NULL,
                            options = list(placeholder = "Search player name...",
                                           maxOptions = 1000)),
      shiny::selectInput("pitcher_hand", "Pitcher's throwing hand", choices = c("Right" = "R", "Left" = "L"), selected = "R"),
      shiny::hr(),
      shiny::h4("Game state"),
      shiny::dateInput("decision_date", "Decision date", value = Sys.Date()),
      shiny::selectInput("home_team", "Home team", choices = team_choices,
                         selected = "119"),
      shiny::selectInput("away_team", "Away team", choices = team_choices,
                         selected = "147"),
      shiny::selectInput("game_number", "Game of the day", choices = c("1", "2"),
                         selected = "1"),
      shiny::numericInput("inning", "Inning", value = 8, min = 1, max = 30, step = 1),
      shiny::selectInput("half", "Team batting", choices = c("Top" = "top", "Bottom" = "bottom"),
                         selected = "top"),
      shiny::selectInput("outs", "Outs", choices = c("0", "1", "2"), selected = "1"),
      shiny::checkboxGroupInput("bases", "Runners on base", choices = c(
        "First" = "1", "Second" = "2", "Third" = "4"
      )),
      shiny::numericInput("home_score", "Home score", value = 3, min = 0, step = 1),
      shiny::numericInput("away_score", "Away score", value = 4, min = 0, step = 1),
      shiny::hr(),
      shiny::numericInput("window_pa", "Recent PA/BF window", value = 350, min = 25, max = 1000, step = 25),
      shiny::numericInput("same_hand_multiplier", "Same-hand weight multiplier", value = 2, min = 1, max = 5, step = 0.25),
      shiny::actionButton("run_decision", "Estimate decision", class = "btn-primary"),
      width = 4
    ),
    shiny::mainPanel(
      shiny::h3("Decision value"),
      shiny::verbatimTextOutput("decision_summary"),
      shiny::plotOutput("decision_plot", height = "300px"),
      shiny::h4("Model notes"),
      shiny::textOutput("model_notes"),
      width = 8
    )
  )
)

server <- function(input, output, session) {
  shiny::observeEvent(TRUE, {
    for (id in c("batter_id", "on_deck_id", "pitcher_id")) {
      shiny::updateSelectizeInput(session, id, choices = player_choices,
                                  server = TRUE)
    }
  }, once = TRUE)

  shiny::observeEvent(input$pitcher_hand, {
    if (!is.null(input$batter_id)) {
      shiny::updateSelectInput(
        session, "batter_hand",
        selected = default_player_hand(app_data$pa, input$batter_id,
                                       "batter", input$pitcher_hand)
      )
    }
    if (!is.null(input$on_deck_id)) {
      shiny::updateSelectInput(
        session, "on_deck_hand",
        selected = default_player_hand(app_data$pa, input$on_deck_id,
                                       "batter", input$pitcher_hand)
      )
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$batter_id, {
    if (!is.null(input$batter_id)) {
      shiny::updateSelectInput(session, "batter_hand", selected =
        default_player_hand(app_data$pa, input$batter_id, "batter", input$pitcher_hand))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$on_deck_id, {
    if (!is.null(input$on_deck_id)) {
      shiny::updateSelectInput(session, "on_deck_hand", selected =
        default_player_hand(app_data$pa, input$on_deck_id, "batter", input$pitcher_hand))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$pitcher_id, {
    if (!is.null(input$pitcher_id)) {
      shiny::updateSelectInput(session, "pitcher_hand", selected =
        default_player_hand(app_data$pa, input$pitcher_id, "pitcher"))
    }
  }, ignoreInit = TRUE)

  decision <- shiny::eventReactive(input$run_decision, {
    shiny::validate(
      shiny::need(!is.null(input$batter_id), "Choose the hitter due up."),
      shiny::need(!is.null(input$on_deck_id), "Choose the on-deck hitter."),
      shiny::need(!is.null(input$pitcher_id), "Choose the pitcher."),
      shiny::need(input$home_team != input$away_team, "Choose two different teams."),
      shiny::need(!is.na(input$decision_date), "Enter a valid decision date.")
    )
    team_quality <- lookup_team_quality_diff(
      app_data$games, input$home_team, input$away_team,
      input$decision_date, as.integer(input$game_number)
    )$team_quality_diff[[1]]
    decision_value_player_weighted(
      app_data$pa, app_wp_model, app_transitions,
      batter_id = input$batter_id,
      on_deck_id = input$on_deck_id,
      pitcher_id = input$pitcher_id,
      batter_hand = input$batter_hand,
      on_deck_hand = input$on_deck_hand,
      pitcher_hand = input$pitcher_hand,
      date = input$decision_date,
      inning = as.integer(input$inning),
      half = input$half,
      outs = as.integer(input$outs),
      bases = sum(as.integer(input$bases)),
      home_score = as.integer(input$home_score),
      away_score = as.integer(input$away_score),
      season = as.integer(format(input$decision_date, "%Y")),
      window_pa = as.integer(input$window_pa),
      same_hand_multiplier = input$same_hand_multiplier,
      draws = 1000L,
      team_quality_diff = team_quality
    )
  })

  output$decision_summary <- shiny::renderPrint({
    x <- decision()
    cat(sprintf("Fielding-team IBB advantage: %+.2f percentage points\n",
                100 * x$ibb_advantage))
    cat(sprintf("95%% interval: [%+.2f, %+.2f] percentage points\n",
                100 * x$lower_95, 100 * x$upper_95))
    cat("Recommendation direction: ",
        if (x$ibb_advantage > 0) "intentional walk" else "pitch to hitter", "\n", sep = "")
    cat(sprintf("Hitter history: %d PA (effective weighted %.1f)\n",
                x$batter_history_pa, x$batter_effective_weighted_pa))
    cat(sprintf("Pitcher history: %d BF (effective weighted %.1f)\n",
                x$pitcher_history_bf, x$pitcher_effective_weighted_bf))
    cat("Decision uses fielding-team win probability; interval scope: ",
        x$interval_scope, "\n", sep = "")
  })

  output$decision_plot <- shiny::renderPlot({
    x <- decision()
    plot_decision(x) + ggplot2::scale_x_continuous(
      labels = function(v) paste0(sprintf("%.1f", 100 * v), "%")
    )
  })

  output$model_notes <- shiny::renderText({
    paste0(
      "PA source: Retrosheet; seasons ", min(app_data$pa_seasons), "-",
      max(app_data$pa_seasons), ". Player IDs are Retrosheet keys. Team quality ",
      "uses the latest available rolling run-differential rating. The interval ",
      "does not include uncertainty in the win-probability table, team rating, ",
      "or empirical event-transition estimates."
    )
  })
}

shiny::shinyApp(ui = ui, server = server)
