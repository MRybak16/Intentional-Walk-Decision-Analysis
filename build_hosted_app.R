# Prepare a self-contained deployment folder for the Shiny app.
# Run from the project directory: source("build_hosted_app.R")

source("iw_decision_model.R", local = TRUE)

message("Loading prepared Retrosheet data and win-expectancy states...")
analysis_data <- prepare_analysis_data(pa_source = "retrosheet")

# Resolve Retrosheet's generic switch-hitter marker in case an older combined
# cache is being used.
analysis_data$pa <- analysis_data$pa |>
  dplyr::mutate(
    batter_hand = factor(dplyr::case_when(
      as.character(batter_hand) == "S" & as.character(pitcher_hand) == "R" ~ "L",
      as.character(batter_hand) == "S" & as.character(pitcher_hand) == "L" ~ "R",
      TRUE ~ as.character(batter_hand)
    ), levels = c("L", "R", "S"))
  )

message("Fitting the app's cached win-probability model...")
wp_model <- fit_wp_model(analysis_data$pa, analysis_data$wp_states)
transition_values <- make_transition_values(analysis_data$pa)

# The decision calculator needs only these PA fields after the WP model and
# transition table have been built. Keep the deployed history table compact.
app_history <- analysis_data$pa |>
  dplyr::select(date, batter_id, pitcher_id, batter_hand, pitcher_hand,
                event, bases_before, outs_before)
app_analysis_data <- list(
  pa = app_history,
  games = analysis_data$games,
  pa_seasons = analysis_data$pa_seasons,
  wp_seasons = analysis_data$wp_seasons,
  pa_source = analysis_data$pa_source,
  player_id_format = analysis_data$player_id_format
)

# A fitted glm keeps its entire training frame and several million-row
# diagnostics by default. The app only needs new-data predictions, so retain
# the compact components required by predict.glm/predict.lm.
wp_model$fit <- list(coefficients = wp_model$fit$coefficients)

bundle_dir <- file.path("data")
dir.create(bundle_dir, recursive = TRUE, showWarnings = FALSE)
bundle_path <- file.path(bundle_dir, "app_bundle.rds")
saveRDS(
  list(
    analysis_data = app_analysis_data,
    wp_model = wp_model,
    transition_values = transition_values
  ),
  bundle_path,
  compress = "gzip"
)
message("Saved self-contained app data: ", bundle_path)

source_lookup <- file.path("data", "retrosheet_raw", "player_lookup.rds")
lookup_path <- file.path(bundle_dir, "player_lookup.rds")
if (!file.exists(source_lookup)) {
  stop("Missing Retrosheet player lookup cache: ", source_lookup,
       ". Run the local app once to create it, then rerun this script.",
       call. = FALSE)
}
players <- readRDS(source_lookup)
player_ids <- unique(c(as.character(analysis_data$pa$batter_id),
                       as.character(analysis_data$pa$pitcher_id)))
if (!all(player_ids %in% players$player_id)) {
  stop("The player lookup does not cover every player in the prepared data.",
       call. = FALSE)
}
saveRDS(players, lookup_path, compress = "gzip")

# Deploy only the code and compact prepared bundle, not the raw season ZIPs.
deploy_dir <- "hosted_app"
dir.create(file.path(deploy_dir, "data"), recursive = TRUE, showWarnings = FALSE)
copy_one <- function(from, to) {
  if (!file.copy(from, to, overwrite = TRUE)) {
    stop("Could not copy deployment file: ", from, call. = FALSE)
  }
}
copy_one("IBB_App.R", file.path(deploy_dir, "app.R"))
copy_one("app_model.R", file.path(deploy_dir, "app_model.R"))
copy_one(bundle_path, file.path(deploy_dir, "data", "app_bundle.rds"))
copy_one(lookup_path, file.path(deploy_dir, "data", "player_lookup.rds"))

message("Deployment folder ready: ", normalizePath(deploy_dir))
message("It contains app.R, app_model.R, and the two required data files only.")
