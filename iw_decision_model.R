# Intentional-walk decision model (MLB regular season)
#
# SportsDataverse historical win expectancy supplies the game-state baseline.
# A leakage-free rolling team run-differential rating adjusts that baseline.
# Retrosheet parsed play-by-play (default) supplies PA outcomes, players,
# and runner/out transitions; the original MLB feed remains a selectable source.
# The IBB branch includes a one-PA lookahead for the specified on-deck hitter.
#
# Main workflow:
#   1. Load cached Retrosheet season archives (or select the MLB API path).
#   2. Load SportsDataverse WE tables and MLB final scores/schedules.
#   3. Build pregame rolling run-differential ratings and calibrate WE.
#   4. fit_validate() tests adjusted WP against held-out actual game outcomes.
#   5. decision_value() compares pitch-to with IBB followed by the on-deck PA.
#
# The rolling rating is shrunk at each season boundary toward zero using a
# carryover factor tuned by walk-forward validation. The optional offseason
# adjustment hook is available for future team projection data; no such source
# is currently bundled in this project.

EVENT_LEVELS <- c("BB_HBP", "K", "OUT", "1B", "2B", "3B", "HR")

# Package/bootstrap setup runs when the file is sourced in RStudio. Ordinary
# packages come from CRAN; cmdstanr comes from the Stan project repository.
# CmdStan itself is compiled locally, so Windows needs the Rtools matching R.
cran_packages <- c("baseballr", "dplyr", "tidyr", "purrr", "readr",
                   "lubridate", "mgcv", "brms", "posterior", "ggplot2",
                   "tibble", "shiny", "vroom")
missing_cran <- cran_packages[
  !vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_cran)) {
  install.packages(missing_cran)
}
if (!requireNamespace("cmdstanr", quietly = TRUE)) {
  install.packages(
    "cmdstanr",
    repos = c("https://stan-dev.r-universe.dev", getOption("repos"))
  )
}

still_missing <- c(
  cran_packages[!vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)],
  if (!requireNamespace("cmdstanr", quietly = TRUE)) "cmdstanr"
)
if (length(still_missing)) {
  stop("Package installation did not complete: ",
       paste(still_missing, collapse = ", "), call. = FALSE)
}

setup_cmdstan <- function() {
  if (.Platform$OS.type == "windows") {
    toolchain_ok <- tryCatch({
      cmdstanr::check_cmdstan_toolchain()
      TRUE
    }, error = function(e) {
      message(
        "CmdStan needs the Windows compiler toolchain. Install Rtools45 for ",
        "R 4.6 from https://cran.r-project.org/bin/windows/Rtools/ . ",
        "Use the default C:\\rtools45 location, then restart RStudio and ",
        "source this file again.\nToolchain check: ", conditionMessage(e)
      )
      try(utils::browseURL("https://cran.r-project.org/bin/windows/Rtools/"),
          silent = TRUE)
      FALSE
    })
    if (!toolchain_ok) {
      stop("Rtools is required before CmdStan can be installed.", call. = FALSE)
    }
  } else {
    cmdstanr::check_cmdstan_toolchain()
  }

  installed_path <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) "")
  if (!length(installed_path) || is.na(installed_path) ||
      !nzchar(installed_path) || !dir.exists(installed_path)) {
    message("Installing CmdStan. This downloads and compiles CmdStan; it may take a while.")
    cmdstanr::install_cmdstan()
  }
  invisible(cmdstanr::cmdstan_path())
}

# Optional example of acquiring MLB schedule/game IDs via baseballr. Pulling
# every game is a large, multi-hour job; cache one season at a time and respect
# the upstream service's rate limits. MLB's feed availability varies by year.
get_game_ids <- function(seasons = 2010:2026) {
  purrr::map_dfr(seasons, function(y) {
    baseballr::mlb_schedule(season = as.character(y)) |>
      dplyr::filter(game_type == "R", status_abstract_game_state == "Final") |>
      dplyr::transmute(season = y, game_id = game_pk)
  }) |>
    dplyr::distinct()
}

# Pull/cache a single game's raw MLB play-by-play feed. The returned rows are
# pitch/event level; collapse to PA-level data and construct pre/post state
# fields before using them as the modeling table described above.
fetch_game_pbp <- function(game_id) {
  baseballr::mlb_pbp(game_pk = game_id, add_base_state = TRUE)
}

is_usable_pbp_feed <- function(x) {
  required <- c(
    "atBatIndex", "about.isComplete", "about.inning", "about.halfInning",
    "pitchNumber", "index", "count.outs.start", "count.outs.end",
    "pre_on_1b", "pre_on_2b", "pre_on_3b",
    "matchup.batter.id", "matchup.pitcher.id", "result.event"
  )
  is.data.frame(x) && nrow(x) > 0L && all(required %in% names(x))
}

quarantine_bad_cache <- function(path) {
  if (!file.exists(path)) return(invisible(NULL))
  suffix <- format(Sys.time(), "%Y%m%d_%H%M%S")
  dest <- paste0(path, ".invalid_", suffix)
  if (!file.rename(path, dest)) {
    stop("Could not move unusable cache file out of the way: ", path)
  }
  message("Moved unusable cache to: ", dest)
  invisible(dest)
}

base_mask <- function(first, second, third) {
  as.integer(!is.na(first)) + 2L * as.integer(!is.na(second)) +
    4L * as.integer(!is.na(third))
}

map_pa_event <- function(x) {
  z <- tolower(as.character(x))
  dplyr::case_when(
    grepl("intent.*walk", z) ~ NA_character_, # excluded: choice being evaluated
    grepl("walk|hit.?by.?pitch", z) ~ "BB_HBP",
    grepl("strikeout", z) ~ "K",
    grepl("home run", z) ~ "HR",
    grepl("triple", z) ~ "3B",
    grepl("double", z) ~ "2B",
    grepl("single", z) ~ "1B",
    !is.na(z) & z != "" ~ "OUT", # includes productive outs and other live-ball outs
    TRUE ~ NA_character_
  )
}

# Convert one raw baseballr::mlb_pbp() feed into one row per completed PA.
# Runner identities before each pitch come from baseballr's reconstructed
# pre_on_1b/2b/3b columns; after-state identities are MLB's postOn* fields.
raw_to_pa <- function(raw, game_id, season, home_win) {
  # Flattened MLB feeds omit runner ID columns when that base was never
  # occupied after a PA in the game. An absent post-play runner column therefore
  # represents an empty base; add it as NA so the state bitmask remains valid.
  post_runner_cols <- c("matchup.postOnFirst.id", "matchup.postOnSecond.id",
                        "matchup.postOnThird.id")
  for (nm in setdiff(post_runner_cols, names(raw))) raw[[nm]] <- NA_integer_

  needed <- c("atBatIndex", "about.isComplete", "about.inning", "about.halfInning",
              "pitchNumber", "index", "count.outs.start", "count.outs.end",
              "details.homeScore", "details.awayScore", "pre_on_1b", "pre_on_2b",
              "pre_on_3b", "matchup.postOnFirst.id", "matchup.postOnSecond.id",
              "matchup.postOnThird.id", "matchup.batter.id", "matchup.pitcher.id",
              "matchup.batSide.code", "matchup.pitchHand.code", "result.event",
              "result.homeScore", "result.awayScore", "game_date")
  absent <- setdiff(needed, names(raw))
  if (length(absent)) stop("Raw feed is missing fields: ", paste(absent, collapse = ", "))

  # At-bat result fields repeat across pitch rows in some feed vintages. Keep
  # one terminal row per atBatIndex and separately take the first pitch state.
  starts <- raw |>
    dplyr::filter(!is.na(atBatIndex)) |>
    dplyr::group_by(atBatIndex) |>
    dplyr::arrange(pitchNumber, index, .by_group = TRUE) |>
    dplyr::slice(1L) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      atBatIndex, inning = as.integer(`about.inning`),
      half = tolower(as.character(`about.halfInning`)),
      outs_before = as.integer(`count.outs.start`),
      bases_before = base_mask(pre_on_1b, pre_on_2b, pre_on_3b)
    )

  ends <- raw |>
    dplyr::filter(!is.na(atBatIndex), `about.isComplete` %in% TRUE,
                  !is.na(`result.event`)) |>
    dplyr::group_by(atBatIndex) |>
    dplyr::arrange(dplyr::desc(pitchNumber), dplyr::desc(index), .by_group = TRUE) |>
    dplyr::slice(1L) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      atBatIndex,
      batter_id = as.character(`matchup.batter.id`),
      pitcher_id = as.character(`matchup.pitcher.id`),
      batter_hand = as.character(`matchup.batSide.code`),
      pitcher_hand = as.character(`matchup.pitchHand.code`),
      result_name = as.character(`result.event`),
      home_score_after = as.integer(`result.homeScore`),
      away_score_after = as.integer(`result.awayScore`),
      outs_after = as.integer(`count.outs.end`),
      bases_after = base_mask(`matchup.postOnFirst.id`,
                              `matchup.postOnSecond.id`,
                              `matchup.postOnThird.id`)
    )

  out <- dplyr::inner_join(starts, ends, by = "atBatIndex") |>
    dplyr::arrange(as.integer(as.character(atBatIndex))) |>
    dplyr::mutate(
      event = map_pa_event(result_name),
      # Scores at a PA start are the previous completed PA's scores within the
      # game; the first PA starts 0-0. This avoids depending on whether the
      # feed's pitch-level score fields mean before- or after-pitch in a given year.
      home_score_before = dplyr::lag(home_score_after, default = 0L),
      away_score_before = dplyr::lag(away_score_after, default = 0L),
      runs_scored = (home_score_after - home_score_before) * (half == "bottom") +
        (away_score_after - away_score_before) * (half == "top"),
      outs_on_play = pmax(0L, outs_after - outs_before),
      next_batter_id = dplyr::lead(batter_id),
      game_id = as.character(game_id), season = as.integer(season),
      date = as.Date(raw$game_date[1]), home_win = as.integer(home_win)
    ) |>
    dplyr::filter(!is.na(event)) |>
    dplyr::select(game_id, date, season, inning, half, outs_before, bases_before,
                  home_score_before, away_score_before, batter_id, pitcher_id,
                  batter_hand, pitcher_hand, event, runs_scored, outs_on_play,
                  bases_after, next_batter_id, home_win)
  out
}

# Download/cache all regular-season raw feeds. Start with one or two seasons to
# confirm feed coverage. Existing RDS files are reused; failures are recorded
# and skipped so a transient API failure doesn't discard the whole run.
download_raw_seasons <- function(seasons = 2010:2026,
                                 cache_dir = "data/raw_mlb_pbp",
                                 pause_seconds = 0.15,
                                 progress_every = 100L) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  schedule <- purrr::map_dfr(seasons, function(y) {
    baseballr::mlb_schedule(season = as.character(y)) |>
      dplyr::filter(game_type == "R", status_abstract_game_state == "Final") |>
      dplyr::transmute(season = as.integer(season), game_id = as.integer(game_pk),
                       home_win = as.integer(teams_home_is_winner))
  }) |>
    dplyr::distinct(game_id, .keep_all = TRUE)
  failures <- list()
  started <- Sys.time()
  message("MLB PBP: checking ", nrow(schedule), " games across seasons ",
          paste(seasons, collapse = ", "), ".")
  for (i in seq_len(nrow(schedule))) {
    g <- schedule[i, ]
    dest <- file.path(cache_dir, paste0(g$game_id, ".rds"))
    cached_ok <- FALSE
    if (file.exists(dest)) {
      cached <- tryCatch(readRDS(dest), error = function(e) NULL)
      cached_ok <- is_usable_pbp_feed(cached)
      if (!cached_ok) quarantine_bad_cache(dest)
    }
    if (!cached_ok) {
      got <- tryCatch(fetch_game_pbp(g$game_id), error = identity)
      if (inherits(got, "error")) {
        error_text <- conditionMessage(got)
      } else if (!is_usable_pbp_feed(got)) {
        error_text <- paste(
          "baseballr returned NULL, empty, or an incomplete PBP table;",
          "the package may have printed its generic 'Invalid arguments provided' message"
        )
      } else {
        saveRDS(got, dest)
        error_text <- NA_character_
        Sys.sleep(pause_seconds)
      }
      if (!is.na(error_text)) {
        failures[[length(failures) + 1L]] <- data.frame(
          game_id = g$game_id, season = g$season, error = error_text
        )
      }
    }
    if (i %% progress_every == 0L || i == nrow(schedule)) {
      message("MLB PBP: ", i, "/", nrow(schedule), " checked; ",
              sum(file.exists(file.path(cache_dir,
                  paste0(schedule$game_id[seq_len(i)], ".rds")))),
              " cached; ", length(failures), " failed; elapsed ",
              round(as.numeric(difftime(Sys.time(), started, units = "hours")), 2),
              " hours.")
    }
  }
  if (length(failures)) {
    readr::write_csv(dplyr::bind_rows(failures), file.path(cache_dir, "failed_games.csv"))
    warning(length(failures), " game feeds failed; see failed_games.csv")
  }
  invisible(schedule)
}

convert_raw_cache <- function(cache_dir = "data/raw_mlb_pbp", seasons = 2010:2026,
                              schedule = NULL) {
  files <- list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE)
  if (!length(files)) stop("No cached game feeds found in ", cache_dir)
  # Reuse the schedule already loaded by prepare_analysis_data when supplied.
  # Schedule queries are small; this does not fetch per-game PBP.
  if (is.null(schedule)) schedule <- load_mlb_game_results(seasons)
  file_ids <- tools::file_path_sans_ext(basename(files))
  keep <- file_ids %in% schedule$game_id
  files <- files[keep]
  file_ids <- file_ids[keep]
  results <- vector("list", length(files))
  conversion_failures <- list()
  started <- Sys.time()
  for (i in seq_along(files)) {
    id <- file_ids[i]
    meta <- dplyr::filter(schedule, game_id == id)
    results[[i]] <- tryCatch(
      raw_to_pa(readRDS(files[i]), id, meta$season, meta$home_win),
      error = function(e) {
        conversion_failures[[length(conversion_failures) + 1L]] <<-
          tibble::tibble(game_id = id, error = conditionMessage(e))
        tibble::tibble()
      }
    )
    if (i %% 250L == 0L || i == length(files)) {
      message("Converted cached PBP ", i, "/", length(files),
              " games; elapsed ", round(as.numeric(difftime(
                Sys.time(), started, units = "mins")), 1), " minutes.")
    }
  }
  if (length(conversion_failures)) {
    failure_table <- dplyr::bind_rows(conversion_failures)
    readr::write_csv(failure_table,
                     file.path(cache_dir, "conversion_failures.csv"))
    message("Skipped ", nrow(failure_table), " cached feeds with conversion errors; details: ",
            file.path(cache_dir, "conversion_failures.csv"))
  } else {
    message("No cached-feed conversion errors.")
  }
  dplyr::bind_rows(results)
}

# Retrosheet's parsed-play archive is a compact season-level alternative to
# downloading every MLB game feed separately. The archive currently lists
# seasons through 2025. Retrosheet player keys are deliberately
# namespaced here (RETRO:...) so they cannot be mistaken for MLBAM IDs.
RETROSHEET_TEAM_TO_MLB_ID <- c(
  ARI = "109", ATL = "144", BAL = "110", BOS = "111", CHA = "145",
  CHN = "112", CIN = "113", CLE = "114", COL = "115", DET = "116",
  HOU = "117", KCA = "118", LAA = "108", ANA = "108", LAN = "119", MIA = "146",
  MIL = "158", MIN = "142", NYA = "147", NYN = "121", OAK = "133", ATH = "133",
  PHI = "143", PIT = "134", SDN = "135", SEA = "136", SFN = "137",
  SLN = "138", TBA = "139", TEX = "140", TOR = "141", WAS = "120"
)

download_retrosheet_seasons <- function(seasons = 2017:2025,
                                        cache_dir = "data/retrosheet_raw") {
  seasons <- sort(unique(as.integer(seasons)))
  unavailable <- setdiff(seasons, 2015:2025)
  if (length(unavailable)) {
    stop("Retrosheet parsed season archives currently supported here are 2015-2025. ",
         "Unavailable requested season(s): ", paste(unavailable, collapse = ", "),
         ". 2026 currently requires a separate MLB API build; automatic mixed-source ",
         "player-ID reconciliation is not enabled.", call. = FALSE)
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  for (season in seasons) {
    zip_path <- file.path(cache_dir, paste0(season, "plays.zip"))
    if (!file.exists(zip_path) || file.info(zip_path)$size == 0) {
      url <- sprintf("https://www.retrosheet.org/downloads/plays/%dplays.zip", season)
      message("Downloading Retrosheet parsed plays for ", season, "...")
      utils::download.file(url, zip_path, mode = "wb", quiet = FALSE)
    }
    members <- utils::unzip(zip_path, list = TRUE)$Name
    expected <- paste0(season, "plays.csv")
    if (!expected %in% members) {
      stop("Retrosheet archive ", zip_path, " does not contain ", expected,
           call. = FALSE)
    }
  }
  invisible(seasons)
}

retrosheet_season_to_model <- function(season, cache_dir = "data/retrosheet_raw") {
  zip_path <- file.path(cache_dir, paste0(season, "plays.zip"))
  csv_member <- paste0(season, "plays.csv")
  fields <- c(
    "gid", "inning", "top_bot", "vis_home", "score_v", "score_h",
    "batter", "pitcher", "bathand", "pithand", "pa", "single", "double",
    "triple", "hr", "hbp", "walk", "k", "iw", "outs_pre", "outs_post",
    "br1_pre", "br2_pre", "br3_pre", "br1_post", "br2_post", "br3_post",
    "runs", "date", "gametype", "batteam", "pitteam"
  )
  plays <- readr::read_csv(
    unz(zip_path, csv_member),
    col_select = dplyr::all_of(fields),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  ) |>
    dplyr::filter(gametype == "regular") |>
    dplyr::mutate(
      date = as.Date(date, format = "%Y%m%d"),
      top_bot = suppressWarnings(as.integer(top_bot)),
      vis_home = suppressWarnings(as.integer(vis_home)),
      inning = suppressWarnings(as.integer(inning)),
      outs_pre = suppressWarnings(as.integer(outs_pre)),
      outs_post = suppressWarnings(as.integer(outs_post)),
      score_v = suppressWarnings(as.integer(score_v)),
      score_h = suppressWarnings(as.integer(score_h)),
      runs = tidyr::replace_na(suppressWarnings(as.integer(runs)), 0L),
      pa = suppressWarnings(as.integer(pa)),
      across(c(single, double, triple, hr, hbp, walk, k, iw),
             ~ suppressWarnings(as.integer(.x)))
    ) |>
    dplyr::mutate(.retro_order = dplyr::row_number())

  if (!nrow(plays)) stop("No regular-season play rows found for ", season, ".")
  team_codes <- sort(unique(c(plays$batteam, plays$pitteam)))
  missing_team_codes <- setdiff(team_codes, names(RETROSHEET_TEAM_TO_MLB_ID))
  if (length(missing_team_codes)) {
    stop("Unmapped Retrosheet team code(s): ",
         paste(missing_team_codes, collapse = ", "), call. = FALSE)
  }

  game_results <- plays |>
    dplyr::group_by(gid) |>
    dplyr::summarise(
      season = as.integer(.env$season),
      game_date = min(date, na.rm = TRUE),
      game_number = {
        suffix <- as.integer(substr(dplyr::first(gid), nchar(dplyr::first(gid)),
                                    nchar(dplyr::first(gid))))
        if (suffix == 0L) 1L else suffix
      },
      home_team_id = dplyr::first(dplyr::if_else(vis_home == 1L, batteam, pitteam)),
      away_team_id = dplyr::first(dplyr::if_else(vis_home == 0L, batteam, pitteam)),
      home_runs = sum(runs[vis_home == 1L], na.rm = TRUE),
      away_runs = sum(runs[vis_home == 0L], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      game_id = paste0("RETRO_", gid),
      home_team_id = unname(RETROSHEET_TEAM_TO_MLB_ID[home_team_id]),
      away_team_id = unname(RETROSHEET_TEAM_TO_MLB_ID[away_team_id]),
      game_time = as.POSIXct(game_date, tz = "UTC"),
      home_win = as.integer(home_runs > away_runs)
    ) |>
    dplyr::filter(home_runs != away_runs) |>
    dplyr::select(season, game_id, game_time, game_date, game_number,
                  home_team_id, away_team_id, home_runs, away_runs, home_win)

  pa <- plays |>
    dplyr::filter(pa == 1L) |>
    dplyr::arrange(.retro_order) |>
    dplyr::mutate(
      event = dplyr::case_when(
        iw == 1L ~ NA_character_,
        hr == 1L ~ "HR", triple == 1L ~ "3B", double == 1L ~ "2B",
        single == 1L ~ "1B", walk == 1L | hbp == 1L ~ "BB_HBP",
        k == 1L ~ "K", TRUE ~ "OUT"
      ),
      batter_hand = dplyr::recode(bathand, B = "S", .default = bathand),
      pitcher_hand = pithand,
      bases_before = as.integer(!is.na(br1_pre) & nzchar(br1_pre)) +
        2L * as.integer(!is.na(br2_pre) & nzchar(br2_pre)) +
        4L * as.integer(!is.na(br3_pre) & nzchar(br3_pre)),
      bases_after = as.integer(!is.na(br1_post) & nzchar(br1_post)) +
        2L * as.integer(!is.na(br2_post) & nzchar(br2_post)) +
        4L * as.integer(!is.na(br3_post) & nzchar(br3_post)),
      half = dplyr::if_else(top_bot == 0L, "top", "bottom"),
      home_score_before = score_h,
      away_score_before = score_v,
      game_id = paste0("RETRO_", gid),
      season = as.integer(season),
      runs_scored = runs,
      outs_before = outs_pre,
      outs_on_play = pmax(0L, outs_post - outs_pre),
      batter_id = paste0("RETRO:", batter),
      pitcher_id = paste0("RETRO:", pitcher)
    ) |>
    dplyr::group_by(game_id) |>
    dplyr::mutate(next_batter_id = dplyr::lead(batter_id)) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(event)) |>
    dplyr::transmute(
      game_id, date, season, inning, half, outs_before, bases_before,
      home_score_before, away_score_before, batter_id, pitcher_id,
      batter_hand, pitcher_hand, event, runs_scored, outs_on_play,
      bases_after, next_batter_id, home_win = NA_integer_
    ) |>
    dplyr::select(-home_win) |>
    dplyr::left_join(game_results |> dplyr::select(game_id, home_win), by = "game_id")

  list(pa = pa, games = game_results)
}

load_retrosheet_data <- function(seasons = 2017:2025,
                                 cache_dir = "data/retrosheet_raw",
                                 refresh = FALSE) {
  seasons <- sort(unique(as.integer(seasons)))
  download_retrosheet_seasons(seasons, cache_dir)
  season_data <- purrr::map(seasons, function(season) {
    season_cache <- file.path(cache_dir, paste0("prepared_", season, ".rds"))
    if (file.exists(season_cache) && !refresh) return(readRDS(season_cache))
    out <- retrosheet_season_to_model(season, cache_dir)
    saveRDS(out, season_cache)
    message("Prepared Retrosheet ", season, ": ", nrow(out$pa),
            " model PA rows from ", nrow(out$games), " regular-season games.")
    out
  })
  list(
    pa = purrr::map_dfr(season_data, "pa"),
    games = purrr::map_dfr(season_data, "games")
  )
}

# Read only the compact game-results portion when a combined PA cache already
# exists; this avoids loading the full multi-season PA table twice in memory.
load_retrosheet_game_results <- function(seasons = 2017:2025,
                                         cache_dir = "data/retrosheet_raw",
                                         refresh = FALSE) {
  seasons <- sort(unique(as.integer(seasons)))
  download_retrosheet_seasons(seasons, cache_dir)
  purrr::map_dfr(seasons, function(season) {
    game_cache <- file.path(cache_dir, paste0("games_", season, ".rds"))
    if (file.exists(game_cache) && !refresh) return(readRDS(game_cache))
    season_cache <- file.path(cache_dir, paste0("prepared_", season, ".rds"))
    games <- if (file.exists(season_cache) && !refresh) {
      readRDS(season_cache)$games
    } else {
      retrosheet_season_to_model(season, cache_dir)$games
    }
    saveRDS(games, game_cache)
    games
  })
}

build_model_csv <- function(output_csv = "data/pa_2010_2026.csv",
                            cache_dir = "data/raw_mlb_pbp",
                            seasons = 2010:2026) {
  # Optional export for users who want a durable, portable PA table.
  pa <- convert_raw_cache(cache_dir, seasons)
  pa <- prepare_pa_data(pa)
  audit_pa_data(pa)
  dir.create(dirname(output_csv), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(pa, output_csv)
  invisible(pa)
}

# Download/reuse the MLB feeds and return the converted PA table in memory.
# No CSV handoff is used by the modeling workflow.
download_and_build <- function(seasons = 2010:2026,
                               cache_dir = "data/raw_mlb_pbp") {
  download_raw_seasons(seasons, cache_dir)
  pa <- convert_raw_cache(cache_dir, seasons) |>
    prepare_pa_data()
  audit_pa_data(pa)
  pa
}

prepare_pa_data <- function(x) {
  required <- c(
    "game_id", "date", "season", "inning", "half", "outs_before",
    "bases_before", "home_score_before", "away_score_before", "batter_id",
    "pitcher_id", "batter_hand", "pitcher_hand",
    "event", "runs_scored",
    "outs_on_play", "bases_after", "home_win"
  )
  absent <- setdiff(required, names(x))
  if (length(absent)) stop("Missing required columns: ", paste(absent, collapse = ", "))
  x |>
    dplyr::mutate(
      date = as.Date(date), season = as.integer(season), inning = as.integer(inning),
      half = factor(tolower(half), levels = c("top", "bottom")),
      outs_before = as.integer(outs_before), bases_before = as.integer(bases_before),
      home_score_before = as.integer(home_score_before),
      away_score_before = as.integer(away_score_before),
      batter_id = factor(batter_id), pitcher_id = factor(pitcher_id),
      # Retrosheet marks switch hitters as B in the source. Their actual side
      # is opposite the pitcher's hand, so map S to the observed batting side.
      batter_hand = factor(dplyr::case_when(
        as.character(batter_hand) == "S" & as.character(pitcher_hand) == "R" ~ "L",
        as.character(batter_hand) == "S" & as.character(pitcher_hand) == "L" ~ "R",
        TRUE ~ as.character(batter_hand)
      ), levels = c("L", "R", "S")),
      pitcher_hand = factor(pitcher_hand, levels = c("L", "R")),
      event = factor(event, levels = EVENT_LEVELS),
      runs_scored = as.integer(runs_scored), outs_on_play = as.integer(outs_on_play),
      bases_after = as.integer(bases_after), home_win = as.integer(home_win),
      base_state = factor(bases_before), outs_state = factor(outs_before),
      run_diff_home = home_score_before - away_score_before
    ) |>
    dplyr::filter(season >= 2010, season <= 2026,
                  outs_before %in% 0:2, bases_before %in% 0:7,
                  !is.na(event), !is.na(home_win))
}

# Optional reader when an exported PA CSV already exists.
read_pa_data <- function(path) {
  prepare_pa_data(readr::read_csv(path, show_col_types = FALSE))
}

audit_pa_data <- function(pa) {
  game_audit <- pa |>
    dplyr::group_by(game_id) |>
    dplyr::summarise(
      n_results = dplyr::n_distinct(home_win),
      n_seasons = dplyr::n_distinct(season),
      .groups = "drop"
    )
  problems <- list(
    invalid_outs = sum(!pa$outs_before %in% 0:2, na.rm = TRUE),
    invalid_bases = sum(!pa$bases_before %in% 0:7, na.rm = TRUE),
    negative_runs = sum(pa$runs_scored < 0, na.rm = TRUE),
    missing_ids = sum(is.na(pa$batter_id) | is.na(pa$pitcher_id)),
    games_with_multiple_results = sum(game_audit$n_results != 1L),
    games_with_multiple_seasons = sum(game_audit$n_seasons != 1L)
  )
  print(problems)
  if (any(unlist(problems) > 0)) {
    warning("PA data audit found issues. Review the raw-feed conversion before fitting.")
  }
  invisible(problems)
}

# Retrieve compact final-game results for the rating history. The individual
# game PBP download remains an explicit, separate operation.
load_mlb_game_results <- function(seasons = 2015:2026,
                                  cache_dir = "data/mlb_schedule_cache",
                                  refresh = FALSE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  purrr::map_dfr(seasons, function(y) {
    cache_file <- file.path(cache_dir, paste0("schedule_", y, ".rds"))
    if (file.exists(cache_file) && !refresh) return(readRDS(cache_file))
    out <- baseballr::mlb_schedule(season = as.character(y)) |>
      dplyr::filter(game_type == "R", status_abstract_game_state == "Final",
                    !is.na(teams_home_score), !is.na(teams_away_score),
                    !is.na(teams_home_is_winner)) |>
      dplyr::transmute(
        season = as.integer(y), game_id = as.character(game_pk),
        game_time = as.POSIXct(game_date, tz = "UTC"),
        game_date = as.Date(official_date),
        game_number = as.integer(game_number),
        home_team_id = as.character(teams_home_team_id),
        away_team_id = as.character(teams_away_team_id),
        home_runs = as.integer(teams_home_score),
        away_runs = as.integer(teams_away_score),
        home_win = as.integer(teams_home_is_winner)
      )
    saveRDS(out, cache_file)
    out
  }) |>
    dplyr::distinct(game_id, .keep_all = TRUE)
}

# Compute a pregame exponentially weighted run-differential rating for each
# team. Ratings use only completed earlier games. At a season boundary the
# previous rating is multiplied by season_carryover (tuned out of sample),
# which regresses last year's roster toward league average. Optional named
# offseason adjustments can represent a projection-based roster upgrade in
# runs per game; no such projection source is currently in this project.
build_team_quality_ratings <- function(games, half_life = 45,
                                       season_carryover = 0.35,
                                       offseason_adjustments = NULL) {
  if (half_life <= 0) stop("half_life must be positive.")
  lambda <- 1 - exp(log(0.5) / half_life)
  long <- dplyr::bind_rows(
    games |>
      dplyr::transmute(game_id, game_time, game_date, game_number, season,
                       team_id = home_team_id, opponent_id = away_team_id,
                       run_diff = home_runs - away_runs, side = "home"),
    games |>
      dplyr::transmute(game_id, game_time, game_date, game_number, season,
                       team_id = away_team_id, opponent_id = home_team_id,
                       run_diff = away_runs - home_runs, side = "away")
  ) |>
    dplyr::arrange(team_id, game_time, game_date, game_number, game_id)

  rated <- purrr::map_dfr(split(long, long$team_id), function(x) {
    x <- x[order(x$game_time, x$game_date, x$game_number, x$game_id), , drop = FALSE]
    value <- 0
    previous_season <- NA_integer_
    pregame <- numeric(nrow(x))
    postgame <- numeric(nrow(x))
    for (i in seq_len(nrow(x))) {
      if (!is.na(previous_season) && x$season[i] != previous_season) {
        value <- value * season_carryover
        if (!is.null(offseason_adjustments)) {
          adj <- offseason_adjustments[[as.character(x$season[i])]]
          if (!is.null(adj) && x$team_id[i] %in% names(adj)) {
            value <- value + unname(adj[x$team_id[i]])
          }
        }
      }
      pregame[i] <- value
      value <- lambda * x$run_diff[i] + (1 - lambda) * value
      postgame[i] <- value
      previous_season <- x$season[i]
    }
    x$team_quality_pre <- pregame
    x$team_quality_post <- postgame
    x
  })

  home <- rated |>
    dplyr::filter(side == "home") |>
    dplyr::transmute(game_id, home_quality = team_quality_pre,
                     home_quality_post = team_quality_post)
  away <- rated |>
    dplyr::filter(side == "away") |>
    dplyr::transmute(game_id, away_quality = team_quality_pre,
                     away_quality_post = team_quality_post)
  games |>
    dplyr::left_join(home, by = "game_id") |>
    dplyr::left_join(away, by = "game_id") |>
    dplyr::mutate(team_quality_diff = home_quality - away_quality)
}

# Lookup the latest completed pregame strength for two teams. game_number lets
# a second same-day doubleheader game inherit the first game's result/rating.
lookup_team_quality_diff <- function(game_ratings, home_team_id, away_team_id,
                                     game_date, game_number = 1L) {
  histories <- dplyr::bind_rows(
    game_ratings |>
      dplyr::transmute(team_id = home_team_id, game_date, game_number,
                       quality_post = home_quality_post),
    game_ratings |>
      dplyr::transmute(team_id = away_team_id, game_date, game_number,
                       quality_post = away_quality_post)
  )
  target_date <- as.Date(game_date)
  latest <- function(team_id) {
    target_team <- as.character(team_id)
    target_game_number <- as.integer(game_number)
    x <- histories |>
      dplyr::filter(
        .data$team_id == .env$target_team,
        game_date < target_date |
          (game_date == target_date & game_number < .env$target_game_number)
      ) |>
      dplyr::arrange(game_date, game_number) |>
      dplyr::slice_tail(n = 1L)
    if (!nrow(x)) return(0)
    x$quality_post[[1]]
  }
  home_quality <- latest(home_team_id)
  away_quality <- latest(away_team_id)
  tibble::tibble(
    home_team_id = as.character(home_team_id),
    away_team_id = as.character(away_team_id),
    home_quality = home_quality,
    away_quality = away_quality,
    team_quality_diff = home_quality - away_quality
  )
}

# Walk-forward tuning of the rolling window and offseason carryover. The
# tuning folds predict game winners using only games played before each test
# season; final_test_seasons are held back from parameter selection.
tune_team_quality_ratings <- function(
    games,
    half_lives = c(15, 30, 45, 60, 90, 120),
    carryovers = c(0, 0.2, 0.35, 0.5, 0.7),
    tuning_seasons = 2018:2022,
    final_test_seasons = 2023:2025) {
  score_predictions <- function(pred, truth) {
    pred <- pmin(0.999999, pmax(0.000001, pred))
    c(brier = mean((pred - truth)^2),
      log_loss = mean(-(truth * log(pred) + (1 - truth) * log(1 - pred))))
  }
  grid <- expand.grid(half_life = half_lives,
                      season_carryover = carryovers)
  tuning <- purrr::map_dfr(seq_len(nrow(grid)), function(i) {
    rated <- build_team_quality_ratings(
      games, half_life = grid$half_life[i],
      season_carryover = grid$season_carryover[i]
    )
    folds <- purrr::map_dfr(tuning_seasons, function(test_year) {
      train <- rated |>
        dplyr::filter(season < test_year, !is.na(team_quality_diff))
      test <- rated |>
        dplyr::filter(season == test_year, !is.na(team_quality_diff))
      if (nrow(train) < 100L || !nrow(test)) return(tibble::tibble())
      fit <- stats::glm(home_win ~ team_quality_diff, data = train,
                        family = stats::binomial())
      pred <- stats::predict(fit, newdata = test, type = "response")
      scores <- score_predictions(pred, test$home_win)
      tibble::tibble(
        season = test_year, n = nrow(test), brier = scores[["brier"]],
        log_loss = scores[["log_loss"]]
      )
    })
    if (!nrow(folds)) return(tibble::tibble())
    tibble::tibble(
      half_life = grid$half_life[i],
      season_carryover = grid$season_carryover[i],
      tuning_games = sum(folds$n),
      brier = stats::weighted.mean(folds$brier, folds$n),
      log_loss = stats::weighted.mean(folds$log_loss, folds$n)
    )
  }) |>
    dplyr::arrange(brier, log_loss)
  if (!nrow(tuning)) stop("No walk-forward folds were available for rating tuning.")

  best <- tuning[1, , drop = FALSE]
  rated <- build_team_quality_ratings(
    games, half_life = best$half_life,
    season_carryover = best$season_carryover
  )
  train <- rated |>
    dplyr::filter(season < min(final_test_seasons), !is.na(team_quality_diff))
  test <- rated |>
    dplyr::filter(season %in% final_test_seasons,
                  !is.na(team_quality_diff))
  if (nrow(train) < 100L || !nrow(test)) {
    stop("Final holdout seasons are missing or too small for rating validation.")
  }
  base_fit <- stats::glm(home_win ~ 1, data = train,
                         family = stats::binomial())
  quality_fit <- stats::glm(home_win ~ team_quality_diff, data = train,
                            family = stats::binomial())
  base_pred <- stats::predict(base_fit, newdata = test, type = "response")
  quality_pred <- stats::predict(quality_fit, newdata = test, type = "response")
  base_scores <- score_predictions(base_pred, test$home_win)
  quality_scores <- score_predictions(quality_pred, test$home_win)
  final_metrics <- tibble::tibble(
    model = c("Home-rate baseline", "Rolling run-differential rating"),
    n_games = nrow(test),
    brier = c(base_scores[["brier"]], quality_scores[["brier"]]),
    log_loss = c(base_scores[["log_loss"]], quality_scores[["log_loss"]])
  )
  list(best = best, tuning = tuning, final_metrics = final_metrics,
       final_by_season = test |>
         dplyr::mutate(
           baseline = base_pred, rating_prediction = quality_pred
         ) |>
         dplyr::group_by(season) |>
         dplyr::summarise(
           n_games = dplyr::n(),
           baseline_brier = mean((baseline - home_win)^2),
           rating_brier = mean((rating_prediction - home_win)^2),
           baseline_log_loss = mean(-(home_win * log(pmax(baseline, 1e-12)) +
                                        (1 - home_win) * log(pmax(1 - baseline, 1e-12)))),
           rating_log_loss = mean(-(home_win * log(pmax(rating_prediction, 1e-12)) +
                                      (1 - home_win) * log(pmax(1 - rating_prediction, 1e-12)))),
           .groups = "drop"
         ),
       games_with_ratings = rated)
}

# Convert the bit-coded bases (1=1B, 2=2B, 4=3B) to SportsDataverse labels.
bases_to_sdv_state <- function(bases) {
  paste0(
    ifelse(bitwAnd(as.integer(bases), 1L) > 0L, "1", "_"),
    ifelse(bitwAnd(as.integer(bases), 2L) > 0L, "2", "_"),
    ifelse(bitwAnd(as.integer(bases), 4L) > 0L, "3", "_")
  )
}

load_sdv_we <- function(seasons = 2015:2026) {
  we <- baseballr::load_mlb_we_table(seasons = seasons)
  if (!is.data.frame(we) || !nrow(we)) {
    stop("SportsDataverse returned no win-expectancy rows. Check internet access and seasons.")
  }
  we
}

# Pool only the selected historical seasons, weighting each state's expectancy
# by its observed count. No held-out season is allowed into this lookup.
make_sdv_state_lookup <- function(we, seasons) {
  we |>
    dplyr::filter(season %in% seasons, n > 0) |>
    dplyr::group_by(inning_capped, half, base_state, outs_start,
                    score_diff_bucket) |>
    dplyr::summarise(
      state_n = sum(n),
      state_wp = stats::weighted.mean(home_win_exp, n),
      .groups = "drop"
    )
}

attach_sdv_state_wp <- function(pa, state_lookup) {
  pa |>
    dplyr::mutate(
      inning_capped = pmin(as.integer(inning), 9L),
      half = tolower(as.character(half)),
      base_state_sdv = bases_to_sdv_state(bases_before),
      score_diff_bucket = pmax(-6L, pmin(6L,
        as.integer(home_score_before - away_score_before)))
    ) |>
    dplyr::left_join(
      state_lookup,
      by = c("inning_capped", "half", "base_state_sdv" = "base_state",
             "outs_before" = "outs_start",
             "score_diff_bucket" = "score_diff_bucket")
    )
}

prepare_analysis_data <- function(
    pa_seasons = 2017:2025,
    wp_seasons = 2015:2025,
    raw_cache_dir = "data/raw_mlb_pbp",
    rating_half_life = 90,
    season_carryover = 0.5,
    download_missing_pbp = FALSE,
    refresh_pa_cache = FALSE,
    offseason_adjustments = NULL,
    pa_source = c("retrosheet", "mlb_api"),
    retrosheet_cache_dir = "data/retrosheet_raw") {
  pa_source <- match.arg(pa_source)
  if (pa_source == "retrosheet") {
    if (download_missing_pbp) {
      stop("download_missing_pbp applies only to pa_source = 'mlb_api'.", call. = FALSE)
    }
    rating_seasons <- sort(unique(c(pa_seasons, wp_seasons)))
    games <- load_retrosheet_game_results(
      rating_seasons, retrosheet_cache_dir, refresh = refresh_pa_cache
    )
  } else {
    games <- load_mlb_game_results(sort(unique(c(pa_seasons, wp_seasons))))
    if (download_missing_pbp) download_raw_seasons(pa_seasons, raw_cache_dir)
  }
  cache_stub <- if (pa_source == "retrosheet") "pa_retrosheet_" else "pa_prepared_"
  cache_dir <- if (pa_source == "retrosheet") retrosheet_cache_dir else dirname(raw_cache_dir)
  pa_cache <- file.path(cache_dir,
    paste0(cache_stub, min(pa_seasons), "_", max(pa_seasons), ".rds")
  )
  if (file.exists(pa_cache) && !refresh_pa_cache) {
    pa <- readRDS(pa_cache)
    message("Loaded cached PA table: ", pa_cache)
  } else {
    if (pa_source == "retrosheet") {
      ret_data <- load_retrosheet_data(
        pa_seasons, retrosheet_cache_dir, refresh = refresh_pa_cache
      )
      pa <- prepare_pa_data(ret_data$pa)
    } else {
      pa <- convert_raw_cache(raw_cache_dir, seasons = pa_seasons, schedule = games) |>
        prepare_pa_data()
    }
    dir.create(dirname(pa_cache), recursive = TRUE, showWarnings = FALSE)
    saveRDS(pa, pa_cache)
    message("Saved prepared PA cache: ", pa_cache)
  }
  # Apply this conversion after cache reads too, so older prepared caches with
  # Retrosheet's generic switch-hitter code (S) use the actual batting side.
  pa <- pa |>
    dplyr::mutate(
      batter_hand = factor(dplyr::case_when(
        as.character(batter_hand) == "S" & as.character(pitcher_hand) == "R" ~ "L",
        as.character(batter_hand) == "S" & as.character(pitcher_hand) == "L" ~ "R",
        TRUE ~ as.character(batter_hand)
      ), levels = c("L", "R", "S"))
    )
  if (!nrow(pa)) stop("No usable PA rows were created from source: ", pa_source, ".")
  rating_validation <- NULL
  if (is.null(rating_half_life) || is.null(season_carryover)) {
    rating_validation <- tune_team_quality_ratings(games)
    if (is.null(rating_half_life)) {
      rating_half_life <- rating_validation$best$half_life[[1]]
    }
    if (is.null(season_carryover)) {
      season_carryover <- rating_validation$best$season_carryover[[1]]
    }
    message("Selected team rating: half-life ", rating_half_life,
            " games; previous-season carryover ", season_carryover, ".")
  }
  quality_games <- build_team_quality_ratings(
    games, half_life = rating_half_life,
    season_carryover = season_carryover,
    offseason_adjustments = offseason_adjustments
  )
  pa <- pa |>
    dplyr::left_join(
      quality_games |>
        dplyr::select(game_id, home_team_id, away_team_id,
                      home_quality, away_quality, team_quality_diff),
      by = "game_id"
    )
  we <- load_sdv_we(wp_seasons)
  message("Prepared ", nrow(pa), " PA rows from ", pa_source, "; ",
          dplyr::n_distinct(pa$game_id), " cached games; SportsDataverse WE ",
          min(we$season), "-", max(we$season), ".")
  list(pa = pa, games = quality_games, wp_states = we,
       pa_seasons = pa_seasons, wp_seasons = wp_seasons,
       pa_source = pa_source,
       player_id_format = if (pa_source == "retrosheet") {
         "Retrosheet key prefixed with RETRO:"
       } else {
         "MLBAM numeric ID"
       },
       rating_half_life = rating_half_life,
       season_carryover = season_carryover,
       rating_validation = rating_validation,
       raw_cache_dir = raw_cache_dir)
}

fit_wp_model <- function(train_pa, wp_states) {
  train_seasons <- sort(unique(as.integer(train_pa$season)))
  state_lookup <- make_sdv_state_lookup(
    wp_states, seasons = wp_states$season[wp_states$season <= max(train_seasons)]
  )
  fit_data <- attach_sdv_state_wp(train_pa, state_lookup) |>
    dplyr::filter(is.finite(state_wp), !is.na(team_quality_diff)) |>
    dplyr::group_by(game_id) |>
    dplyr::mutate(game_weight = 1 / dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      state_logit = stats::qlogis(pmin(0.999, pmax(0.001, state_wp))),
      home_win = as.integer(home_win)
    )
  if (nrow(fit_data) < 1000L) {
    stop("Too few matched training PA states to fit the adjusted SportsDataverse model.")
  }
  fit <- stats::glm(
    home_win ~ state_logit + team_quality_diff,
    data = fit_data, family = stats::quasibinomial(), weights = game_weight
  )
  structure(list(fit = fit, state_lookup = state_lookup,
                 train_seasons = train_seasons), class = "sdv_adjusted_wp")
}

lookup_sdv_state_wp <- function(model, inning, half, outs, bases,
                                home_score, away_score) {
  key <- data.frame(
    inning_capped = min(as.integer(inning), 9L),
    half = tolower(as.character(half)),
    base_state = bases_to_sdv_state(as.integer(bases)),
    outs_start = as.integer(outs),
    score_diff_bucket = max(-6L, min(6L, as.integer(home_score - away_score)))
  )
  row <- dplyr::left_join(key, model$state_lookup,
                          by = c("inning_capped", "half", "base_state",
                                 "outs_start", "score_diff_bucket"))
  if (!nrow(row) || !is.finite(row$state_wp[1])) {
    stop("No SportsDataverse state value for the requested state.")
  }
  row$state_wp[1]
}

predict_home_wp <- function(model, inning, half, outs, bases,
                            home_score, away_score,
                            team_quality_diff = 0) {
  base_wp <- lookup_sdv_state_wp(
    model, inning, half, outs, bases, home_score, away_score
  )
  state_logit <- stats::qlogis(pmin(0.999, pmax(0.001, base_wp)))
  coefficients <- model$fit$coefficients
  linear_predictor <- coefficients[["(Intercept)"]] +
    coefficients[["state_logit"]] * state_logit +
    coefficients[["team_quality_diff"]] * as.numeric(team_quality_diff)
  as.numeric(stats::plogis(linear_predictor))
}

# The categorical PA model uses batter/pitcher random intercepts, platoon
# effects, and the pre-PA base-out state. This is deliberately a regularized
# model: batter/pitcher effects shrink toward the league estimate when their
# histories are sparse. Start with modest chains/iterations; scale up after
# the pipeline and diagnostics are sound.
fit_pa_model <- function(train_pa, chains = 4, iter = 1600, cores = 4) {
  setup_cmdstan()
  train_pa <- train_pa |>
    dplyr::mutate(
      event = factor(event, levels = EVENT_LEVELS),
      base_state = factor(bases_before, levels = 0:7),
      batter_id = droplevels(batter_id), pitcher_id = droplevels(pitcher_id),
      season_c = season - mean(season, na.rm = TRUE)
    )
  brms::brm(
    event ~ batter_hand * pitcher_hand + base_state + outs_state +
      s(season_c, k = 8) + (1 | batter_id) + (1 | pitcher_id),
    data = train_pa, family = brms::categorical(refcat = "OUT"),
    chains = chains, iter = iter, cores = cores,
    backend = "cmdstanr", refresh = 100
  )
}

# Collapse rare/unknown names into the seven modeled result classes before
# calling read_pa_data(). Do not merge IBB into the modeled BB_HBP outcome:
# intentional walks are the action under evaluation, not an outcome of pitching
# to the hitter. Sacrifice/fielder's-choice/double-play transitions remain in
# OUT, but their observed state transitions are retained below.

outcome_probabilities <- function(model, batter_id, pitcher_id,
                                  batter_hand, pitcher_hand,
                                  bases, outs, season, draws = 500) {
  batter_levels <- union(levels(model$data$batter_id), as.character(batter_id))
  pitcher_levels <- union(levels(model$data$pitcher_id), as.character(pitcher_id))
  nd <- data.frame(
    batter_id = factor(as.character(batter_id), levels = batter_levels),
    pitcher_id = factor(as.character(pitcher_id), levels = pitcher_levels),
    batter_hand = factor(batter_hand, levels = c("L", "R", "S")),
    pitcher_hand = factor(pitcher_hand, levels = c("L", "R")),
    base_state = factor(bases, levels = 0:7),
    outs_state = factor(outs, levels = 0:2),
    season_c = season - mean(model$data$season)
  )
  arr <- brms::posterior_epred(
    model, newdata = nd, ndraws = draws,
    allow_new_levels = TRUE, sample_new_levels = "gaussian"
  )
  # posterior_epred categorical dimensions: draws x rows x categories
  mat <- matrix(arr[, 1, ], ncol = length(EVENT_LEVELS))
  colnames(mat) <- EVENT_LEVELS
  mat
}

# Empirical, recency-limited player outcome distribution with a Dirichlet
# league prior. Only plate appearances dated before `as_of` are used. The
# same-handed matchup receives `same_hand_multiplier` times the weight of
# other-handed matchups; this is a weight, not a hard exclusion.
player_event_posterior <- function(pa, player_id, role = c("batter", "pitcher"),
                                   as_of, batter_hand, pitcher_hand,
                                   bases, outs, window_pa = 350L,
                                   same_hand_multiplier = 2,
                                   prior_strength = 20,
                                   draws = 1000L,
                                   history_index = NULL,
                                   league_index = NULL,
                                   posterior_cache = NULL) {
  role <- match.arg(role)
  as_of <- as.Date(as_of)
  if (is.na(as_of)) stop("as_of must be a valid date.")
  if (!is.finite(same_hand_multiplier) || same_hand_multiplier < 1) {
    stop("same_hand_multiplier must be at least 1.")
  }
  cache_key <- NULL
  if (!is.null(posterior_cache)) {
    cache_key <- paste(
      role, as.character(player_id), as.character(as_of),
      as.character(batter_hand), as.character(pitcher_hand),
      as.integer(bases), as.integer(outs), as.integer(window_pa),
      same_hand_multiplier, prior_strength, as.integer(draws), sep = "|"
    )
    if (exists(cache_key, envir = posterior_cache, inherits = FALSE)) {
      return(get(cache_key, envir = posterior_cache, inherits = FALSE))
    }
  }

  id_col <- if (role == "batter") "batter_id" else "pitcher_id"
  target_hand <- if (role == "batter") pitcher_hand else batter_hand
  own_hand <- if (role == "batter") batter_hand else pitcher_hand
  own_hand_col <- if (role == "batter") "batter_hand" else "pitcher_hand"
  if (is.null(history_index)) {
    history <- pa |>
      dplyr::ungroup() |>
      dplyr::filter(
        as.character(.data[[id_col]]) == as.character(player_id),
        date < as_of, as.character(event) %in% EVENT_LEVELS,
        as.character(.data[[own_hand_col]]) == as.character(own_hand),
        !is.na(.data[[if (role == "batter") "pitcher_hand" else "batter_hand"]])
      ) |>
      dplyr::arrange(dplyr::desc(date)) |>
      dplyr::slice_head(n = as.integer(window_pa))
  } else {
    player_rows <- history_index[[role]][[as.character(player_id)]]
    history <- if (length(player_rows)) pa[player_rows, , drop = FALSE] else pa[0, , drop = FALSE]
    history <- history[
      history$date < as_of & as.character(history$event) %in% EVENT_LEVELS &
        as.character(history[[own_hand_col]]) == as.character(own_hand) &
        !is.na(history[[if (role == "batter") "pitcher_hand" else "batter_hand"]]),
      , drop = FALSE
    ]
    if (nrow(history)) {
      history <- history[order(history$date, decreasing = TRUE), , drop = FALSE]
      history <- utils::head(history, as.integer(window_pa))
    }
  }

  hand_col <- if (role == "batter") "pitcher_hand" else "batter_hand"
  history$hand_weight <- ifelse(
    as.character(history[[hand_col]]) == as.character(target_hand),
    same_hand_multiplier, 1
  )
  weighted_counts <- vapply(EVENT_LEVELS, function(e) {
    sum(history$hand_weight[as.character(history$event) == e])
  }, numeric(1))

  # State- and handedness-matched league prior; falls back to all prior PAs
  # in the same handedness matchup if this exact base/out cell is empty.
  # Bind target-hand values outside dplyr's data mask to avoid column shadowing.
  bh <- as.character(batter_hand); ph <- as.character(pitcher_hand)
  if (is.null(league_index)) {
    league <- pa |>
      dplyr::ungroup() |>
      dplyr::filter(
        date < as_of, as.character(event) %in% EVENT_LEVELS,
        as.character(.data$batter_hand) == bh,
        as.character(.data$pitcher_hand) == ph
      )
    league_state <- dplyr::filter(league, bases_before == bases, outs_before == outs)
    if (nrow(league_state)) league <- league_state
    league_counts <- vapply(EVENT_LEVELS, function(e) {
      sum(as.character(league$event) == e)
    }, numeric(1))
  } else {
    state_key <- paste(bh, ph, as.integer(bases), as.integer(outs), sep = "|")
    daily <- league_index$state[[state_key]]
    daily <- if (!is.null(daily)) daily[daily$date < as_of, , drop = FALSE] else NULL
    if (is.null(daily) || !nrow(daily)) {
      hand_key <- paste(bh, ph, sep = "|")
      daily <- league_index$hand[[hand_key]]
      daily <- if (!is.null(daily)) daily[daily$date < as_of, , drop = FALSE] else NULL
    }
    league_counts <- vapply(EVENT_LEVELS, function(e) {
      if (is.null(daily) || !nrow(daily)) 0 else sum(daily$n[daily$event == e])
    }, numeric(1))
  }
  if (sum(league_counts) == 0) {
    league_counts[] <- 1
  }
  league_probs <- league_counts / sum(league_counts)
  alpha <- weighted_counts + prior_strength * league_probs
  posterior <- vapply(alpha, function(a) stats::rgamma(draws, shape = a),
                       numeric(draws))
  posterior <- posterior / rowSums(posterior)
  colnames(posterior) <- EVENT_LEVELS
  effective_n <- if (sum(history$hand_weight^2) > 0) {
    sum(history$hand_weight)^2 / sum(history$hand_weight^2)
  } else 0
  result <- list(
    probs = posterior, league_probs = league_probs,
    weighted_counts = weighted_counts, effective_n = effective_n,
    history_pa = nrow(history), same_hand_multiplier = same_hand_multiplier,
    role = role, player_id = as.character(player_id)
  )
  if (!is.null(posterior_cache)) {
    assign(cache_key, result, envir = posterior_cache)
  }
  result
}

# Build integer row indexes once for large historical decision audits. The
# player histories and state/hand league priors then avoid rescanning the full
# PA table for every candidate decision.
make_player_event_index <- function(pa) {
  row_id <- seq_len(nrow(pa))
  batter_groups <- split(row_id, as.character(pa$batter_id), drop = TRUE)
  pitcher_groups <- split(row_id, as.character(pa$pitcher_id), drop = TRUE)
  league <- pa |>
    dplyr::ungroup() |>
    dplyr::filter(as.character(event) %in% EVENT_LEVELS,
                  !is.na(batter_hand), !is.na(pitcher_hand), !is.na(date)) |>
    dplyr::count(batter_hand, pitcher_hand, bases_before, outs_before,
                 date, event, name = "n") |>
    dplyr::mutate(
      state_key = paste(as.character(batter_hand), as.character(pitcher_hand),
                        bases_before, outs_before, sep = "|"),
      hand_key = paste(as.character(batter_hand), as.character(pitcher_hand),
                       sep = "|")
    )
  hand_daily <- league |>
    dplyr::group_by(hand_key, date, event) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
  list(
    batter = batter_groups,
    pitcher = pitcher_groups,
    league = list(
      state = split(league[c("date", "event", "n")], league$state_key),
      hand = split(hand_daily[c("date", "event", "n")], hand_daily$hand_key)
    )
  )
}

# Combine hitter and pitcher event tendencies using a categorical log5-style
# matchup: multiply each side's event rate relative to the league rate, then
# normalize across outcomes. State-specific WPA values are applied afterward.
combine_matchup_event_probs <- function(hitter, pitcher, league_probs) {
  h <- hitter$probs[, EVENT_LEVELS, drop = FALSE]
  p <- pitcher$probs[, EVENT_LEVELS, drop = FALSE]
  base <- pmax(as.numeric(league_probs[EVENT_LEVELS]), 1e-6)
  q <- h * p / matrix(base, nrow = nrow(h), ncol = length(base), byrow = TRUE)
  q <- q / rowSums(q)
  colnames(q) <- EVENT_LEVELS
  q
}

# State-specific event WPA values for a batting side. Pitcher prevention value
# is the exact negative of the batting-side value for the same event outcomes.
state_event_wpa <- function(wp_model, transitions, inning, half, outs, bases,
                            home_score, away_score, team_quality_diff = 0,
                            state_value_cache = NULL) {
  cache_key <- NULL
  if (!is.null(state_value_cache)) {
    cache_key <- paste(
      inning, tolower(as.character(half)), outs, bases, home_score, away_score,
      format(as.numeric(team_quality_diff), digits = 16), sep = "|"
    )
    if (exists(cache_key, envir = state_value_cache, inherits = FALSE)) {
      return(get(cache_key, envir = state_value_cache, inherits = FALSE))
    }
  }
  batting_home <- tolower(as.character(half)) == "bottom"
  before_home <- predict_home_wp(
    wp_model, inning, half, outs, bases, home_score, away_score,
    team_quality_diff
  )
  before_batting <- if (batting_home) before_home else 1 - before_home
  after <- vapply(EVENT_LEVELS, function(event) {
    event_transition_wp(
      wp_model, transitions, event, inning, half, outs, bases,
      home_score, away_score, team_quality_diff
    )
  }, numeric(1))
  values <- after - before_batting
  if (!is.null(state_value_cache)) {
    assign(cache_key, values, envir = state_value_cache)
  }
  values
}

# Evaluate a hitter and pitcher on the same state-specific event-WPA scale.
# `as_of` should be the decision date; same-day PAs are excluded to prevent
# accidentally using future results from a doubleheader.
evaluate_players_state_wpa <- function(pa, wp_model, transition_values,
                                      player_id, role = c("batter", "pitcher"),
                                      as_of, batter_hand, pitcher_hand,
                                      inning, half, outs, bases,
                                      home_score, away_score, season,
                                      window_pa = 350L,
                                      same_hand_multiplier = 2,
                                      prior_strength = 20,
                                      draws = 1000L,
                                      team_quality_diff = 0) {
  role <- match.arg(role)
  hand_history <- player_event_posterior(
    pa, player_id, role, as_of, batter_hand, pitcher_hand,
    bases, outs, window_pa, same_hand_multiplier, prior_strength, draws
  )
  values <- state_event_wpa(
    wp_model, transition_values, inning, half, outs, bases,
    home_score, away_score, team_quality_diff
  )
  batting_wpa_draws <- as.numeric(hand_history$probs[, EVENT_LEVELS, drop = FALSE] %*%
                                    values[EVENT_LEVELS])
  if (role == "pitcher") batting_wpa_draws <- -batting_wpa_draws
  data.frame(
    player_id = as.character(player_id), role = role,
    expected_wpa_per_pa = mean(batting_wpa_draws),
    lower_95 = unname(stats::quantile(batting_wpa_draws, 0.025)),
    upper_95 = unname(stats::quantile(batting_wpa_draws, 0.975)),
    history_pa = hand_history$history_pa,
    effective_weighted_pa = hand_history$effective_n,
    same_hand_multiplier = same_hand_multiplier,
    state = paste0("inning ", inning, " ", half, ", ", outs,
                   " out(s), bases mask ", bases),
    season = season
  )
}

# Player-weighted IBB decision. Hitter and pitcher histories are both limited
# to their prior 350 PA/BF by default, with platoon-relevant history upweighted.
decision_value_player_weighted <- function(pa, wp_model, transition_values,
                                           batter_id, on_deck_id, pitcher_id,
                                           batter_hand, on_deck_hand, pitcher_hand,
                                           date, inning, half, outs, bases,
                                           home_score, away_score, season,
                                           window_pa = 350L,
                                           same_hand_multiplier = 2,
                                           prior_strength = 20,
                                           draws = 1000L,
                                           team_quality_diff = 0,
                                           history_index = NULL,
                                           league_index = NULL,
                                           posterior_cache = NULL,
                                           state_value_cache = NULL) {
  half <- tolower(as.character(half))
  draw_dist <- function(id, role, bh, ph, b, o) {
    player_event_posterior(
      pa, id, role, date, bh, ph, b, o, window_pa,
      same_hand_multiplier, prior_strength, draws,
      history_index = history_index,
      league_index = if (is.null(league_index)) NULL else league_index$league,
      posterior_cache = posterior_cache
    )
  }
  current_hitter <- draw_dist(batter_id, "batter", batter_hand,
                              pitcher_hand, bases, outs)
  pitcher_now <- draw_dist(pitcher_id, "pitcher", batter_hand,
                           pitcher_hand, bases, outs)
  on_deck_after_walk <- walk_transition(as.integer(bases))
  hs_walk <- home_score + if (half == "bottom") on_deck_after_walk$runs else 0L
  as_walk <- away_score + if (half == "top") on_deck_after_walk$runs else 0L
  on_deck <- draw_dist(on_deck_id, "batter", on_deck_hand,
                       pitcher_hand, on_deck_after_walk$bases, outs)
  pitcher_on_deck <- draw_dist(pitcher_id, "pitcher", on_deck_hand,
                               pitcher_hand, on_deck_after_walk$bases, outs)

  league_probs <- current_hitter$league_probs
  pitch_probs <- combine_matchup_event_probs(current_hitter, pitcher_now,
                                               league_probs)
  ibb_probs <- combine_matchup_event_probs(on_deck, pitcher_on_deck,
                                             on_deck$league_probs)
  pitch_values <- state_event_wpa(
    wp_model, transition_values, inning, half, outs, bases,
    home_score, away_score, team_quality_diff, state_value_cache
  )
  pitch_gain <- as.numeric(pitch_probs[, EVENT_LEVELS, drop = FALSE] %*%
                              pitch_values[EVENT_LEVELS])

  walk_terminal <- terminal_home_wp(inning, half, outs,
                                     hs_walk, as_walk)
  if (!is.na(walk_terminal)) {
    batting_home <- half == "bottom"
    ibb_gain <- rep(if (batting_home) walk_terminal else 1 - walk_terminal,
                    draws)
    base_home <- predict_home_wp(wp_model, inning, half, outs, bases,
                                 home_score, away_score, team_quality_diff)
    base_bat <- if (batting_home) base_home else 1 - base_home
    ibb_gain <- ibb_gain - base_bat
  } else {
    ibb_values <- state_event_wpa(
      wp_model, transition_values, inning, half, outs,
      on_deck_after_walk$bases, hs_walk, as_walk, team_quality_diff,
      state_value_cache
    )
    # Include the forced run's immediate WPA, then the on-deck PA's WPA.
    before_home <- predict_home_wp(wp_model, inning, half, outs, bases,
                                   home_score, away_score, team_quality_diff)
    batting_home <- half == "bottom"
    before_bat <- if (batting_home) before_home else 1 - before_home
    after_walk_home <- predict_home_wp(
      wp_model, inning, half, outs, on_deck_after_walk$bases,
      hs_walk, as_walk, team_quality_diff
    )
    after_walk_bat <- if (batting_home) after_walk_home else 1 - after_walk_home
    ibb_gain <- (after_walk_bat - before_bat) +
      as.numeric(ibb_probs[, EVENT_LEVELS, drop = FALSE] %*%
                   ibb_values[EVENT_LEVELS])
  }
  # Put both alternatives on the fielding team's WPA scale. Positive IBB
  # advantage means the walk improves the fielding team's win probability.
  fielding_pitch_gain <- -pitch_gain
  fielding_ibb_gain <- -ibb_gain
  fielding_delta <- fielding_ibb_gain - fielding_pitch_gain
  delta_sd <- stats::sd(fielding_delta)
  if (!is.finite(delta_sd) || delta_sd < 1e-10) {
    warning(
      "Decision interval collapsed to approximately zero width. Inspect ",
      "state_event_wpa() values and the sampled decision draws.",
      call. = FALSE
    )
  }
  data.frame(
    batter_id = as.character(batter_id), on_deck_id = as.character(on_deck_id),
    pitcher_id = as.character(pitcher_id),
    pitch_to_wpa_added = mean(fielding_pitch_gain),
    ibb_wpa_added = mean(fielding_ibb_gain),
    ibb_advantage = mean(fielding_delta),
    lower_95 = unname(stats::quantile(fielding_delta, 0.025)),
    upper_95 = unname(stats::quantile(fielding_delta, 0.975)),
    decision_draw_sd = delta_sd,
    batter_history_pa = current_hitter$history_pa,
    batter_effective_weighted_pa = current_hitter$effective_n,
    pitcher_history_bf = pitcher_now$history_pa,
    pitcher_effective_weighted_bf = pitcher_now$effective_n,
    window_pa = window_pa, same_hand_multiplier = same_hand_multiplier,
    decision_perspective = "fielding team",
    interval_scope = "Dirichlet outcome-rate uncertainty; WP table and transition uncertainty omitted"
  )
}

# Reconstruct the deterministic base advancement for a walk. Bases use bits:
# 1=first, 2=second, 4=third. Returns updated bases and runs forced in.
walk_transition <- function(bases) {
  on1 <- bitwAnd(bases, 1L) > 0L
  on2 <- bitwAnd(bases, 2L) > 0L
  on3 <- bitwAnd(bases, 4L) > 0L
  runs <- as.integer(on1 && on2 && on3)
  new_bases <- bases
  if (on3 && on2 && on1) {
    new_bases <- 7L
  } else {
    if (on1 && on2) new_bases <- bitwOr(new_bases, 4L)
    if (on1) new_bases <- bitwOr(new_bases, 2L)
    new_bases <- bitwOr(new_bases, 1L)
  }
  list(bases = new_bases, runs = runs)
}

# Keep observed transition samples so each possible PA result can be replayed
# in the decision's actual inning, score, and base/out state.
make_transition_values <- function(train_pa) {
  train_pa |>
    dplyr::ungroup() |>
    dplyr::filter(event %in% EVENT_LEVELS,
                  bases_before %in% 0:7, outs_before %in% 0:2) |>
    dplyr::count(
      bases_before, outs_before, event, runs_scored, outs_on_play,
      bases_after, name = "transition_n"
    )
}

terminal_home_wp <- function(inning, half, outs_total, home_score, away_score) {
  if (half == "bottom" && inning >= 9L && home_score > away_score) return(1)
  if (outs_total >= 3L && inning >= 9L) {
    if (half == "top" && home_score > away_score) return(1)
    if (half == "bottom" && home_score != away_score) {
      return(as.numeric(home_score > away_score))
    }
  }
  NA_real_
}

wp_after_pa_transition <- function(wp_model, inning, half, outs, bases,
                                   home_score, away_score, transition,
                                   team_quality_diff = 0) {
  batting_home <- half == "bottom"
  hs <- home_score + if (batting_home) transition$runs_scored else 0L
  as <- away_score + if (!batting_home) transition$runs_scored else 0L
  outs_total <- outs + transition$outs_on_play
  terminal <- terminal_home_wp(inning, half, outs_total, hs, as)
  if (!is.na(terminal)) return(terminal)

  if (outs_total >= 3L) {
    if (half == "top") {
      next_half <- "bottom"; next_inning <- inning
    } else {
      next_half <- "top"; next_inning <- inning + 1L
    }
    next_outs <- 0L; next_bases <- 0L
  } else {
    next_half <- half; next_inning <- inning
    next_outs <- outs_total; next_bases <- transition$bases_after
  }
  predict_home_wp(wp_model, next_inning, next_half, next_outs, next_bases,
                  hs, as, team_quality_diff)
}

event_transition_wp <- function(wp_model, transitions, event,
                                inning, half, outs, bases,
                                home_score, away_score,
                                team_quality_diff = 0) {
  tr <- transitions |>
    dplyr::filter(bases_before == bases, outs_before == outs,
                  as.character(.data$event) == .env$event)
  # Runner advancement is primarily a function of the starting bases. Pool over
  # outs only when this exact base/out combination has no historical examples.
  if (!nrow(tr)) {
    tr <- transitions |>
      dplyr::filter(bases_before == bases,
                    as.character(.data$event) == .env$event)
  }
  if (!nrow(tr)) {
    stop("No training transitions for ", event, " in base/out state ",
         bases, "/", outs,
         ". This decision state lacks empirical transition support.")
  }
  post_home_wp <- purrr::map_dbl(seq_len(nrow(tr)), function(i) {
    wp_after_pa_transition(
      wp_model, inning, half, outs, bases, home_score, away_score,
      as.list(tr[i, , drop = FALSE]), team_quality_diff
    )
  })
  transition_weights <- if ("transition_n" %in% names(tr)) {
    tr$transition_n
  } else {
    rep(1, nrow(tr))
  }
  home_wp <- stats::weighted.mean(post_home_wp, transition_weights)
  if (half == "bottom") home_wp else 1 - home_wp
}

# Report whether the SportsDataverse state table has an exact cell for the
# post-walk states. These data are aggregated cells rather than play rows.
audit_ibb_state_support <- function(pa, wp_states) {
  state_lookup <- make_sdv_state_lookup(wp_states, unique(wp_states$season))
  walk_states <- pa |>
    dplyr::filter(outs_before %in% 0:2, bases_before %in% 0:7) |>
    dplyr::mutate(
      walk_bases = purrr::map_int(bases_before, ~walk_transition(as.integer(.x))$bases),
      forced_runs = purrr::map_int(bases_before, ~walk_transition(as.integer(.x))$runs),
      walk_home_score = home_score_before +
        ifelse(as.character(half) == "bottom", forced_runs, 0L),
      walk_away_score = away_score_before +
        ifelse(as.character(half) == "top", forced_runs, 0L),
      inning_capped = pmin(as.integer(inning), 9L),
      score_diff_bucket = pmax(-6L, pmin(6L,
        as.integer(walk_home_score - walk_away_score))),
      base_state = purrr::map_chr(walk_bases, bases_to_sdv_state)
    ) |>
    dplyr::distinct(season, inning_capped, half, outs = outs_before,
                    base_state, score_diff_bucket)
  checked <- dplyr::left_join(
    walk_states,
    state_lookup |>
      dplyr::select(inning_capped, half, base_state, outs_start,
                    score_diff_bucket, state_wp),
    by = c("inning_capped", "half", "base_state",
           "outs" = "outs_start", "score_diff_bucket")
  )
  summarize_support <- function(x) {
    x |>
      dplyr::summarise(
        ibb_states = dplyr::n(),
        exact_sdv_cell = sum(is.finite(state_wp)),
        exact_match_pct = 100 * mean(is.finite(state_wp))
      )
  }
  list(
    overall = summarize_support(checked),
    by_season = checked |>
      dplyr::group_by(season) |>
      summarize_support() |>
      dplyr::ungroup()
  )
}

expected_batting_wp_after_pa <- function(probs, wp_model, transitions,
                                          inning, half, outs, bases,
                                          home_score, away_score,
                                          team_quality_diff = 0) {
  event_values <- vapply(EVENT_LEVELS, function(event) {
    event_transition_wp(wp_model, transitions, event, inning, half, outs,
                       bases, home_score, away_score, team_quality_diff)
  }, numeric(1))
  as.numeric(probs[, EVENT_LEVELS, drop = FALSE] %*% event_values[EVENT_LEVELS])
}

# Time-based train/test split. Example: train through 2023, validate on 2024;
# repeat with rolling cutoffs. Do not randomly split PA rows.
split_by_season <- function(pa, train_through, test_season = train_through + 1L) {
  list(
    train = dplyr::filter(pa, season <= train_through),
    test = dplyr::filter(pa, season == test_season)
  )
}

# Compare two one-PA policies on a batting-team WPA scale. The IBB branch first
# applies the forced walk transition, then values the on-deck hitter's PA.
decision_value <- function(pa_model, wp_model, transition_values,
                           batter_id, on_deck_id, pitcher_id,
                           batter_hand, on_deck_hand, pitcher_hand,
                           inning, half, outs, bases,
                           home_score, away_score, season, draws = 500,
                           team_quality_diff = 0) {
  half <- tolower(as.character(half))
  if (!half %in% c("top", "bottom")) stop("half must be 'top' or 'bottom'.")

  current_probs <- outcome_probabilities(
    pa_model, batter_id, pitcher_id, batter_hand, pitcher_hand,
    bases, outs, season, draws
  )
  pitch_after <- expected_batting_wp_after_pa(
    current_probs, wp_model, transition_values,
    inning, half, outs, bases, home_score, away_score, team_quality_diff
  )

  walk <- walk_transition(as.integer(bases))
  batting_home <- half == "bottom"
  hs_after_walk <- home_score + if (batting_home) walk$runs else 0L
  as_after_walk <- away_score + if (!batting_home) walk$runs else 0L
  terminal_after_walk <- terminal_home_wp(
    inning, half, outs, hs_after_walk, as_after_walk
  )

  if (!is.na(terminal_after_walk)) {
    ibb_after <- rep(if (batting_home) terminal_after_walk else 1 - terminal_after_walk,
                     nrow(current_probs))
  } else {
    on_deck_probs <- outcome_probabilities(
      pa_model, on_deck_id, pitcher_id, on_deck_hand, pitcher_hand,
      walk$bases, outs, season, draws
    )
    ibb_after <- expected_batting_wp_after_pa(
      on_deck_probs, wp_model, transition_values,
      inning, half, outs, walk$bases, hs_after_walk, as_after_walk,
      team_quality_diff
    )
  }

  batting_wp_now_home <- predict_home_wp(
    wp_model, inning, half, outs, bases, home_score, away_score,
    team_quality_diff
  )
  batting_wp_now <- if (batting_home) batting_wp_now_home else 1 - batting_wp_now_home
  pitch_added <- pitch_after - batting_wp_now
  ibb_added <- ibb_after - batting_wp_now
  # This decision is made by the fielding team, so positive means the IBB
  # increases fielding-team win probability.
  fielding_ibb_added <- -ibb_added
  fielding_pitch_added <- -pitch_added
  fielding_delta <- fielding_ibb_added - fielding_pitch_added

  data.frame(
    batter_id = as.character(batter_id),
    on_deck_id = as.character(on_deck_id),
    pitcher_id = as.character(pitcher_id),
    ibb_wp_added = mean(fielding_ibb_added),
    pitch_wp_added = mean(fielding_pitch_added),
    ibb_advantage = mean(fielding_delta),
    lower_95 = unname(stats::quantile(fielding_delta, 0.025)),
    upper_95 = unname(stats::quantile(fielding_delta, 0.975)),
    favors = if (mean(fielding_delta) > 0) "Intentional walk" else "Pitch to hitter",
    decision_perspective = "fielding team",
    on_deck_adjustment_included = TRUE,
    interval_scope = paste(
      "PA-outcome posterior only; SportsDataverse lookup, team-rating,",
      "and empirical transition uncertainty omitted"
    )
  )
}

# Example workflow (run in the Console after sourcing this file):
# analysis_data <- prepare_analysis_data(
#   pa_seasons = 2017:2025, wp_seasons = 2015:2025,
#   pa_source = "retrosheet",
#   raw_cache_dir = "data/raw_mlb_pbp",
#   retrosheet_cache_dir = "data/retrosheet_raw",
#   rating_half_life = 90, season_carryover = 0.5
# ) # downloads each Retrosheet season archive once and caches it locally
# pa <- analysis_data$pa
# wp_states <- analysis_data$wp_states
# audit_ibb_state_support(pa, wp_states)
# wp_check <- fit_wp_validate(pa, wp_states, train_through = 2017,
#                             test_season = 2018)
# wp_check$metrics
# print(wp_check$coefficients)
# For the complete IBB model, cache the requested train and test seasons.
# This example needs PA data through 2023 plus 2024 test PAs; for the intended
# five-season history, cache at least 2019-2024 (and earlier seasons if available).
# validation <- fit_validate(pa, wp_states, train_through = 2023,
#                            test_season = 2024)
# validation$wp_metrics$metrics
# validation$pa_metrics
# result <- decision_value(
#   validation$pa_model, validation$wp_model, validation$transition_values,
#   batter_id = "123456", on_deck_id = "234567", pitcher_id = "345678",
#   batter_hand = "L", on_deck_hand = "R", pitcher_hand = "R",
#   inning = 8, half = "top", outs = 1, bases = 3,
#   home_score = 3, away_score = 4, season = 2024
# )
# plot_decision(result)
# The player-history version needs only the WP layer and observed transitions;
# it does not need the slower brms PA model. Replace IDs/hands with real players.
# train_pa <- dplyr::filter(pa, season <= 2017)
# player_wp_model <- fit_wp_model(train_pa, wp_states)
# player_transitions <- make_transition_values(train_pa)
# player_result <- decision_value_player_weighted(
#   pa, player_wp_model, player_transitions,
#   batter_id = "123456", on_deck_id = "234567", pitcher_id = "345678",
#   batter_hand = "L", on_deck_hand = "R", pitcher_hand = "R",
#   date = as.Date("2018-07-15"), inning = 8, half = "top", outs = 1,
#   bases = 3, home_score = 3, away_score = 4, season = 2018,
#   window_pa = 350, same_hand_multiplier = 2
# )
# player_result
# plot_decision(player_result)

# Evaluate actual held-out game outcomes at the observed PA states. Each game
# has total weight one so extra-inning/long games do not dominate the score.
wp_calibration <- function(model, test_pa, bins = 10L) {
  scored <- attach_sdv_state_wp(test_pa, model$state_lookup) |>
    dplyr::filter(is.finite(state_wp), !is.na(team_quality_diff)) |>
    dplyr::group_by(game_id) |>
    dplyr::mutate(game_weight = 1 / dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      state_logit = stats::qlogis(pmin(0.999, pmax(0.001, state_wp))),
      adjusted_wp = stats::predict(
        model$fit,
        newdata = data.frame(state_logit = state_logit,
                             team_quality_diff = team_quality_diff),
        type = "response"
      ),
      home_win = as.integer(home_win)
    )
  if (!nrow(scored)) stop("No held-out PA states matched the SportsDataverse table.")
  weighted_brier <- function(p) stats::weighted.mean((p - scored$home_win)^2,
                                                       scored$game_weight)
  weighted_log_loss <- function(p) stats::weighted.mean(
    -(scored$home_win * log(pmax(p, 1e-12)) +
        (1 - scored$home_win) * log(pmax(1 - p, 1e-12))),
    scored$game_weight
  )
  scored <- scored |>
    dplyr::mutate(
      baseline_wp = pmin(0.999, pmax(0.001, state_wp)),
      calibration_prediction = adjusted_wp,
      bin = dplyr::ntile(calibration_prediction, bins)
    )
  calibration <- scored |>
    dplyr::group_by(bin) |>
    dplyr::summarise(
      n = dplyr::n(), games = dplyr::n_distinct(game_id),
      mean_predicted = stats::weighted.mean(adjusted_wp, game_weight),
      mean_actual = stats::weighted.mean(home_win, game_weight), .groups = "drop"
    )
  list(
    metrics = tibble::tibble(
      model = c("SportsDataverse state baseline", "State + rolling run differential"),
      brier = c(weighted_brier(scored$baseline_wp), weighted_brier(scored$adjusted_wp)),
      log_loss = c(weighted_log_loss(scored$baseline_wp),
                   weighted_log_loss(scored$adjusted_wp))
    ),
    calibration = calibration,
    scored_rows = scored
  )
}

# Lightweight validation for the SportsDataverse + team-quality WP layer.
# This can be run before compiling/fitting the separate Bayesian PA model.
fit_wp_validate <- function(pa, wp_states, train_through,
                            test_season = train_through + 1L) {
  pa_split <- split_by_season(pa, train_through, test_season)
  if (!nrow(pa_split$train) || !nrow(pa_split$test)) {
    stop("The cached PA data do not contain both requested train and test seasons.")
  }
  model <- fit_wp_model(pa_split$train, wp_states)
  metrics <- wp_calibration(model, pa_split$test)
  list(
    model = model,
    metrics = metrics$metrics,
    calibration = metrics$calibration,
    n_train_games = dplyr::n_distinct(pa_split$train$game_id),
    n_test_games = dplyr::n_distinct(metrics$scored_rows$game_id),
    n_test_states = nrow(metrics$scored_rows),
    coefficients = stats::coef(model$fit),
    train_through = train_through,
    test_season = test_season
  )
}

evaluate_pa_model <- function(model, test_pa, sample_n = 1500L, draws = 200L) {
  set.seed(42)
  if (nrow(test_pa) > sample_n) {
    test_pa <- dplyr::slice_sample(test_pa, n = sample_n)
  }
  batter_levels <- union(levels(model$data$batter_id),
                         as.character(test_pa$batter_id))
  pitcher_levels <- union(levels(model$data$pitcher_id),
                          as.character(test_pa$pitcher_id))
  nd <- test_pa |>
    dplyr::mutate(
      batter_id = factor(as.character(batter_id), levels = batter_levels),
      pitcher_id = factor(as.character(pitcher_id), levels = pitcher_levels),
      batter_hand = factor(as.character(batter_hand), levels = c("L", "R", "S")),
      pitcher_hand = factor(as.character(pitcher_hand), levels = c("L", "R")),
      base_state = factor(bases_before, levels = 0:7),
      outs_state = factor(outs_before, levels = 0:2),
      season_c = season - mean(model$data$season)
    )
  arr <- brms::posterior_epred(
    model, newdata = nd, ndraws = draws,
    allow_new_levels = TRUE, sample_new_levels = "gaussian"
  )
  probs <- apply(arr, c(2, 3), mean)
  if (nrow(nd) == 1L) probs <- matrix(probs, nrow = 1L)
  colnames(probs) <- EVENT_LEVELS
  truth <- match(as.character(nd$event), EVENT_LEVELS)
  chosen <- probs[cbind(seq_len(nrow(probs)), truth)]
  truth_matrix <- matrix(0, nrow = nrow(probs), ncol = length(EVENT_LEVELS))
  truth_matrix[cbind(seq_len(nrow(probs)), truth)] <- 1
  data.frame(
    n = nrow(nd),
    log_loss = -mean(log(pmax(chosen, 1e-12))),
    multiclass_brier = mean(rowSums((probs - truth_matrix)^2)),
    accuracy = mean(max.col(probs) == truth)
  )
}

# Fit both models using past seasons only, then report held-out WP calibration
# and PA-outcome scores. Use multiple rolling cutoffs for a final assessment.
fit_validate <- function(pa, wp_states, train_through = 2023L,
                         test_season = train_through + 1L,
                         chains = 4, iter = 1600, cores = 4) {
  pa_split <- split_by_season(pa, train_through, test_season)
  available_pa_seasons <- sort(unique(as.integer(pa$season)))
  if (!nrow(pa_split$train)) {
    stop("No PA rows are available for training through ", train_through,
         ". Cached PA seasons: ", paste(available_pa_seasons, collapse = ", "),
         call. = FALSE)
  }
  if (!nrow(pa_split$test)) {
    stop("No PA rows are available for test season ", test_season,
         ". Cached PA seasons: ", paste(available_pa_seasons, collapse = ", "),
         ". Add/cache that test season, or choose a test_season present in pa.",
         call. = FALSE)
  }
  if (!any(wp_states$season <= train_through)) {
    stop("SportsDataverse WE table has no seasons at or before train_through = ",
         train_through, call. = FALSE)
  }
  wp_fit <- fit_wp_model(pa_split$train, wp_states)
  pa_fit <- fit_pa_model(pa_split$train, chains = chains, iter = iter, cores = cores)
  transition_values <- make_transition_values(pa_split$train)
  list(
    wp_model = wp_fit,
    pa_model = pa_fit,
    transition_values = transition_values,
    wp_metrics = wp_calibration(wp_fit, pa_split$test),
    pa_metrics = evaluate_pa_model(pa_fit, pa_split$test),
    train_through = train_through,
    test_season = test_season
  )
}

# Visualize the estimate and 95% interval on a number line.
plot_decision <- function(result) {
  ggplot2::ggplot(result, ggplot2::aes(y = 1)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey45") +
    ggplot2::geom_segment(ggplot2::aes(x = lower_95, xend = upper_95,
                                      y = 1, yend = 1), linewidth = 5,
                         color = "#9ecae1", lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = ibb_advantage), size = 4,
                        color = "#08519c") +
    ggplot2::labs(x = "IBB advantage in fielding-team win probability",
                  y = NULL, title = "Intentional walk vs. pitch to hitter",
                  subtitle = "Positive favors the IBB; interval reflects outcome-rate uncertainty only") +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank())
}

# Held-out state-surface calibration against actual home-team game outcomes.
plot_wp_calibration <- function(wp_metrics) {
  calibration <- if (is.list(wp_metrics) &&
                     !is.null(wp_metrics$calibration)) {
    wp_metrics$calibration
  } else {
    wp_metrics
  }
  ggplot2::ggplot(
    calibration,
    ggplot2::aes(x = mean_predicted, y = mean_actual, size = n)
  ) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2,
                         color = "grey45") +
    ggplot2::geom_point(color = "#08519c", alpha = 0.85) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::scale_size_continuous(range = c(2, 7), guide = "none") +
    ggplot2::labs(
      x = "Predicted home win probability",
      y = "Observed home win frequency",
      title = "Held-out calibration against game outcomes"
    ) +
    ggplot2::theme_minimal(base_size = 13)
}

# Pick a held-out PA state and evaluate it with an explicitly supplied on-deck
# hitter. The MLB feed's next chronological PA is not always the on-deck hitter.
sample_decision_result <- function(validation, pa, on_deck_id, on_deck_hand,
                                   row = 1L, season = validation$test_season,
                                   draws = 500L) {
  candidates <- pa |>
    dplyr::filter(
      season == !!season, !is.na(batter_hand), !is.na(pitcher_hand)
    )
  if (nrow(candidates) < row) {
    stop("Not enough eligible plate appearances in the requested test season.")
  }
  r <- candidates[row, , drop = FALSE]
  result <- decision_value(
    validation$pa_model, validation$wp_model,
    validation$transition_values,
    batter_id = as.character(r$batter_id),
    on_deck_id = as.character(on_deck_id),
    pitcher_id = as.character(r$pitcher_id),
    batter_hand = as.character(r$batter_hand),
    on_deck_hand = on_deck_hand,
    pitcher_hand = as.character(r$pitcher_hand),
    inning = r$inning, half = as.character(r$half),
    outs = r$outs_before, bases = r$bases_before,
    home_score = r$home_score_before, away_score = r$away_score_before,
    season = r$season, draws = draws,
    team_quality_diff = r$team_quality_diff
  )
  list(state = r, result = result, plot = plot_decision(result))
}

# Same sample workflow, using rolling player outcome histories and the
# same-handedness weights rather than the categorical brms PA model.
sample_player_weighted_decision_result <- function(
    validation, pa, on_deck_id, on_deck_hand, row = 1L,
    season = validation$test_season, window_pa = 350L,
    same_hand_multiplier = 2, draws = 1000L) {
  candidates <- pa |>
    dplyr::filter(season == !!season, !is.na(batter_hand),
                  !is.na(pitcher_hand), !is.na(date))
  if (nrow(candidates) < row) {
    stop("Not enough eligible plate appearances in the requested season.")
  }
  r <- candidates[row, , drop = FALSE]
  result <- decision_value_player_weighted(
    pa, validation$wp_model, validation$transition_values,
    batter_id = as.character(r$batter_id),
    on_deck_id = as.character(on_deck_id),
    pitcher_id = as.character(r$pitcher_id),
    batter_hand = as.character(r$batter_hand),
    on_deck_hand = on_deck_hand,
    pitcher_hand = as.character(r$pitcher_hand),
    date = as.Date(r$date), inning = r$inning,
    half = as.character(r$half), outs = r$outs_before,
    bases = r$bases_before, home_score = r$home_score_before,
    away_score = r$away_score_before, season = r$season,
    window_pa = window_pa,
    same_hand_multiplier = same_hand_multiplier, draws = draws,
    team_quality_diff = r$team_quality_diff
  )
  list(state = r, result = result, plot = plot_decision(result))
}

# ---- Manager borderline-IBB decision audit ---------------------------------
# Decision edge is the fielding team's expected WPA under the manager's actual
# choice minus expected WPA under the alternative. Positive values mean the
# chosen action was better. The manager rate is the mean edge per borderline
# decision, in win-probability units (multiply by 100 for percentage points).
# It is model-estimated decision quality, not realized/causal WPA.

load_retrosheet_manager_games <- function(cache_dir = "data/retrosheet_raw",
                                           refresh = FALSE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  archive <- file.path(cache_dir, "mgrlogs.zip")
  cache_file <- file.path(cache_dir, "manager_games_all.rds")
  if (file.exists(cache_file) && !refresh) return(readRDS(cache_file))
  if (!file.exists(archive) || refresh) {
    utils::download.file(
      "https://www.retrosheet.org/downloads/mgrlogs.zip", archive,
      mode = "wb", quiet = FALSE
    )
  }
  extracted <- file.path(cache_dir, "manager_logs_extracted")
  dir.create(extracted, recursive = TRUE, showWarnings = FALSE)
  csvs <- list.files(extracted, pattern = "_mlog\\.csv$", full.names = TRUE,
                     recursive = TRUE)
  if (!length(csvs)) {
    utils::unzip(archive, exdir = extracted)
    csvs <- list.files(extracted, pattern = "_mlog\\.csv$", full.names = TRUE,
                       recursive = TRUE)
  }
  if (!length(csvs)) stop("No manager log CSVs found inside ", archive, ".")
  manager_games <- vroom::vroom(
    csvs, delim = ",", col_select = c(gid, team, mgr, stattype, gametype),
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE, show_col_types = FALSE
  ) |>
    dplyr::filter(stattype == "value", gametype == "regular",
                  !is.na(gid), !is.na(team), !is.na(mgr), nzchar(mgr)) |>
    dplyr::distinct(gid, team, .keep_all = TRUE)
  saveRDS(manager_games, cache_file)
  manager_games
}

load_retrosheet_manager_names <- function(cache_dir = "data/retrosheet_raw") {
  archive <- file.path(cache_dir, "biodata.zip")
  if (!file.exists(archive)) {
    try(utils::download.file(
      "https://www.retrosheet.org/downloads/biodata.zip", archive,
      mode = "wb", quiet = TRUE
    ), silent = TRUE)
  }
  if (!file.exists(archive)) return(NULL)
  members <- utils::unzip(archive, list = TRUE)$Name
  member <- members[basename(members) == "managers0.csv"][1]
  if (is.na(member)) return(NULL)
  tryCatch(
    readr::read_csv(unz(archive, member), show_col_types = FALSE,
                    col_types = readr::cols(.default = readr::col_character())) |>
      dplyr::transmute(
        mgr = id,
        manager_name = paste(firstname, lastname)
      ) |>
      dplyr::distinct(mgr, .keep_all = TRUE),
    error = function(e) NULL
  )
}

# Make one row for every plausible IBB decision, retaining actual IBBs and
# pitched-to PAs. The opportunity screen (inning 7+, a runner on 2nd/3rd,
# first base open, score within 3 runs) is set before evaluating the model.
retrosheet_ibb_opportunities <- function(
    seasons = 2018:2025,
    cache_dir = "data/retrosheet_raw",
    manager_games = load_retrosheet_manager_games(cache_dir),
    pa = NULL) {
  if (is.null(pa)) {
    stop("Supply the prepared PA table with `pa` so game-quality ratings can be attached.",
         call. = FALSE)
  }
  download_retrosheet_seasons(seasons, cache_dir)
  raw <- purrr::map_dfr(seasons, function(season) {
    zip_path <- file.path(cache_dir, paste0(season, "plays.zip"))
    csv_member <- paste0(season, "plays.csv")
    readr::read_csv(
      unz(zip_path, csv_member),
      col_select = c(gid, inning, top_bot, vis_home, score_v, score_h,
                     batter, pitcher, bathand, pithand, pa, iw, outs_pre,
                     br1_pre, br2_pre, br3_pre, date, gametype, batteam, pitteam),
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE, progress = FALSE
    ) |>
      dplyr::mutate(season = as.integer(season), raw_order = dplyr::row_number())
  }) |>
    dplyr::filter(gametype == "regular", pa == "1") |>
    dplyr::arrange(season, gid, raw_order) |>
    dplyr::mutate(
      inning = as.integer(inning), top_bot = as.integer(top_bot),
      score_v = as.integer(score_v), score_h = as.integer(score_h),
      outs_before = as.integer(outs_pre),
      date = as.Date(date, format = "%Y%m%d"),
      bases_before = as.integer(!is.na(br1_pre) & nzchar(br1_pre)) +
        2L * as.integer(!is.na(br2_pre) & nzchar(br2_pre)) +
        4L * as.integer(!is.na(br3_pre) & nzchar(br3_pre)),
      half = dplyr::if_else(top_bot == 0L, "top", "bottom"),
      batter_id = paste0("RETRO:", batter),
      pitcher_id = paste0("RETRO:", pitcher),
      batter_hand = dplyr::case_when(
        bathand == "B" & pithand == "R" ~ "L",
        bathand == "B" & pithand == "L" ~ "R",
        TRUE ~ bathand
      ),
      pitcher_hand = pithand,
      ibb_action = iw == "1",
      fielding_margin = dplyr::if_else(
        half == "top", score_h - score_v, score_v - score_h
      ),
      game_id = paste0("RETRO_", gid)
    ) |>
    dplyr::group_by(gid, batteam) |>
    dplyr::mutate(
      on_deck_id = dplyr::lead(paste0("RETRO:", batter)),
      on_deck_raw_hand = dplyr::lead(bathand)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(
      inning >= 7L, outs_before %in% 0:2,
      bitwAnd(bases_before, 1L) == 0L,
      bitwAnd(bases_before, 6L) > 0L,
      abs(fielding_margin) <= 3L,
      !is.na(on_deck_id), !is.na(batter_hand), !is.na(pitcher_hand)
    ) |>
    dplyr::mutate(
      on_deck_hand = dplyr::case_when(
        on_deck_raw_hand == "B" & pitcher_hand == "R" ~ "L",
        on_deck_raw_hand == "B" & pitcher_hand == "L" ~ "R",
        TRUE ~ on_deck_raw_hand
      ),
      home_score_before = score_h,
      away_score_before = score_v,
      decision_id = paste(season, gid, raw_order, sep = "_"),
      decision_state = paste(inning, half, outs_before, bases_before,
                             fielding_margin, sep = ":")
    ) |>
    dplyr::left_join(
      manager_games |>
        dplyr::transmute(gid, pitteam = team, manager_id = mgr),
      by = c("gid", "pitteam")
    ) |>
    dplyr::filter(!is.na(manager_id))
  manager_names_tbl <- load_retrosheet_manager_names(cache_dir)
  if (!is.null(manager_names_tbl)) {
    raw <- dplyr::left_join(raw, manager_names_tbl,
                            by = c("manager_id" = "mgr"))
  }
  if (!"manager_name" %in% base::names(raw)) raw$manager_name <- raw$manager_id
  raw$manager_name[is.na(raw$manager_name)] <- raw$manager_id[is.na(raw$manager_name)]
  game_quality <- pa |>
    dplyr::ungroup() |>
    dplyr::distinct(game_id, .keep_all = TRUE) |>
    dplyr::select(game_id, team_quality_diff)
  raw <- dplyr::left_join(raw, game_quality, by = "game_id")
  raw
}

rank_manager_ibb_decisions <- function(
    pa, wp_states, seasons = 2018:2025,
    cache_dir = "data/retrosheet_raw",
    opportunities = NULL,
    window_pa = 350L, same_hand_multiplier = 2,
    prior_strength = 20, draws = 500L,
    min_borderline_decisions = 25L, bootstrap_reps = 500L,
    checkpoint_every = 50L, refresh_decision_cache = FALSE) {
  if (is.null(opportunities)) {
    managers <- load_retrosheet_manager_games(cache_dir)
    opportunities <- retrosheet_ibb_opportunities(
      seasons, cache_dir = cache_dir, manager_games = managers, pa = pa
    )
  }
  opportunities <- opportunities |>
    dplyr::filter(season %in% seasons)
  if (!nrow(opportunities)) stop("No manager-attributed opportunities found.")

  # Use one prior-season-only WP/transition model per season. The year before
  # the first PA season is intentionally omitted because it lacks prior PA data.
  scoring_seasons <- sort(intersect(unique(opportunities$season),
                                    unique(pa$season) + 1L))
  if (!length(scoring_seasons)) {
    stop("No decision season has at least one prior PA season for training.")
  }
  opportunities <- dplyr::filter(opportunities, season %in% scoring_seasons)
  history_index <- make_player_event_index(pa)
  decision_cache <- file.path(
    cache_dir,
    paste0("manager_decision_values_v1_", min(scoring_seasons), "_",
           max(scoring_seasons), "_w", window_pa, "_h", same_hand_multiplier,
           "_p", prior_strength, "_d", draws, ".rds")
  )
  scored <- if (file.exists(decision_cache) && !refresh_decision_cache) {
    readRDS(decision_cache)
  } else {
    tibble::tibble()
  }
  done <- unique(scored$decision_id)
  set.seed(20261123)

  for (season_now in scoring_seasons) {
    todo <- opportunities |>
      dplyr::filter(season == season_now, !decision_id %in% done)
    if (!nrow(todo)) next
    train_pa <- pa |> dplyr::filter(season < season_now)
    if (nrow(train_pa) < 1000L) next
    wp_model <- fit_wp_model(train_pa, wp_states)
    transitions <- make_transition_values(train_pa)
    # These memo tables are bounded to one season's candidates, avoiding
    # repeated posterior sampling for the same player/context and repeated
    # event-WPA transitions for identical states.
    posterior_cache <- new.env(hash = TRUE, parent = emptyenv())
    state_value_cache <- new.env(hash = TRUE, parent = emptyenv())
    message("Scoring ", nrow(todo), " candidate decisions in ", season_now,
            " using PA/WP data through ", max(train_pa$season), ".")
    season_rows <- vector("list", nrow(todo))
    for (i in seq_len(nrow(todo))) {
      z <- todo[i, , drop = FALSE]
      quality_diff <- if ("team_quality_diff" %in% base::names(z) &&
                          is.finite(z$team_quality_diff[[1]])) {
        z$team_quality_diff[[1]]
      } else 0
      estimate <- tryCatch(
        decision_value_player_weighted(
          pa, wp_model, transitions,
          batter_id = z$batter_id, on_deck_id = z$on_deck_id,
          pitcher_id = z$pitcher_id,
          batter_hand = z$batter_hand, on_deck_hand = z$on_deck_hand,
          pitcher_hand = z$pitcher_hand, date = z$date,
          inning = z$inning, half = z$half, outs = z$outs_before,
          bases = z$bases_before, home_score = z$home_score_before,
          away_score = z$away_score_before, season = season_now,
          window_pa = window_pa,
          same_hand_multiplier = same_hand_multiplier,
          prior_strength = prior_strength, draws = draws,
          team_quality_diff = quality_diff,
          history_index = history_index,
          league_index = history_index,
          posterior_cache = posterior_cache,
          state_value_cache = state_value_cache
        ),
        error = function(e) NULL
      )
      if (is.null(estimate)) {
        season_rows[[i]] <- tibble::tibble(
          decision_id = z$decision_id, scored = FALSE
        )
      } else {
        season_rows[[i]] <- tibble::tibble(
          decision_id = z$decision_id,
          ibb_advantage = estimate$ibb_advantage,
          lower_95 = estimate$lower_95, upper_95 = estimate$upper_95,
          scored = TRUE
        )
      }
      if (i %% checkpoint_every == 0L || i == nrow(todo)) {
        partial <- dplyr::bind_rows(season_rows[seq_len(i)])
        scored <- dplyr::bind_rows(scored, partial) |>
          dplyr::distinct(decision_id, .keep_all = TRUE)
        saveRDS(scored, decision_cache)
        message("Scored/cached ", i, " of ", nrow(todo),
                " candidate decisions for ", season_now, ".")
      }
    }
    done <- unique(scored$decision_id)
  }

  scored_opportunities <- opportunities |>
    dplyr::left_join(scored, by = "decision_id") |>
    dplyr::filter(scored %in% TRUE) |>
    dplyr::mutate(
      borderline = lower_95 <= 0 & upper_95 >= 0,
      decision_wpa_edge = dplyr::if_else(
        ibb_action, ibb_advantage, -ibb_advantage
      )
    )
  borderline <- scored_opportunities |> dplyr::filter(borderline)
  if (!nrow(borderline)) {
    stop("No scored opportunity had a 95% interval spanning zero. Check model support and selection criteria.")
  }
  by_manager <- borderline |>
    dplyr::group_by(manager_id, manager_name) |>
    dplyr::summarise(
      borderline_decisions = dplyr::n(),
      ibb_decisions = sum(ibb_action),
      pitch_decisions = sum(!ibb_action),
      ibb_rate = mean(ibb_action),
      wpa_per_decision = mean(decision_wpa_edge),
      wpa_per_100_decisions = 100 * wpa_per_decision,
      mean_predicted_ibb_advantage = mean(ibb_advantage),
      .groups = "drop"
    )
  game_groups <- split(borderline, borderline$manager_id)
  bootstrap <- purrr::map_dfr(names(game_groups), function(mid) {
    x <- game_groups[[mid]]
    game <- x |>
      dplyr::group_by(game_id) |>
      dplyr::summarise(total_edge = sum(decision_wpa_edge), n = dplyr::n(),
                       .groups = "drop")
    if (nrow(game) < 2L || bootstrap_reps < 1L) {
      limits <- c(NA_real_, NA_real_)
    } else {
      draws_boot <- replicate(bootstrap_reps, {
        sample_rows <- sample.int(nrow(game), nrow(game), replace = TRUE)
        sum(game$total_edge[sample_rows]) / sum(game$n[sample_rows])
      })
      limits <- unname(stats::quantile(draws_boot, c(0.025, 0.975), na.rm = TRUE))
    }
    tibble::tibble(manager_id = mid, lower_95_cluster = limits[1],
                   upper_95_cluster = limits[2])
  })
  rank_numbers <- by_manager |>
    dplyr::filter(borderline_decisions >= min_borderline_decisions) |>
    dplyr::arrange(dplyr::desc(wpa_per_decision)) |>
    dplyr::mutate(rank = dplyr::row_number()) |>
    dplyr::select(manager_id, rank)
  ranking <- by_manager |>
    dplyr::left_join(bootstrap, by = "manager_id") |>
    dplyr::left_join(rank_numbers, by = "manager_id") |>
    dplyr::arrange(is.na(rank), rank, dplyr::desc(wpa_per_decision))
  list(
    ranking = ranking,
    borderline_decisions = borderline,
    all_scored_opportunities = scored_opportunities,
    scoring_seasons = scoring_seasons,
    metric_definition = paste(
      "Mean fielding-team expected WPA under the recorded action minus",
      "expected WPA under the alternative, among pre-screened opportunities",
      "whose outcome-rate 95% interval crosses zero. Positive is better."
    ),
    eligibility_rule = paste(
      "Regular season; inning 7+; 0-2 outs; first base open; runner on 2nd/3rd;",
      "fielding-team score margin within 3 runs."
    ),
    cache_file = decision_cache
  )
}

# Optional example. Set RUN_MANAGER_EXAMPLE=true in the environment to run it
# when sourcing this file; otherwise sourcing only defines functions/constants.
if (identical(Sys.getenv("RUN_MANAGER_EXAMPLE"), "true")) {
  manager_eval <- rank_manager_ibb_decisions(
    pa = analysis_data$pa,
    wp_states = analysis_data$wp_states,
    seasons = 2018:2025,
    draws = 500,
    min_borderline_decisions = 25
  )
  print(manager_eval$ranking, n = Inf)
  View(manager_eval$borderline_decisions)
}



