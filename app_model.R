# Runtime-only model functions used by app.R.
# Keep aligned with the corresponding functions in iw_decision_model.R.
EVENT_LEVELS <- c("BB_HBP", "K", "OUT", "1B", "2B", "3B", "HR")

fit_wp_model <- function(train_pa, wp_states) {
    train_seasons <- sort(unique(as.integer(train_pa$season)))
    state_lookup <- make_sdv_state_lookup(wp_states, seasons = wp_states$season[wp_states$season <= max(train_seasons)])
    fit_data <- dplyr::mutate(dplyr::ungroup(dplyr::mutate(dplyr::group_by(dplyr::filter(attach_sdv_state_wp(train_pa, state_lookup), 
        is.finite(state_wp), !is.na(team_quality_diff)), game_id), game_weight = 1/dplyr::n())), state_logit = stats::qlogis(pmin(0.999, 
        pmax(0.001, state_wp))), home_win = as.integer(home_win))
    if (nrow(fit_data) < 1000L) {
        stop("Too few matched training PA states to fit the adjusted SportsDataverse model.")
    }
    fit <- stats::glm(home_win ~ state_logit + team_quality_diff, data = fit_data, family = stats::quasibinomial(), weights = game_weight)
    structure(list(fit = fit, state_lookup = state_lookup, train_seasons = train_seasons), class = "sdv_adjusted_wp")
}

make_transition_values <- function(train_pa) {
    dplyr::count(dplyr::filter(dplyr::ungroup(train_pa), event %in% EVENT_LEVELS, bases_before %in% 0:7, outs_before %in% 
        0:2), bases_before, outs_before, event, runs_scored, outs_on_play, bases_after, name = "transition_n")
}

decision_value_player_weighted <- function(pa, wp_model, transition_values, batter_id, on_deck_id, pitcher_id, batter_hand, 
    on_deck_hand, pitcher_hand, date, inning, half, outs, bases, home_score, away_score, season, window_pa = 350L, same_hand_multiplier = 2, 
    prior_strength = 20, draws = 1000L, team_quality_diff = 0) {
    half <- tolower(as.character(half))
    draw_dist <- function(id, role, bh, ph, b, o) {
        player_event_posterior(pa, id, role, date, bh, ph, b, o, window_pa, same_hand_multiplier, prior_strength, draws)
    }
    current_hitter <- draw_dist(batter_id, "batter", batter_hand, pitcher_hand, bases, outs)
    pitcher_now <- draw_dist(pitcher_id, "pitcher", batter_hand, pitcher_hand, bases, outs)
    on_deck_after_walk <- walk_transition(as.integer(bases))
    hs_walk <- home_score + if (half == "bottom") 
        on_deck_after_walk$runs
    else 0L
    as_walk <- away_score + if (half == "top") 
        on_deck_after_walk$runs
    else 0L
    on_deck <- draw_dist(on_deck_id, "batter", on_deck_hand, pitcher_hand, on_deck_after_walk$bases, outs)
    pitcher_on_deck <- draw_dist(pitcher_id, "pitcher", on_deck_hand, pitcher_hand, on_deck_after_walk$bases, outs)
    league_probs <- current_hitter$league_probs
    pitch_probs <- combine_matchup_event_probs(current_hitter, pitcher_now, league_probs)
    ibb_probs <- combine_matchup_event_probs(on_deck, pitcher_on_deck, on_deck$league_probs)
    pitch_values <- state_event_wpa(wp_model, transition_values, inning, half, outs, bases, home_score, away_score, team_quality_diff)
    pitch_gain <- as.numeric(pitch_probs[, EVENT_LEVELS, drop = FALSE] %*% pitch_values[EVENT_LEVELS])
    walk_terminal <- terminal_home_wp(inning, half, outs, hs_walk, as_walk)
    if (!is.na(walk_terminal)) {
        batting_home <- half == "bottom"
        ibb_gain <- rep(if (batting_home) walk_terminal else 1 - walk_terminal, draws)
        base_home <- predict_home_wp(wp_model, inning, half, outs, bases, home_score, away_score, team_quality_diff)
        base_bat <- if (batting_home) 
            base_home
        else 1 - base_home
        ibb_gain <- ibb_gain - base_bat
    }
    else {
        ibb_values <- state_event_wpa(wp_model, transition_values, inning, half, outs, on_deck_after_walk$bases, hs_walk, 
            as_walk, team_quality_diff)
        before_home <- predict_home_wp(wp_model, inning, half, outs, bases, home_score, away_score, team_quality_diff)
        batting_home <- half == "bottom"
        before_bat <- if (batting_home) 
            before_home
        else 1 - before_home
        after_walk_home <- predict_home_wp(wp_model, inning, half, outs, on_deck_after_walk$bases, hs_walk, as_walk, team_quality_diff)
        after_walk_bat <- if (batting_home) 
            after_walk_home
        else 1 - after_walk_home
        ibb_gain <- (after_walk_bat - before_bat) + as.numeric(ibb_probs[, EVENT_LEVELS, drop = FALSE] %*% ibb_values[EVENT_LEVELS])
    }
    fielding_pitch_gain <- -pitch_gain
    fielding_ibb_gain <- -ibb_gain
    fielding_delta <- fielding_ibb_gain - fielding_pitch_gain
    delta_sd <- stats::sd(fielding_delta)
    if (!is.finite(delta_sd) || delta_sd < 1e-10) {
        warning("Decision interval collapsed to approximately zero width. Inspect ", "state_event_wpa() values and the sampled decision draws.", 
            call. = FALSE)
    }
    data.frame(batter_id = as.character(batter_id), on_deck_id = as.character(on_deck_id), pitcher_id = as.character(pitcher_id), 
        pitch_to_wpa_added = mean(fielding_pitch_gain), ibb_wpa_added = mean(fielding_ibb_gain), ibb_advantage = mean(fielding_delta), 
        lower_95 = unname(stats::quantile(fielding_delta, 0.025)), upper_95 = unname(stats::quantile(fielding_delta, 0.975)), 
        decision_draw_sd = delta_sd, batter_history_pa = current_hitter$history_pa, batter_effective_weighted_pa = current_hitter$effective_n, 
        pitcher_history_bf = pitcher_now$history_pa, pitcher_effective_weighted_bf = pitcher_now$effective_n, window_pa = window_pa, 
        same_hand_multiplier = same_hand_multiplier, decision_perspective = "fielding team", interval_scope = "Dirichlet outcome-rate uncertainty; WP table and transition uncertainty omitted")
}

lookup_team_quality_diff <- function(game_ratings, home_team_id, away_team_id, game_date, game_number = 1L) {
    histories <- dplyr::bind_rows(dplyr::transmute(game_ratings, team_id = home_team_id, game_date, game_number, quality_post = home_quality_post), 
        dplyr::transmute(game_ratings, team_id = away_team_id, game_date, game_number, quality_post = away_quality_post))
    target_date <- as.Date(game_date)
    latest <- function(team_id) {
        target_team <- as.character(team_id)
        target_game_number <- as.integer(game_number)
        x <- dplyr::slice_tail(dplyr::arrange(dplyr::filter(histories, .data$team_id == .env$target_team, game_date < target_date | 
            (game_date == target_date & game_number < .env$target_game_number)), game_date, game_number), n = 1L)
        if (!nrow(x)) 
            return(0)
        x$quality_post[[1]]
    }
    home_quality <- latest(home_team_id)
    away_quality <- latest(away_team_id)
    tibble::tibble(home_team_id = as.character(home_team_id), away_team_id = as.character(away_team_id), home_quality = home_quality, 
        away_quality = away_quality, team_quality_diff = home_quality - away_quality)
}

plot_decision <- function(result) {
    ggplot2::ggplot(result, ggplot2::aes(y = 1)) + ggplot2::geom_vline(xintercept = 0, linetype = 2, color = "grey45") + 
        ggplot2::geom_segment(ggplot2::aes(x = lower_95, xend = upper_95, y = 1, yend = 1), linewidth = 5, color = "#9ecae1", 
            lineend = "round") + ggplot2::geom_point(ggplot2::aes(x = ibb_advantage), size = 4, color = "#08519c") + ggplot2::labs(x = "IBB advantage in fielding-team win probability", 
        y = NULL, title = "Intentional walk vs. pitch to hitter", subtitle = "Positive favors the IBB; interval reflects outcome-rate uncertainty only") + 
        ggplot2::theme_minimal(base_size = 13) + ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
}

make_sdv_state_lookup <- function(we, seasons) {
    dplyr::summarise(dplyr::group_by(dplyr::filter(we, season %in% seasons, n > 0), inning_capped, half, base_state, outs_start, 
        score_diff_bucket), state_n = sum(n), state_wp = stats::weighted.mean(home_win_exp, n), .groups = "drop")
}

attach_sdv_state_wp <- function(pa, state_lookup) {
    dplyr::left_join(dplyr::mutate(pa, inning_capped = pmin(as.integer(inning), 9L), half = tolower(as.character(half)), 
        base_state_sdv = bases_to_sdv_state(bases_before), score_diff_bucket = pmax(-6L, pmin(6L, as.integer(home_score_before - 
            away_score_before)))), state_lookup, by = c("inning_capped", "half", base_state_sdv = "base_state", outs_before = "outs_start", 
        score_diff_bucket = "score_diff_bucket"))
}

player_event_posterior <- function(pa, player_id, role = c("batter", "pitcher"), as_of, batter_hand, pitcher_hand, bases, 
    outs, window_pa = 350L, same_hand_multiplier = 2, prior_strength = 20, draws = 1000L) {
    role <- match.arg(role)
    as_of <- as.Date(as_of)
    if (is.na(as_of)) 
        stop("as_of must be a valid date.")
    if (!is.finite(same_hand_multiplier) || same_hand_multiplier < 1) {
        stop("same_hand_multiplier must be at least 1.")
    }
    id_col <- if (role == "batter") 
        "batter_id"
    else "pitcher_id"
    target_hand <- if (role == "batter") 
        pitcher_hand
    else batter_hand
    own_hand <- if (role == "batter") 
        batter_hand
    else pitcher_hand
    own_hand_col <- if (role == "batter") 
        "batter_hand"
    else "pitcher_hand"
    history <- dplyr::slice_head(dplyr::arrange(dplyr::filter(dplyr::ungroup(pa), as.character(.data[[id_col]]) == as.character(player_id), 
        date < as_of, as.character(event) %in% EVENT_LEVELS, as.character(.data[[own_hand_col]]) == as.character(own_hand), 
        !is.na(.data[[if (role == "batter") "pitcher_hand" else "batter_hand"]])), dplyr::desc(date)), n = as.integer(window_pa))
    hand_col <- if (role == "batter") 
        "pitcher_hand"
    else "batter_hand"
    history$hand_weight <- ifelse(as.character(history[[hand_col]]) == as.character(target_hand), same_hand_multiplier, 1)
    weighted_counts <- vapply(EVENT_LEVELS, function(e) {
        sum(history$hand_weight[as.character(history$event) == e])
    }, numeric(1))
    bh <- as.character(batter_hand)
    ph <- as.character(pitcher_hand)
    league <- dplyr::filter(dplyr::ungroup(pa), date < as_of, as.character(event) %in% EVENT_LEVELS, as.character(.data$batter_hand) == 
        bh, as.character(.data$pitcher_hand) == ph)
    league_state <- dplyr::filter(league, bases_before == bases, outs_before == outs)
    if (nrow(league_state)) 
        league <- league_state
    league_counts <- vapply(EVENT_LEVELS, function(e) {
        sum(as.character(league$event) == e)
    }, numeric(1))
    if (sum(league_counts) == 0) {
        league_counts[] <- 1
    }
    league_probs <- league_counts/sum(league_counts)
    alpha <- weighted_counts + prior_strength * league_probs
    posterior <- vapply(alpha, function(a) stats::rgamma(draws, shape = a), numeric(draws))
    posterior <- posterior/rowSums(posterior)
    colnames(posterior) <- EVENT_LEVELS
    effective_n <- if (sum(history$hand_weight^2) > 0) {
        sum(history$hand_weight)^2/sum(history$hand_weight^2)
    }
    else 0
    list(probs = posterior, league_probs = league_probs, weighted_counts = weighted_counts, effective_n = effective_n, history_pa = nrow(history), 
        same_hand_multiplier = same_hand_multiplier, role = role, player_id = as.character(player_id))
}

walk_transition <- function(bases) {
    on1 <- bitwAnd(bases, 1L) > 0L
    on2 <- bitwAnd(bases, 2L) > 0L
    on3 <- bitwAnd(bases, 4L) > 0L
    runs <- as.integer(on1 && on2 && on3)
    new_bases <- bases
    if (on3 && on2 && on1) {
        new_bases <- 7L
    }
    else {
        if (on1 && on2) 
            new_bases <- bitwOr(new_bases, 4L)
        if (on1) 
            new_bases <- bitwOr(new_bases, 2L)
        new_bases <- bitwOr(new_bases, 1L)
    }
    list(bases = new_bases, runs = runs)
}

combine_matchup_event_probs <- function(hitter, pitcher, league_probs) {
    h <- hitter$probs[, EVENT_LEVELS, drop = FALSE]
    p <- pitcher$probs[, EVENT_LEVELS, drop = FALSE]
    base <- pmax(as.numeric(league_probs[EVENT_LEVELS]), 1e-06)
    q <- h * p/matrix(base, nrow = nrow(h), ncol = length(base), byrow = TRUE)
    q <- q/rowSums(q)
    colnames(q) <- EVENT_LEVELS
    q
}

state_event_wpa <- function(wp_model, transitions, inning, half, outs, bases, home_score, away_score, team_quality_diff = 0) {
    batting_home <- tolower(as.character(half)) == "bottom"
    before_home <- predict_home_wp(wp_model, inning, half, outs, bases, home_score, away_score, team_quality_diff)
    before_batting <- if (batting_home) 
        before_home
    else 1 - before_home
    after <- vapply(EVENT_LEVELS, function(event) {
        event_transition_wp(wp_model, transitions, event, inning, half, outs, bases, home_score, away_score, team_quality_diff)
    }, numeric(1))
    after - before_batting
}

terminal_home_wp <- function(inning, half, outs_total, home_score, away_score) {
    if (half == "bottom" && inning >= 9L && home_score > away_score) 
        return(1)
    if (outs_total >= 3L && inning >= 9L) {
        if (half == "top" && home_score > away_score) 
            return(1)
        if (half == "bottom" && home_score != away_score) {
            return(as.numeric(home_score > away_score))
        }
    }
    NA_real_
}

predict_home_wp <- function(model, inning, half, outs, bases, home_score, away_score, team_quality_diff = 0) {
    base_wp <- lookup_sdv_state_wp(model, inning, half, outs, bases, home_score, away_score)
    state_logit <- stats::qlogis(pmin(0.999, pmax(0.001, base_wp)))
    coefficients <- model$fit$coefficients
    linear_predictor <- coefficients[["(Intercept)"]] + coefficients[["state_logit"]] * state_logit + coefficients[["team_quality_diff"]] * as.numeric(team_quality_diff)
    as.numeric(stats::plogis(linear_predictor))
}

bases_to_sdv_state <- function(bases) {
    paste0(ifelse(bitwAnd(as.integer(bases), 1L) > 0L, "1", "_"), ifelse(bitwAnd(as.integer(bases), 2L) > 0L, "2", "_"), 
        ifelse(bitwAnd(as.integer(bases), 4L) > 0L, "3", "_"))
}

event_transition_wp <- function(wp_model, transitions, event, inning, half, outs, bases, home_score, away_score, team_quality_diff = 0) {
    tr <- dplyr::filter(transitions, bases_before == bases, outs_before == outs, as.character(.data$event) == .env$event)
    if (!nrow(tr)) {
        tr <- dplyr::filter(transitions, bases_before == bases, as.character(.data$event) == .env$event)
    }
    if (!nrow(tr)) {
        stop("No training transitions for ", event, " in base/out state ", bases, "/", outs, ". This decision state lacks empirical transition support.")
    }
    post_home_wp <- purrr::map_dbl(seq_len(nrow(tr)), function(i) {
        wp_after_pa_transition(wp_model, inning, half, outs, bases, home_score, away_score, as.list(tr[i, , drop = FALSE]), 
            team_quality_diff)
    })
    transition_weights <- if ("transition_n" %in% names(tr)) {
        tr$transition_n
    }
    else {
        rep(1, nrow(tr))
    }
    home_wp <- stats::weighted.mean(post_home_wp, transition_weights)
    if (half == "bottom") 
        home_wp
    else 1 - home_wp
}

lookup_sdv_state_wp <- function(model, inning, half, outs, bases, home_score, away_score) {
    key <- data.frame(inning_capped = min(as.integer(inning), 9L), half = tolower(as.character(half)), base_state = bases_to_sdv_state(as.integer(bases)), 
        outs_start = as.integer(outs), score_diff_bucket = max(-6L, min(6L, as.integer(home_score - away_score))))
    row <- dplyr::left_join(key, model$state_lookup, by = c("inning_capped", "half", "base_state", "outs_start", "score_diff_bucket"))
    if (!nrow(row) || !is.finite(row$state_wp[1])) {
        stop("No SportsDataverse state value for the requested state.")
    }
    row$state_wp[1]
}

wp_after_pa_transition <- function(wp_model, inning, half, outs, bases, home_score, away_score, transition, team_quality_diff = 0) {
    batting_home <- half == "bottom"
    hs <- home_score + if (batting_home) 
        transition$runs_scored
    else 0L
    as <- away_score + if (!batting_home) 
        transition$runs_scored
    else 0L
    outs_total <- outs + transition$outs_on_play
    terminal <- terminal_home_wp(inning, half, outs_total, hs, as)
    if (!is.na(terminal)) 
        return(terminal)
    if (outs_total >= 3L) {
        if (half == "top") {
            next_half <- "bottom"
            next_inning <- inning
        }
        else {
            next_half <- "top"
            next_inning <- inning + 1L
        }
        next_outs <- 0L
        next_bases <- 0L
    }
    else {
        next_half <- half
        next_inning <- inning
        next_outs <- outs_total
        next_bases <- transition$bases_after
    }
    predict_home_wp(wp_model, next_inning, next_half, next_outs, next_bases, hs, as, team_quality_diff)
}
