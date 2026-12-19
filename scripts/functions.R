predict_normalized <- function(models_list, newdata) {
  # Predict raw probabilities across all models in the list
  raw_preds <- map_dfc(names(models_list), function(name) {
    mod <- models_list[[name]]
    p_vals <- tryCatch({
      predict(mod, newdata = newdata, type = "response", allow.new.levels = TRUE)
    }, error = function(e) {
      predict(mod, newdata = newdata, type = "response", re.form = NA)
    })
    tibble(!!name := as.numeric(p_vals))
  })
  
  # Normalize row-wise so probabilities sum to 1.0
  row_sums <- rowSums(raw_preds)
  row_sums[row_sums == 0] <- 1 # Prevent division by zero
  
  norm_preds <- raw_preds |> 
    mutate(across(everything(), ~ .x / row_sums))
  
  return(norm_preds)
}

build_matchup_cache <- function(
    pitcher_id,
    lineup_batter_ids,
    pitch_choice_models,
    stage1_models,
    stage2_models,
    ref_data,
    common_pitches,
    baseline = FALSE
) {
  re_spec   <- if (baseline) NA else NULL
  allow_new <- !baseline
  
  # Pitch Choice Grid
  pitch_grid <- expand_grid(
    count_state = count_states,
    pitcher     = pitcher_id
  ) |>
    mutate(
      count_state = factor(count_state, levels = count_states),
      pitcher     = factor(pitcher)
    )
  
  raw_pitch_preds <- map_dfc(names(pitch_choice_models), function(pt) {
    mod <- pitch_choice_models[[pt]]
    preds <- if (inherits(mod, "glmmTMB")) {
      predict(mod, newdata = pitch_grid, type = "response", re.form = re_spec, allow.new.levels = allow_new)
    } else {
      predict(mod, newdata = pitch_grid, type = "response")
    }
    tibble(!!pt := as.numeric(preds))
  })
  
  # Mask to pitcher's personal arsenal when not a league baseline
  if (!baseline) {
    thrown_pitches <- ref_data |>
      filter(pitcher == pitcher_id) |>
      pull(pitch_type) |>
      unique()
    
    raw_pitch_preds <- raw_pitch_preds |>
      mutate(across(everything(), ~ ifelse(cur_column() %in% thrown_pitches, .x, 0)))
  }
  
  pitch_choice_df <- bind_cols(pitch_grid, raw_pitch_preds) |>
    pivot_longer(cols = all_of(names(pitch_choice_models)), names_to = "pitch_type", values_to = "raw_prob") |>
    group_by(count_state, pitcher) |>
    mutate(prob = raw_prob / sum(raw_prob)) |>
    ungroup() |>
    select(count_state, pitcher, pitch_type, prob)
  
  # Stage 1 & Stage 2 Outcome Grid
  stage1_grid <- expand_grid(
    count_state = count_states,
    pitch_type  = common_pitches,
    pitcher     = pitcher_id,
    batter      = unique(lineup_batter_ids)
  ) |>
    mutate(
      count_state = factor(count_state, levels = count_states),
      pitch_type  = factor(pitch_type, levels = common_pitches),
      pitcher     = factor(pitcher),
      batter      = factor(batter)
    )
  
  raw_s1 <- map_dfc(names(stage1_models), function(m) {
    preds <- predict(
      stage1_models[[m]],
      newdata = stage1_grid,
      type = "response",
      re.form = re_spec,
      allow.new.levels = allow_new
    )
    tibble(!!m := as.numeric(preds))
  })
  
  raw_s2 <- map_dfc(names(stage2_models), function(m) {
    preds <- predict(
      stage2_models[[m]],
      newdata = stage1_grid,
      type = "response",
      re.form = re_spec,
      allow.new.levels = allow_new
    )
    tibble(!!m := as.numeric(preds))
  })
  
  list(
    pitch_choice = pitch_choice_df,
    stage1       = bind_cols(stage1_grid, raw_s1),
    stage2       = bind_cols(stage1_grid, raw_s2)
  )
}

simulate_at_bat <- function(cache, common_pitches, batter_id) {
  balls <- 0
  strikes <- 0
  pitch_sequence <- list()
  pitch_num <- 1
  
  # Available pitch names present in the pitch cache
  cache_pitch_cols <- colnames(cache$pitch)[colnames(cache$pitch) %in% common_pitches]
  if (length(cache_pitch_cols) == 0) cache_pitch_cols <- common_pitches
  
  stage1_list <- c("ball", "called_strike", "whiff", "foul", "in_play")
  stage2_list <- c("single", "double", "triple", "home_run", "field_out")
  
  while (TRUE) {
    count_str <- paste0(balls, "-", strikes)
    
    # Sample Pitch Choice
    row_match <- cache$pitch |> 
      filter(count_state == count_str)
    
    valid_cols <- intersect(cache_pitch_cols, colnames(row_match))
    
    if (nrow(row_match) > 0 && length(valid_cols) > 0) {
      raw_pitch_probs <- as.numeric(row_match[1, valid_cols])
      names(raw_pitch_probs) <- valid_cols
    } else {
      raw_pitch_probs <- numeric(0)
    }
    
    if (length(raw_pitch_probs) == 0 || any(is.na(raw_pitch_probs)) || sum(raw_pitch_probs) == 0) {
      pitch_probs <- rep(1 / length(common_pitches), length(common_pitches))
      names(pitch_probs) <- common_pitches
    } else {
      pitch_probs <- raw_pitch_probs / sum(raw_pitch_probs)
    }
    
    curr_pitch <- sample(names(pitch_probs), size = 1, prob = pitch_probs)
    
    # Pitch Result
    s1_match <- cache$stage1 |> 
      filter(count_state == count_str, pitch_type == curr_pitch, 
             as.character(batter) == as.character(batter_id))
    
    valid_s1_cols <- intersect(stage1_list, colnames(s1_match))
    
    if (nrow(s1_match) > 0 && length(valid_s1_cols) > 0) {
      raw_s1_probs <- as.numeric(s1_match[1, valid_s1_cols])
      names(raw_s1_probs) <- valid_s1_cols
    } else {
      raw_s1_probs <- numeric(0)
    }
    
    if (length(raw_s1_probs) == 0 || any(is.na(raw_s1_probs)) || sum(raw_s1_probs) == 0) {
      s1_probs <- rep(1 / length(stage1_list), length(stage1_list))
      names(s1_probs) <- stage1_list
    } else {
      s1_probs <- raw_s1_probs / sum(raw_s1_probs)
    }
    
    s1_sampled <- sample(names(s1_probs), size = 1, prob = s1_probs)
    
    count_before <- count_str
    terminal_event <- NULL
    bip_sampled <- NA
    
    if (s1_sampled == "ball") {
      balls <- balls + 1
      if (balls == 4) terminal_event <- "Walk"
    } else if (s1_sampled %in% c("called_strike", "whiff")) {
      strikes <- strikes + 1
      if (strikes == 3) terminal_event <- "Strikeout"
    } else if (s1_sampled == "foul") {
      if (strikes < 2) strikes <- strikes + 1
    } else if (s1_sampled == "in_play") {
      # Stage 2: Batted-Ball Sub-Model
      s2_match <- cache$stage2 |> 
        filter(count_state == count_str, pitch_type == curr_pitch, 
               as.character(batter) == as.character(batter_id))
      
      valid_s2_cols <- intersect(stage2_list, colnames(s2_match))
      
      if (nrow(s2_match) > 0 && length(valid_s2_cols) > 0) {
        raw_s2_probs <- as.numeric(s2_match[1, valid_s2_cols])
        names(raw_s2_probs) <- valid_s2_cols
      } else {
        raw_s2_probs <- numeric(0)
      }
      
      if (length(raw_s2_probs) == 0 || any(is.na(raw_s2_probs)) || sum(raw_s2_probs) == 0) {
        s2_probs <- rep(1 / length(stage2_list), length(stage2_list))
        names(s2_probs) <- stage2_list
      } else {
        s2_probs <- raw_s2_probs / sum(raw_s2_probs)
      }
      
      bip_sampled <- sample(names(s2_probs), size = 1, prob = s2_probs)
      
      if (bip_sampled == "single") {
        terminal_event <- "Single"
      } else if (bip_sampled == "double") {
        terminal_event <- "Double"
      } else if (bip_sampled == "triple") {
        terminal_event <- "Triple"
      } else if (bip_sampled == "home_run") {
        terminal_event <- "Home_Run"
      } else if (bip_sampled == "field_out") {
        terminal_event <- "Field_Out"
      }
    }
    
    pitch_sequence[[pitch_num]] <- tibble(
      batter_id    = batter_id,
      pitch_num    = pitch_num,
      pitch_type   = curr_pitch,
      count_before = count_before,
      outcome      = s1_sampled,
      bip_outcome  = ifelse(is.na(bip_sampled), "none", bip_sampled),
      pa_result    = ifelse(is.null(terminal_event), "In_Progress", terminal_event)
    )
    
    if (!is.null(terminal_event)) {
      return(list(
        event = terminal_event,
        log   = bind_rows(pitch_sequence)
      ))
    }
    
    pitch_num <- pitch_num + 1
  }
}

simulate_half_inning <- function(
    starter_cache,
    bullpen_cache,
    common_pitches,
    lineup_batter_ids,
    batter_idx = 1L,
    walkoff_target = Inf,
    initial_bases = c(0L, 0L, 0L),
    starter_pitches = 0L,
    bullpen_limit = 85L
) {
  outs  <- 0L
  runs  <- 0L
  bases <- as.integer(initial_bases) # c(1B, 2B, 3B)
  n_batters <- length(lineup_batter_ids)
  pitch_logs <- list()
  pa_counter <- 0L
  cur_pitches <- as.integer(starter_pitches)
  
  while (outs < 3 && runs < walkoff_target) {
    curr_batter_id <- lineup_batter_ids[batter_idx]
    pa_counter <- pa_counter + 1L
    
    use_bullpen <- (cur_pitches >= bullpen_limit) || is.null(starter_cache)
    active_cache <- if (use_bullpen) bullpen_cache else starter_cache
    active_role  <- if (use_bullpen) "Bullpen" else "Starter"
    
    ab_res <- simulate_at_bat(
      cache          = active_cache,
      common_pitches = common_pitches,
      batter_id      = curr_batter_id
    )
    
    pitches_in_pa <- nrow(ab_res$log)
    cur_pitches   <- cur_pitches + pitches_in_pa
    
    batter_idx <- if (batter_idx >= n_batters) 1L else batter_idx + 1L
    outcome <- ab_res$event
    runs_on_play <- 0L
    
    # Base running & scoring logic
    if (outcome %in% c("Strikeout", "Field_Out")) {
      outs <- outs + 1L
    } else if (outcome == "Walk") {
      if (bases[1] == 1L) {
        if (bases[2] == 1L) {
          if (bases[3] == 1L) runs_on_play <- runs_on_play + 1L
          bases[3] <- 1L
        }
        bases[2] <- 1L
      }
      bases[1] <- 1L
    } else if (outcome == "Single") {
      runs_on_play <- bases[3] + bases[2]
      bases <- c(1L, bases[1], 0L)
    } else if (outcome == "Double") {
      runs_on_play <- bases[3] + bases[2] + bases[1]
      bases <- c(0L, 1L, 0L)
    } else if (outcome == "Triple") {
      runs_on_play <- bases[3] + bases[2] + bases[1]
      bases <- c(0L, 0L, 1L)
    } else if (outcome == "Home_Run") {
      runs_on_play <- bases[3] + bases[2] + bases[1] + 1L
      bases <- c(0L, 0L, 0L)
    }
    
    runs <- runs + runs_on_play
    
    active_pitcher_id <- if ("pitcher" %in% names(active_cache$stage1)) {
      as.numeric(as.character(active_cache$stage1$pitcher[1]))
    } else if (use_bullpen) {
      999999
    } else {
      NA_real_
    }
    
    pitch_logs[[pa_counter]] <- ab_res$log |>
      mutate(
        batter_id           = as.numeric(as.character(curr_batter_id)),
        pitcher_id          = active_pitcher_id,
        pitcher_role        = active_role,
        runs_scored_on_play = runs_on_play
      )
  }
  
  list(
    runs            = runs,
    next_batter_idx = batter_idx,
    walkoff         = (runs >= walkoff_target),
    starter_pitches = cur_pitches,
    log             = bind_rows(pitch_logs)
  )
}

get_player_id <- function(full_name) {
  id <-
    players |> 
    filter(name_full == full_name) |> 
    pull(key_mlbam)
  return(id)
}

get_team_lineup <- function(team_abbr, ref_data, n = 9) {
  # Filter rows where the specified team was actively batting 
  team_batting_data <- ref_data |> 
    filter(
      (home_team == team_abbr & inning_topbot == "Bot") | 
        (away_team == team_abbr & inning_topbot == "Top")
    )
  
  if (nrow(team_batting_data) == 0) {
    team_batting_data <- ref_data |> 
      filter(home_team == team_abbr | away_team == team_abbr)
  }
  
  # Count occurrences per batter to isolate the team's regular 9 starters
  lineup_ids <- team_batting_data |> 
    group_by(batter) |> 
    summarise(pa_count = n(), .groups = "drop") |> 
    arrange(desc(pa_count)) |> 
    head(n) |> 
    pull(batter)
  
  if (length(lineup_ids) < n) {
    warning(paste("Warning: Only found", length(lineup_ids), "unique batters for team abbreviation:", team_abbr))
  }
  
  return(as.numeric(as.character(lineup_ids)))
}

simulate_full_game <- function(
    away_starter_cache,
    home_starter_cache,
    away_lineup_ids,
    home_lineup_ids,
    common_pitches,
    away_bullpen_cache = NULL,
    home_bullpen_cache = NULL,
    bullpen_pitch_limit = 85L,
    extra_inning_runner = TRUE,
    max_innings = 20L
) {
  away_runs <- 0L
  home_runs <- 0L
  away_batter_idx <- 1L
  home_batter_idx <- 1L
  away_starter_pitches <- 0L
  home_starter_pitches <- 0L
  
  inning <- 1L
  is_walkoff <- FALSE
  game_logs <- list()
  frame_counter <- 0L
  
  while (inning <= max_innings) {
    start_bases <- if (inning >= 10L && extra_inning_runner) c(0L, 1L, 0L) else c(0L, 0L, 0L)
    
    # --- TOP HALF (Away bats, Home pitches) ---
    top_res <- simulate_half_inning(
      starter_cache     = home_starter_cache,
      bullpen_cache     = home_bullpen_cache,
      common_pitches    = common_pitches,
      lineup_batter_ids = away_lineup_ids,
      batter_idx        = away_batter_idx,
      walkoff_target    = Inf,
      initial_bases     = start_bases,
      starter_pitches   = home_starter_pitches,
      bullpen_limit     = bullpen_pitch_limit
    )
    
    away_runs <- away_runs + top_res$runs
    away_batter_idx <- top_res$next_batter_idx
    home_starter_pitches <- top_res$starter_pitches
    frame_counter <- frame_counter + 1L
    
    game_logs[[frame_counter]] <- top_res$log |>
      mutate(inning = inning, half = "Top", .before = 1)
    
    if (inning >= 9L && home_runs > away_runs) {
      break
    }
    
    # --- BOTTOM HALF (Home bats, Away pitches) ---
    target_to_win <- if (inning >= 9L) (away_runs - home_runs) + 1L else Inf
    
    bot_res <- simulate_half_inning(
      starter_cache     = away_starter_cache,
      bullpen_cache     = away_bullpen_cache,
      common_pitches    = common_pitches,
      lineup_batter_ids = home_lineup_ids,
      batter_idx        = home_batter_idx,
      walkoff_target    = target_to_win,
      initial_bases     = start_bases,
      starter_pitches   = away_starter_pitches,
      bullpen_limit     = bullpen_pitch_limit
    )
    
    home_runs <- home_runs + bot_res$runs
    home_batter_idx <- bot_res$next_batter_idx
    away_starter_pitches <- bot_res$starter_pitches
    frame_counter <- frame_counter + 1L
    
    game_logs[[frame_counter]] <- bot_res$log |>
      mutate(inning = inning, half = "Bot", .before = 1)
    
    if (bot_res$walkoff) {
      is_walkoff <- TRUE
      break
    }
    
    if (inning >= 9L && away_runs != home_runs) {
      break
    }
    
    inning <- inning + 1L
  }
  
  list(
    away_runs            = away_runs,
    home_runs            = home_runs,
    innings_played       = inning,
    walkoff              = is_walkoff,
    winner               = ifelse(home_runs > away_runs, "Home", "Away"),
    away_starter_pitches = away_starter_pitches,
    home_starter_pitches = home_starter_pitches,
    log                  = bind_rows(game_logs)
  )
}

generate_box_score <- function(
    game_log,
    player_lookup,
    away_team = "AWAY",
    home_team = "HOME"
) {
  # Normalize column names from simulate_full_game() log
  df <- game_log |>
    dplyr::filter(pa_result != "In_Progress") |> 
    dplyr::mutate(
      inning      = as.integer(inning),
      half        = as.character(half), # expects "top" / "bottom"
      batting_tm  = dplyr::if_else(tolower(half) == "top", away_team, home_team),
      pitching_tm = dplyr::if_else(tolower(half) == "top", home_team, away_team),
      batter_id   = as.numeric(as.character(batter_id)),
      pitcher_id  = as.numeric(as.character(pitcher_id)),
      pa_result   = as.character(pa_result),
      runs_scored = dplyr::coalesce(as.numeric(runs_scored_on_play), 0),
      pitches     = if ("pitches" %in% names(game_log)) {
        dplyr::coalesce(as.numeric(pitches), 1)
      } else {
        NA_real_
      }
    )
  
  # Clean lookup table with numeric player_id and readable player_name
  lookup_clean <- player_lookup |>
    dplyr::transmute(
      player_id   = as.numeric(as.character(key_mlbam)),
      player_name = as.character(name_full)
    ) |>
    dplyr::distinct(player_id, .keep_all = TRUE)
  
  # Inning-by-Inning Line Score
  max_inn <- max(df$inning, na.rm = TRUE)
  line_score <- tidyr::expand_grid(
    team   = c(away_team, home_team),
    inning = seq_len(max_inn)
  ) |>
    dplyr::left_join(
      df |>
        dplyr::group_by(team = batting_tm, inning) |>
        dplyr::summarise(R = sum(runs_scored), .groups = "drop"),
      by = c("team", "inning")
    ) |>
    dplyr::left_join(
      df |>
        dplyr::group_by(team = batting_tm) |>
        dplyr::summarise(
          Total_R = sum(runs_scored),
          Total_H = sum(pa_result %in% c("Single", "Double", "Triple", "Home_Run")),
          .groups = "drop"
        ),
      by = "team"
    ) |>
    dplyr::mutate(
      # Show "X" if home team did not bat in bottom of final inning
      R_disp = dplyr::case_when(
        team == home_team &
          inning == max_inn &
          !any(df$batting_tm == home_team & df$inning == max_inn) ~ "X",
        TRUE ~ as.character(dplyr::coalesce(R, 0))
      )
    ) |>
    dplyr::select(team, inning, R_disp, Total_R, Total_H) |>
    tidyr::pivot_wider(
      names_from   = inning,
      values_from  = R_disp,
      names_prefix = "Inn_"
    ) |>
    dplyr::relocate(Total_R, Total_H, .after = dplyr::last_col())
  
  # Individual Hitter Box Score (preserving lineup order of appearance)
  batting <- df |>
    dplyr::group_by(team = batting_tm, batter_id) |>
    dplyr::summarise(
      order_seen = dplyr::first(dplyr::row_number()),
      PA  = dplyr::n(),
      AB  = sum(!pa_result %in% c("Walk", "Hit_By_Pitch", "Sac_Fly")),
      RBI   = sum(runs_scored), # credits runs driven in
      H   = sum(pa_result %in% c("Single", "Double", "Triple", "Home_Run")),
      `2B` = sum(pa_result == "Double"),
      `3B` = sum(pa_result == "Triple"),
      HR  = sum(pa_result == "Home_Run"),
      BB  = sum(pa_result == "Walk"),
      SO  = sum(pa_result == "Strikeout"),
      .groups = "drop"
    ) |>
    dplyr::left_join(lookup_clean, by = c("batter_id" = "player_id")) |>
    # Add player names and game-level performance statistics
    dplyr::mutate(
      player_name = dplyr::coalesce(player_name, paste0("ID_", batter_id)),
      BA  = dplyr::if_else(AB > 0, round(H / AB, 3), 0),
      OBP = dplyr::if_else(PA > 0, round((H + BB) / PA, 3), 0),
      TB  = (H - `2B` - `3B` - HR) + 2 * `2B` + 3 * `3B` + 4 * HR,
      SLG = dplyr::if_else(AB > 0, round(TB / AB, 3), 0)
    ) |>
    dplyr::arrange(factor(team, levels = c(away_team, home_team)), order_seen) |>
    dplyr::select(team, player_name, AB, RBI, H, `2B`, `3B`, HR, BB, SO, BA, OBP, SLG)
  
  # Pitching Box Score Separated by Starter vs. Bullpen
  # Identifies the first pitcher_id to appear for each pitching_tm as Starter
  starters <- df |>
    dplyr::group_by(pitching_tm) |>
    dplyr::summarise(starter_id = dplyr::first(pitcher_id), .groups = "drop")
  
  pitching <- df |>
    dplyr::left_join(starters, by = "pitching_tm") |>
    dplyr::mutate(
      dplyr::coalesce(as.character(pitcher_role), as.character(dplyr::first(pitcher_id))),
      outs_recorded = dplyr::case_when(
        pa_result %in% c("Strikeout", "Field_Out", "Sac_Fly") ~ 1L,
        pa_result == "Double_Play" ~ 2L,
        TRUE ~ 0L
      )
    ) |>
    dplyr::group_by(team = pitching_tm, pitcher_role, pitcher_id) |>
    dplyr::summarise(
      BF      = dplyr::n(),
      outs    = sum(outs_recorded),
      IP      = paste0(outs %/% 3L, ".", outs %% 3L),
      H       = sum(pa_result %in% c("Single", "Double", "Triple", "Home_Run")),
      R       = sum(runs_scored),
      HR      = sum(pa_result == "Home_Run"),
      BB      = sum(pa_result == "Walk"),
      SO      = sum(pa_result == "Strikeout"),
      Pitches = if (all(is.na(pitches))) NA_real_ else sum(pitches, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(lookup_clean, by = c("pitcher_id" = "player_id")) |>
    dplyr::mutate(
      player_name = dplyr::if_else(
        pitcher_role == "Bullpen",
        paste0(dplyr::coalesce(player_name, paste0("ID_", pitcher_id)), " (BP)"),
        dplyr::coalesce(player_name, paste0("ID_", pitcher_id))
      )
    ) |>
    dplyr::arrange(
      factor(team, levels = c(away_team, home_team)),
      factor(pitcher_role, levels = c("Starter", "Bullpen"))
    ) |>
    dplyr::select(team, pitcher_role, player_name, IP, BF, H, R, HR, BB, SO, Pitches)
  
  list(
    line_score = line_score,
    batting    = batting,
    pitching   = pitching
  )
}

get_team_bullpen_ids <- function(team_abbr, ref_data, n_starters = 6L) {
  # Rows where `team_abbr` is pitching
  team_pitch_df <- ref_data |>
    dplyr::mutate(pitcher = as.numeric(as.character(pitcher))) |>
    dplyr::filter(
      (home_team == team_abbr & inning_topbot == "Top") |
        (away_team == team_abbr & inning_topbot == "Bot")
    )
  
  pitcher_summary <- team_pitch_df |>
    dplyr::group_by(pitcher) |>
    dplyr::summarise(
      games = dplyr::n_distinct(game_pk),
      pitches = dplyr::n(),
      pitches_per_game = pitches / games,
      .groups = "drop")
    
    # Top starters tend to have higher pitches-per-game and more starts
    starter_ids <- pitcher_summary |>
      dplyr::arrange(dplyr::desc(pitches_per_game), dplyr::desc(games)) |>
      dplyr::slice_head(n = n_starters) |>
      dplyr::pull(pitcher)
    
    bullpen_df <- pitcher_summary |>
      dplyr::filter(!pitcher %in% starter_ids) |>
      dplyr::arrange(dplyr::desc(pitches))
  
  as.numeric(as.character(bullpen_df$pitcher))
}

extract_player_ranef <- function(model_list, group_var = c("pitcher", "batter")) {
  group_var <- match.arg(group_var)
  
  imap_dfr(model_list, function(mod, outcome_name) {
    re_df <- glmmTMB::ranef(mod)$cond[[group_var]]
    
    tibble(
      player_id = as.numeric(as.character(rownames(re_df))),
      outcome   = outcome_name,
      re_logit  = as.numeric(re_df[["(Intercept)"]])
    )
  })
}
