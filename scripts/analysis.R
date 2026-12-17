N_SIMS = 1000

sample_pitcher_id <- get_player_id("Brayan Bello")
cubs_lineup <- get_team_lineup("CHC", pitch_data)

cat("Building matchup cache for pitcher:", sample_pitcher_id, "...\n")
pitcher_cache <- build_matchup_cache(
  pitcher_id = sample_pitcher_id, 
  lineup_batter_ids = cubs_lineup,
  pitch_choice_models = pitch_choice_models, 
  stage1_models = stage1_models, 
  stage2_models = stage2_models, 
  ref_data = pitch_data_filtered, 
  common_pitches = common_pitches
)

# Run 1,000 half-inning simulations
set.seed(2026)
cat("Running", N_SIMS, "half-inning simulations...\n")

raw_sim_results <- map(1:N_SIMS, function(i) {
  if (i %% 100 == 0) cat("Simulation batch:", i, "/", N_SIMS, "\n")
  
  # Run half-inning and tag log with simulation index
  res <- simulate_half_inning(
    pitcher_cache = pitcher_cache,
    common_pitches = common_pitches,
    lineup_batter_ids = cubs_lineup
  )
  
  # Add sim_id to log for post-hoc grouping
  res$log <- res$log |> mutate(sim_id = i, .before = 1)
  
  return(res)
})

runs_vector <- map_dbl(raw_sim_results, "runs")
master_pitch_log <- map_dfr(raw_sim_results, "log")

master_pitch_log |> 
  count(count_before, pitch_type) |> 
  group_by(count_before) |> 
  mutate(pct = n / sum(n))

# benchmark_snapshot <- list(
#   pitcher_id = sample_pitcher_id,
#   lineup_batter_ids = cubs_lineup, 
#   n_sims = N_SIMS, 
#   runs_vector = runs_vector, 
#   end_ab_results = end_ab_results,
#   pa_rates = prop.table(table(end_ab_results$pa_result))
# )
# 
# write_rds(benchmark_snapshot, "outputs/half_inning_benchmark_2026.rds")

test_pitchers <- c("Yoshinobu Yamamoto", "Shohei Ohtani")
test_lineups  <- list(
  MIL = get_team_lineup("MIL", pitch_data_filtered),
  SD = get_team_lineup("SD", pitch_data_filtered)
)

stability_summary <- map_dfr(test_pitchers, function(p_name) {
  p_id <- get_player_id(p_name)
  
  map_dfr(names(test_lineups), function(team_abbr) {
    current_lineup <- test_lineups[[team_abbr]]
    
    cache <- build_matchup_cache(
      pitcher_id = p_id,
      lineup_batter_ids = current_lineup,
      pitch_choice_models = pitch_choice_models,
      stage1_models = stage1_models,
      stage2_models = stage2_models,
      ref_data = pitch_data_filtered,
      common_pitches = common_pitches
    )
    
    set.seed(2026)
    sim_out <- map(1:N_SIMS, ~ simulate_half_inning(
      pitcher_cache = cache,
      common_pitches = common_pitches,
      lineup_batter_ids = current_lineup
    ))
    
    r_vec <- map_dbl(sim_out, "runs")
    end_pa <- map_dfr(sim_out, "log") |> filter(pa_result != "In_Progress")
    
    # Component counts
    pa  <- nrow(end_pa)
    bb  <- sum(end_pa$pa_result == "Walk")
    k   <- sum(end_pa$pa_result == "Strikeout")
    h1b <- sum(end_pa$pa_result == "Single")
    h2b <- sum(end_pa$pa_result == "Double")
    h3b <- sum(end_pa$pa_result == "Triple")
    hr  <- sum(end_pa$pa_result == "Home_Run")
    
    hits <- h1b + h2b + h3b + hr
    ab   <- pa - bb
    tb   <- h1b + (2 * h2b) + (3 * h3b) + (4 * hr)
    
    tibble(
      pitcher      = p_name,
      lineup       = team_abbr,
      mean_runs    = round(mean(r_vec), 3),
      zero_run_pct = round(mean(r_vec == 0), 3),
      k_pct        = round(k / pa, 3),
      bb_pct       = round(bb / pa, 3),
      BA           = round(hits / ab, 3),
      OBP          = round((hits + bb) / pa, 3),
      SLG          = round(tb / ab, 3),
      OPS          = round(((hits + bb) / pa) + (tb / ab), 3)
    )
  })
})

print(stability_summary)

pitcher_effects_long <- imap_dfr(stage2_models, function(mod, outcome_name) {
  re_df <- ranef(mod)$cond$pitcher
  
  re_df |>
    as.data.frame() |>
    rownames_to_column(var = "pitcher") |>
    mutate(
      outcome = outcome_name,
      random_intercept = `(Intercept)`
    ) |>
    select(pitcher, outcome, random_intercept)
})

pitcher_effects_wide <- pitcher_effects_long |>
  pivot_wider(
    names_from = outcome,
    values_from = random_intercept
  ) |>
  mutate(pitcher = as.numeric(pitcher))

pitcher_summary_table <- pitcher_effects_wide |>
  left_join(players, by = c("pitcher" = "key_mlbam")) |>
select(pitcher, name_full, everything())

pitcher_summary_table |> 
       filter(!is.na(name_full)) |> 
       head()

away_id <- get_player_id("Mason Adams")
home_id <- get_player_id("Jacob Misiorowski")
home_team <- "MIL"
away_team <- "COL"
away_lineup <- get_team_lineup(away_team, pitch_data_filtered)
home_lineup <- get_team_lineup(home_team, pitch_data_filtered)

# Away_pitcher faces home_lineup, home_pitcher faces away_lineup
away_p_cache <- build_matchup_cache(away_id, home_lineup, pitch_choice_models, stage1_models, stage2_models, pitch_data_filtered, common_pitches)
home_p_cache <- build_matchup_cache(home_id, away_lineup, pitch_choice_models, stage1_models, stage2_models, pitch_data_filtered, common_pitches)

set.seed(2026)
games <- map(1:500, ~ simulate_full_game(
  away_pitcher_cache = away_p_cache,
  home_pitcher_cache = home_p_cache,
  away_lineup_ids    = away_lineup,
  home_lineup_ids    = home_lineup,
  common_pitches     = common_pitches
))

tibble(
  home_win_pct  = mean(map_chr(games, "winner") == "Home"),
  avg_away_runs = mean(map_dbl(games, "away_runs")),
  avg_home_runs = mean(map_dbl(games, "home_runs")),
  extra_inn_pct = mean(map_dbl(games, "innings_played") > 9),
  walkoff_pct   = mean(map_lgl(games, "walkoff"))
)

diffs <- map_dbl(games, "home_runs") - map_dbl(games, "away_runs")
home_scores <- tibble(
  team = home_team,
  score = map_dbl(games, "home_runs")
)
away_scores <- tibble(
  team = away_team,
  score = map_dbl(games, "away_runs")
)
total_results <-
  bind_rows(home_scores, away_scores)

ggplot(total_results, aes(x = score, color = team)) + geom_density()

baseline_cache <- build_matchup_cache(
  pitcher_id = sample_pitcher_id, 
  lineup_batter_ids = get_team_lineup("ATH", pitch_data),
  pitch_choice_models = pitch_choice_models, 
  stage1_models = stage1_models, 
  stage2_models = stage2_models, 
  ref_data = pitch_data_filtered, 
  common_pitches = common_pitches,
  baseline = TRUE
)

baseline_half_innings <- map(1:1000, ~ simulate_half_inning(
  pitcher_cache = baseline_cache,
  common_pitches = common_pitches,
  lineup_batter_ids = get_team_lineup("ATH", pitch_data)
))

baseline_ab_log <- map_dfr(baseline_half_innings, "log")

out_baseline <- 
  baseline_ab_log |> 
  filter(pa_result != "In_Progress") |> 
  summarize(
    AB = n(),
    Hits = sum(case_when(
      pa_result %in% c("Single", "Double", "Triple", "Home_Run") ~ 1,
      TRUE ~ 0)),
    TB = sum(case_when(
      pa_result == "Single" ~ 1,
      pa_result == "Double" ~ 2,
      pa_result == "Triple" ~ 3,
      pa_result == "Home_Run" ~ 4,
      TRUE ~ 0
    )),
    SLG = TB / AB,
    OBP = sum(case_when(
      pa_result %in% c("Single", "Double", "Triple", "Home_Run", "Walk") ~ 1,
      TRUE ~ 0
    )) / AB,
    OPS = OBP + SLG,
  )

pitcher_counts <- pitch_data_filtered |>
  mutate(player_id = as.numeric(as.character(pitcher))) |>
  group_by(player_id) |>
  summarise(
    pitches = n(),
    batters_faced = sum(!is.na(events) & events != ""),
    .groups = "drop"
  )

batter_counts <- pitch_data_filtered |>
  mutate(player_id = as.numeric(as.character(batter))) |>
  group_by(player_id) |>
  summarise(
    pitches_seen = n(),
    PA = sum(!is.na(events) & events != ""),
    .groups = "drop"
  )

p0_model <- as.data.frame(map_dbl(stage1_models, ~mean(
  predict(.x, newdata = pitch_data_filtered, type = "response", re.form = NA),
  na.rm = TRUE
))) |> rownames_to_column(var = "outcome")
names(p0_model)[2] <- "p0"

pitcher_shifts <- extract_player_ranef(stage1_models, group_var = "pitcher") |> 
  left_join(p0_model, by = "outcome") |> 
  mutate(
    p_i       = stats::plogis(stats::qlogis(p0) + re_logit),
    shift_pp  = (p_i - p0) * 100
  )

wide_shifts <- pitcher_shifts |>
  pivot_wider(
    id_cols     = player_id,
    names_from  = outcome,
    values_from = shift_pp,
    names_prefix = "shift_"
  ) |> 
  left_join(pitcher_counts, by = "player_id") |>
  filter(pitches >= 300) |>
  left_join(players, by = join_by(player_id == key_mlbam)) |> 
  select(name_full, everything())

foul_highest <- wide_shifts |> 
  slice_max(shift_foul, n = 10)

whiff_highest <- wide_shifts |> 
  slice_max(shift_whiff, n=10)
