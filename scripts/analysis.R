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
  cache <- build_matchup_cache(
    pitcher_id = p_id,
    pitch_choice_models = pitch_choice_models,
    lineup_batter_ids = cubs_lineup,
    stage1_models = stage1_models,
    stage2_models = stage2_models,
    ref_data = pitch_data_filtered,
    common_pitches = common_pitches
  )
  
  map_dfr(names(test_lineups), function(team_abbr) {
    set.seed(2026)
    sim_out <- map(1:N_SIMS, ~ simulate_half_inning(
      pitcher_cache = cache,
      common_pitches = common_pitches,
      lineup_batter_ids = test_lineups[[team_abbr]]
    ))
    
    r_vec <- map_dbl(sim_out, "runs")
    end_pa <- map_dfr(sim_out, "log") |> filter(pa_result != "In_Progress")
    
    tibble(
      pitcher = p_name,
      lineup  = team_abbr,
      mean_runs = mean(r_vec),
      zero_run_pct = mean(r_vec == 0),
      k_pct  = mean(end_pa$pa_result == "Strikeout"),
      bb_pct = mean(end_pa$pa_result == "Walk"),
      hit_share_pa = mean(end_pa$pa_result %in% c("Single", "Double", "Triple", "Home_Run"))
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
select(sample_pitcher_id, name_full, everything())

pitcher_summary_table |> 
       filter(!is.na(name_full)) |> 
       head()
