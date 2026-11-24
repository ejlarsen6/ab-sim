N_SIMS = 1000

sample_pitcher_id <- get_player_id("Brayan Bello")
cubs_lineup <- get_team_lineup("CHC", pitch_data)


cat("Building matchup probability cache...\n")
pitcher_cache <- build_matchup_cache(
  pitcher_id = sample_pitcher_id, 
  pitch_choice_models = pitch_choice_models, 
  stage1_models = stage1_models, 
  stage2_models = stage2_models, 
  ref_data = pitch_data_filtered, 
  common_pitches = common_pitches
)

pitcher_effects_long <- imap_dfr(stage2_models, function(mod, outcome_name) {
  re_df <- ranef(mod)[[1]]
  
  re_df |> 
    as.data.frame() |> 
    rownames_to_column(var = "pitcher") |> 
    mutate(
      outcome = outcome_name,
      random_intercept = `X.Intercept.`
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

head(pitcher_summary_table |> filter(!is.na(name_full)))

head(pitcher_summary_table)

cat("Building matchup cache for pitcher:", sample_pitcher_id, "...\n")
pitcher_cache <- build_matchup_cache(
  pitcher_id = sample_pitcher_id, 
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

benchmark_snapshot <- list(
  pitcher_id = sample_pitcher_id,
  lineup_batter_ids = cubs_lineup, 
  n_sims = N_SIMS, 
  runs_vector = runs_vector, 
  end_ab_results = end_ab_results,
  pa_rates = prop.table(table(end_ab_results$pa_result))
)

write_rds(benchmark_snapshot, "outputs/half_inning_benchmark_2026.rds")
