set.seed(2026)
N_SIMS = 1000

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

sample_pitcher_id <- get_player_id("Jacob deGrom")

starter_baseline_cache <- build_matchup_cache(
  pitcher_id = sample_pitcher_id, 
  lineup_batter_ids = get_team_lineup("ATH", pitch_data),
  pitch_choice_models = pitch_choice_models, 
  stage1_models = stage1_models, 
  stage2_models = stage2_models, 
  ref_data = pitch_data_filtered, 
  common_pitches = common_pitches,
  baseline = TRUE
)
bullpen_baseline_cache <- build_matchup_cache(
  pitcher_id          = get_team_bullpen_ids("ATH", pitch_data_filtered)[sample.int(9, size = 1)],
  lineup_batter_ids   = get_team_lineup("ATH", pitch_data),
  pitch_choice_models = pitch_choice_models,
  stage1_models       = stage1_models,
  stage2_models       = stage2_models,
  ref_data            = pitch_data_filtered,
  common_pitches      = common_pitches,
  baseline            = FALSE
)

baseline_half_innings <- map(1:1000, ~ simulate_half_inning(
  starter_cache = starter_baseline_cache,
  bullpen_cache = bullpen_baseline_cache,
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
