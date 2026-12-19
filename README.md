# Baseball Full-Game Simulation Engine

A hierarchical Monte Carlo baseball simulation engine built in R that uses pitch-by-pitch Statcast data and `glmmTMB` mixed-effects models to simulate full games, quantify opponent-adjusted player talent, and includes a Quarto report with sample box scores and leaderboards.

---

## Project Overview

This project models baseball at the pitch and plate-appearance level using a three-stage stochastic pipeline:

1. **Pitch Selection:** Models pitch-type probabilities conditioned on count state and personal pitcher arsenal (with optional masking for non-baseline matchups).
2. **Stage 1 — Discipline & Contact:** Binary `glmmTMB` models predicting `ball`, `called_strike`, `whiff` (swinging strike), `foul`, and `in_play`.
3. **Stage 2 — Batted-Ball Outcomes:** Conditional models predicting `single`, `double`, `triple`, `home_run`, and `field_out` on balls in play.

To make Monte Carlo runs faster, matchup transition grids are pre-computed via `build_matchup_cache()` before simulating half-innings and full games.

---

## Repository Structure

```text
baseball-simulation-engine/
│
├── data/                      # Local data directory (statcast2026.rds)
├── scripts/                   # Modular R pipeline
│   ├── setup.R                # Environment setup, data cleaning, state engineering
│   ├── models.R               # glmmTMB hierarchical model fitting
│   ├── functions.R            # Cache builder, at-bat/game sims, ranef & box score helpers
│   ├── analysis.R             # Matchup caches, Monte Carlo runs, calibration & shifts
│   └── download_data.R        # Downloads 2026 regular season Statcast data
│
├── Analysis_Summary.qmd                 # Final Quarto report (architecture, box scores, leaderboards)
├── run_pipeline.R             # Master execution script
├── .gitignore                 # Excludes large data files and R session caches
└── README.md                  # Project documentation
```

---

## Model Architecture & Key Features

- **Crossed Random Effects:** Fits `(1 | pitcher) + (1 | batter)` random intercepts in `glmmTMB` so batter and pitcher effects are separated from count context and opponent quality.
- **Full-Game & Bullpen Logic:** `simulate_half_inning()` and `simulate_full_game()` track persistent batting orders, base states, extra-inning ghost runners, walk-off targets, and starter pitch counts—transitioning from the starter cache to the bullpen cache once the starter hits the **85-pitch** threshold.
- **Box Score Generator:** `generate_box_score()` consumes `runs_scored_on_play` and game logs to produce line scores, individual batting lines (with player names), and pitching splits separated by **Starter** and **Bullpen**.
- **Percentage-Point Leaderboards:** Extracts `ranef()` log-odds offsets (`re_logit`) and converts them into interpretable shifts (`shift_pp`) around league baseline probabilities, formatted with `gt` tables.
- **ID Normalization & Calibration:** Casts MLBAM IDs with `as.numeric(as.character(...))` to prevent factor-level bugs, and documents `re.form = NA` calibration alongside **Jensen's inequality** on the inverse-logit curve (why `SLG` lags `OBP` more than `OBP` lags league average under zero-offset baselines).

---

## Getting Started

### Prerequisites

Install the required R packages (and Quarto CLI to render `report.qmd`):

```R
install.packages(c(
  "tidyverse", "lme4", "purrr", "tidyr", "dplyr",
  "glmmTMB", "furrr", "RhpcBLASctl", "gt"
))
```

### Running the Engine & Report

1. Place `statcast2026.rds` into `data/`.
2. Run the pipeline and analysis script:
   ```R
   source("run_pipeline.R")
   source("scripts/analysis.R")
   ```
3. Render the Quarto summary report:
   ```bash
   quarto render report.qmd
   ```

---

## Notes & Limitations

- **Current simplifications:** No platoon/handedness interactions, omitted HBP/errors/stolen bases, and representative bullpen IDs rather than full reliever-by-reliever usage systems.
- **Interpretation guardrails:** Always apply minimum pitch/PA floors before ranking `shift_pp` leaderboards, and keep in mind that per-outcome binary shifts are not constrained to sum to zero across columns.
