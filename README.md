# soccer_simple

Joint-representation toolkit for soccer tactical analysis using tracking JSON files.

The project is now organized around an R-first workflow for consistency. MATLAB scripts are still present for legacy reference, but all core steps now have R implementations.

## Repository Structure

- `Data/`: match folders containing many `attack_*.json` files and `position.xlsx`
- `Scripts/`: legacy MATLAB scripts and project resources
- `Scripts/R/`: R scripts for extraction, visualization, and modeling
- `LICENSE`

## R Scripts (Primary Workflow)

- `Scripts/R/soccer_json_utils.R`
	- Shared helpers for JSON parsing, COM, and angle calculations
- `Scripts/R/soccer_visual_batch.R`
	- Batch visualization for all `attack_*.json` files in one match folder
	- Exports per-attack tidy CSVs, snapshot PNGs, and animated GIFs
- `Scripts/R/soccer_joint_batch.R`
	- Batch COM and line-angle extraction for all attacks
	- Requires `position.xlsx` in the chosen match folder
	- Exports per-attack COM CSVs, one combined CSV, and COM sanity-check PNGs
- `Scripts/R/soccer_team_body_modeling.R`
	- Prototype attack-level team-body metrics (residuals, edge model, CRP)
	- Consumes tidy CSVs produced by `soccer_visual_batch.R`
- `Scripts/R/run_soccer_pipeline.R`
	- One-command runner for all three R stages
	- Installs missing required packages automatically

## Data Expectations

Each attack file (`attack_*.json`) contains:

- `meta` (for example `attack_id`, `team`, `success_shot`, `success_goal`)
- `frames[]`
	- `frame`, `period`
	- `ball.x_att`, `ball.y_att`
	- `players[]` with `player_id`, `team_side`, `is_detected`, `x_att`, `y_att`

For COM extraction, each match folder also needs `position.xlsx` with:

- `player_id`
- `player_position`

## Requirements (R)

Install R (4.2+ recommended), then install packages:

```r
install.packages(c(
	"dplyr", "purrr", "readr", "readxl", "ggplot2", "tidyr", "tibble", "jsonlite"
))
```

Optional package for GIF export:

```r
install.packages("magick")
```

## Quick Start

1. Open the project in RStudio or run from the project root.
2. Set `data_dir` / `out_dir` values inside each script as needed (defaults point to `Data/2017461windows`).
3. Run scripts in this order, or use the one-command runner.

### One-Command Runner (Recommended)

```r
source("Scripts/R/run_soccer_pipeline.R")
```

By default, scripts use `Data/2017461windows`. You can override settings with environment variables before running:

```r
Sys.setenv(SOCCER_DATA_DIR = "Data/1886347windows")
Sys.setenv(SOCCER_SNAP_FRAME_MODE = "middle")
Sys.setenv(SOCCER_USE_DETECTED_ONLY = "true")
source("Scripts/R/run_soccer_pipeline.R")
```

Useful environment variables:

- `SOCCER_DATA_DIR`: match folder containing `attack_*.json` and `position.xlsx`
- `SOCCER_OUT_DIR`: optional custom output folder (default is `<data_dir>/out`)
- `SOCCER_SNAP_FRAME_MODE`: `middle`, `first`, or `last`
- `SOCCER_USE_DETECTED_ONLY`: `true` or `false` for COM extraction
- `SOCCER_FPS`: GIF frame rate for visualization export
- `SOCCER_MODEL_ATTACK_STEM`: attack stem for modeling (for example `attack_1`)
- `SOCCER_ATTACK_SIDE`: attacking side label for modeling stage
- `SOCCER_INSTALL_MAGICK`: `true` to auto-install optional `magick`

### 1) Visualizations + Tidy Tables

```r
source("Scripts/R/soccer_visual_batch.R")
```

Per attack, this writes:

- `<attack_name>_players_tidy.csv`
- `<attack_name>_ball_tidy.csv`
- `<attack_name>_snapshot.png`
- `<attack_name>_positions.gif` (if `magick` is installed)

### 2) Team COM + Shape Angles

```r
source("Scripts/R/soccer_joint_batch.R")
```

Outputs:

- one CSV per attack: `<attack_id>_teamCOM_angle.csv`
- one combined CSV: `all_attacks_teamCOM_angle.csv`
- one frame-check PNG per attack: `<attack_id>_frame_<frame>_COMcheck.png`

### 3) Team-Body Modeling Features

```r
source("Scripts/R/soccer_team_body_modeling.R")
```

Outputs:

- `attack_team_body_features.rds`
- `attack_team_body_features.csv`
- diagnostic figures for residuals, edge length, and CRP

## Output Schema (COM Table)

Main columns include:

- identifiers: `attack_file`, `attack_id`, `frame`, `period`
- metadata: `attack_side`, `defense_side`, `success_shot`, `success_goal`
- ball: `ball_x`, `ball_y`
- attack COMs: `attack_back_x/y`, `attack_mid_x/y`, `attack_front_x/y`
- defense COMs: `def_back_x/y`, `def_mid_x/y`, `def_front_x/y`
- line-angle features: `attack_angle_deg`, `def_angle_deg`

Angles are computed at the middle line COM:

$$
	heta = \cos^{-1}\left(\frac{(\vec{m}-\vec{b})\cdot(\vec{f}-\vec{m})}{\|\vec{m}-\vec{b}\|\,\|\vec{f}-\vec{m}\|}\right)
$$

where $\vec{b}, \vec{m}, \vec{f}$ are back/mid/front COM points.

## Position Groups Used

Default tactical line mapping in `soccer_json_utils.R`:

- Back: `LB`, `LCB`, `CB`, `RCB`, `RB`, `LWB`, `RWB`
- Mid: `DM`, `LDM`, `RDM`, `CM`, `LCM`, `RCM`, `LM`, `RM`, `AM`, `LAM`, `RAM`
- Front: `CF`, `ST`, `LW`, `RW`, `LF`, `RF`

Edit the vectors in `position_groups_default()` if your position labels differ.

## Troubleshooting

- Missing `position.xlsx`
	- Add `position.xlsx` to the selected match folder and ensure required columns exist.
- No `attack_*.json` found
	- Verify `data_dir` points to the folder containing attack JSON files.
- Unexpected team labels
	- Scripts expect `home team` and `away team` in `meta.team` / `team_side`.
- GIFs are not created
	- Install `magick`; without it, GIF export is skipped with a warning.

## Legacy MATLAB Scripts

The original MATLAB scripts remain in `Scripts/` for backward compatibility:

- `Scripts/test_soccer_joint_batch.m`
- `Scripts/Soccer_joint_batch.m`
- `Scripts/test_soccer_joint_modeling.m`

## License

See `LICENSE`.
