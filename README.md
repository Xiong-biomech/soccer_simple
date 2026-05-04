# soccer_simple

Joint-representation toolkit for soccer tactical analysis using tracking JSON files.

This project provides MATLAB scripts to:

- parse attack tracking data (`attack_*.json`)
- visualize player and ball movement (snapshot PNG + animated GIF)
- compute team shape centers of mass (COM) by tactical lines (back/mid/front)
- compute shape angles over time for attacking and defending teams
- export tidy and modeling-ready tables

## What Is In This Repo

- `Data/`: match folders containing many `attack_*.json` files
- `Scripts/`: analysis and visualization scripts
- `Scripts/R/`: R-related files (if used in your pipeline)
- `LICENSE`

Key MATLAB scripts:

- `Scripts/test_soccer_joint_batch.m`
	- Batch visualization for all `attack_*.json` files in one folder
	- Exports per-attack tidy CSVs + snapshot + GIF
- `Scripts/Soccer_joint_batch.m`
	- Batch COM and angle extraction for all attacks in one folder
	- Requires a `position.xlsx` mapping file
	- Exports per-attack COM CSV + one global combined CSV + frame check PNGs
- `Scripts/test_soccer_joint_modeling.m`
	- Prototype modeling features from tidy CSVs (residuals, graph edges, CRP)

## Data Expectations

Each attack file is expected to contain:

- `meta` (for example `attack_id`, `team`, `success_shot`, `success_goal`)
- `frames[]`
	- `frame`, `period`
	- `ball.x_att`, `ball.y_att`
	- `players[]` with `player_id`, `team_side`, `is_detected`, `x_att`, `y_att`

For COM scripts, add a `position.xlsx` file in the working folder with columns:

- `player_id`
- `player_position`

## Requirements

- MATLAB (recommended R2021a+)
- Signal Processing Toolbox (only needed for `test_soccer_joint_modeling.m` because of `sgolayfilt`)

## Quick Start

1. Choose one match folder under `Data/` (for example `Data/1886347windows/`).
2. Open one script in `Scripts/` and set its `path` variable to that folder.
3. Run the script in MATLAB.

Example workflow:

### 1) Generate Visualizations + Tidy Tables

Run:

```matlab
cd('.../soccer_simple/Scripts')
test_soccer_joint_batch
```

What it does per attack file:

- `<attack_name>_players_tidy.csv`
- `<attack_name>_ball_tidy.csv`
- `<attack_name>_snapshot.png`
- `<attack_name>_positions.gif`

All outputs are written to `out/` inside your selected data folder.

### 2) Compute Team COM + Shape Angles

Before running, ensure `position.xlsx` is present in the selected data folder.

Run:

```matlab
cd('.../soccer_simple/Scripts')
Soccer_joint_batch
```

What it exports:

- one CSV per attack: `<attack_id>_teamCOM_angle.csv`
- one combined CSV: `all_attacks_teamCOM_angle.csv`
- one frame-check PNG per attack: `<attack_id>_frame_<frame>_COMcheck.png`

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
θ = \cos^{-1}\left(\frac{(\vec{m}-\vec{b})\cdot(\vec{f}-\vec{m})}{\|\vec{m}-\vec{b}\|\,\|\vec{f}-\vec{m}\|}\right)
$$

where $\vec{b}, \vec{m}, \vec{f}$ are back/mid/front COM points.

## Notes On Position Groups

`Soccer_joint_batch.m` maps positions to 3 tactical lines.

- Back: `LB`, `LCB`, `CB`, `RCB`, `RB`, `LWB`, `RWB`
- Mid: `DM`, `LDM`, `RDM`, `CM`, `LCM`, `RCM`, `LM`, `RM`, `AM`, `LAM`, `RAM`
- Front: `CF`, `ST`, `LW`, `RW`, `LF`, `RF`

Adjust these groups in the script if your annotation scheme is different.

## Troubleshooting

- Error: missing `position.xlsx`
	- Add `position.xlsx` to the chosen data folder and ensure required columns exist.
- Error: no `attack_*.json` found
	- Verify the `path` variable points to the folder that contains JSON files.
- Unexpected team labels
	- Scripts assume `home team` and `away team` in `meta.team` / `team_side`.
- Path issues on another machine
	- Replace hardcoded absolute paths in scripts with your local path.

## Reproducibility Tips

- Keep one output folder per match folder (`out/` is default).
- Avoid mixing outputs from different source folders.
- Save script settings (path, frame mode, detected-only flag) when running batches.

## License

See `LICENSE`.
