# Thesis_BD_V1: data preparation and analysis

Open `Thesis_BD_V1.Rproj` in RStudio and run `source("run_all.R")`.
Raw data are not part of this repository and are only read. All output goes
to `output/`. Paths, thresholds and decisions are in `R/00_config.R`.

Packages: tidyverse, readxl, jsonlite, eRm, psych, glmmTMB, lme4, lmerTest,
DirichletReg, MASS, mclust, patchwork, numDeriv, withr.

The first run takes about 15 minutes because the Tobii Excel files are read.
They are then cached in `output/cache`, and later runs take a few minutes.

## Scripts

| Script | What it does | Main output |
| --- | --- | --- |
| `01_sessions.R` | Links each participant to their files and sets the narrative start | `sessions`, `vr_scene_times`, `qc_flags` |
| `02_surveys.R` | Selects survey responses, scores GEB, AAS-5 and QCAE, reads donations | `surveys_scored`, `donations` |
| `03_video.R` | Tobii samples to a 100 Hz grid; AOI screen area | `video_grid`, `video_aoi_area` |
| `04_vr.R` | Unity gaze events and iMotions validity to a 100 Hz grid | `vr_grid`, `vr_gaze_visits` |
| `05_qc.R` | Inclusion and exclusion of participants and scenes | `participant_inclusion`, `scene_quality` |
| `06_measures.R` | Dwell, visits, transitions per participant and scene | `dwell_by_category`, `scene_measures` |
| `07_analysis_data.R` | Analysis tables | `analysis_scenes`, `analysis_participants`, `aoi_composition` |
| `08_models.R` | Hypothesis tests and the Li et al. (2025) comparison | `model_estimates`, `model_predictions`, `li_comparison` |
| `08b_profiles.R` | Exploratory latent profiles | `exploratory_profiles` |
| `09_figures.R` | Thesis figures 4 to 8, A1, A2 and B1 | `output/figures/` |
| `11_method_checks.R` | Session dates, demographics, reliability, descriptives | `method_*`, `descriptives_*` |
| `12_sensitivity.R` | Reruns 05 to 08 with other analysis decisions, in a temporary folder | `sensitivity_analyses` |

Data passed between steps are saved as `.rds`; result tables as `.csv`.
Figures are saved as `.png`.

## Hypotheses and models

In `model_estimates.csv`, `Hypothesis` and `role` show which row tests
which hypothesis.

| Hypothesis | Model | Figure file (thesis figure) |
| --- | --- | --- |
| H1 categories in Scene 1 | `h1_categories_s1` (Dirichlet); supplementary `h1_animate_area`, `h1_animate` | `figure_2` (4), `figure_S1` (B1) |
| H2 deer and humans, Scene 1 vs 3 | `h2_onscreen` (video, beta); secondary `h2_logratio` (both media) | `figure_3` (5), `figure_4` (6) |
| H3 affective empathy | `h3_empathy_deer` | `figure_5` (7A) |
| H4 AAS-5 and GEB | `h4_aas_geb_animal`; sensitivity `h4_aas_only`, `h4_geb_only` | `figure_5` (7B, 7C) |
| H5 donation | `h5_donation` (beta-binomial); sensitivity `h5_donation_weighted`; supplementary `h5_attitudes`, `h5_empathy` | `figure_5` (7D) |
| Exploratory: viewing condition | `condition_deer`, `condition_human`, `condition_bird_s1` | `figure_6` (A2) |
| Secondary gaze measures | `secondary_visits`, `secondary_transitions`, `secondary_entropy` | `figure_7` (A1) |
| Latent profiles | `08b_profiles.R` (mclust) | `figure_8` (8) |
| Sensitivity analyses | `12_sensitivity.R`: 90% valid gaze, video accuracy ≤ 0.5°, no motion sickness or speed exclusions, boundary offset 0.01 | Table A1 |

## Main decisions

- **Sample:** the first 40 sessions per condition by session time. Excluded
  sessions are not replaced. Result: 33 VR and 37 video participants.
- **Exclusions:** VR fewer than 100 Unity gaze events, no iMotions
  recording, motion sickness (P10, P30); video validation accuracy above 1
  degree, no Tobii export; both media relative speed index (Leiner, 2019)
  above 2 on a pre questionnaire. Scenes with less than 50% valid gaze.
- **Scenes:** video fixed windows; VR from the Unity transitions. VR Scene 1
  is the last 211 s before the first transition, to match the video.
- **Gaze categories:** self (mirror), other deer, bird, human, fire,
  inanimate. Scene 2 counts as fire. Overlapping AOIs: the one entered last.
- **Relative dwell** leaves the mirror out of the denominator.
- **Visits:** gaps up to 75 ms are bridged, visits under 100 ms dropped.
- **Surveys:** GEB scored with a Rasch model (Kaiser, 2020). AAS-5 and QCAE
  were already keyed in the export. Post GEB/AAS for C01 to C24: second
  attempt, or a single attempt at least 6 days after the session.
- **Donation:** 10 coins of 0.50 euro; video euros converted to coins.
