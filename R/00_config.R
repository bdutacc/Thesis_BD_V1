# Configuration: paths, thresholds and decisions -------------------------------

library(tidyverse)
library(readxl)

# Paths (raw data are only read) -----------------------------------------------

path_thesis <- "C:/Users/HUAWEI/OneDrive - University of Twente/Thesis"
path_raw <- Sys.getenv(
  "THESIS_RAW_DIR",
  file.path(path_thesis, "02_Data", "02_02_Raw_Data")
)
path_participants <- Sys.getenv(
  "THESIS_PARTICIPANTS_XLSX",
  file.path(path_thesis, "05_Time_Management", "Participants.xlsx")
)
path_survey <- file.path(path_raw, "02_02_01_Survey_Data")
path_video <- file.path(
  path_raw, "02_02_02_Video_Eye_Tracking_Data", "Data export - Final_Project"
)
path_video_aois <- file.path(
  path_raw, "02_02_02_Video_Eye_Tracking_Data", "Video Project 5 (2)Aois.aois"
)
path_vr <- file.path(path_raw, "02_02_03_VR_Eye_Tracking_Data")
path_unity <- file.path(path_vr, "UnityLogs")
path_imotions <- file.path(path_vr, "eyetrackingdata")
path_vr_donations <- Sys.getenv(
  "THESIS_VR_DONATIONS_XLSX",
  file.path(path_thesis, "02_Data", "Ex2ParticipantsTaleVR.xlsx")
)

dir_out <- "output"
dir_cache <- file.path(dir_out, "cache")
dir.create(dir_cache, recursive = TRUE, showWarnings = FALSE)

tz_local <- "Europe/Amsterdam"

# Participants -----------------------------------------------------------------

pilot_codes <- c("C000")
test_respondents <- c("5555", "test", "test01", "test2")   # iMotions tests
pilot_unity_logs <- c("PlayLog_2026-09-15_11-14-42.log")

# Donation: 10 coins of 0.50 euro ----------------------------------------------

donation_endowment_coins <- 10
coin_eur <- 0.5

# Surveys ----------------------------------------------------------------------

# C01 to C24 filled the post survey too early: use the second attempt, or
# a single attempt at least post_min_days after the session.
post_rule_part <- sprintf("C%02d", 1:24)
post_min_days <- 6

# Several pre-survey responses: keep the one closest to the session start.
pre_window_min <- c(-120, 45)

# GEB-50 (Kaiser, 2020). Item numbers follow our export, where manual items
# 4 and 5 are swapped.
geb_negative_items <- c(
  3, 5, 6, 7, 10, 17, 18, 23, 26, 27, 28, 29, 31, 34, 35, 36, 37, 38, 40
)
geb_answer_scores <- c(
  "Never" = 0, "Seldom" = 0, "Occasionally" = 0, "Often" = 1,
  "Very often" = 1, "No" = 0, "Yes" = 1
)
geb_missing_answer <- "Not applicable"

# AAS-5 and QCAE: reversed items were shown with reversed anchors, so the
# export is already keyed.
aas_reverse_items <- integer(0)
qcae_reverse_items <- integer(0)
qcae_subscales <- tibble(
  Item = 1:31,
  Scale = rep(
    c("QCAE_PerspectiveTaking", "QCAE_OnlineSimulation",
      "QCAE_EmotionContagion", "QCAE_PeripheralResponsivity",
      "QCAE_ProximalResponsivity"),
    times = c(10, 9, 4, 4, 4)
  ),
  Dimension = rep(c("QCAE_Cognitive", "QCAE_Affective"), times = c(19, 12))
)

# Timing checks ----------------------------------------------------------------

vr_max_imotions_delay_s <- 120   # iMotions starts 0-120 s after Unity
vr_min_gaze_events <- 100        # fewer = eye tracking failed
vr_lag_flag_s <- 10              # flag a Scene 1 Unity lag above this

video_expected_length_s <- 308.7
video_length_tol_s <- 0.5
video_sample_us <- 8333          # 120 Hz

# Common 100 Hz grid -----------------------------------------------------------

grid_hz <- 100
categories <- c(
  "self", "otherdeer", "bird", "human", "fire", "inanimate",
  "ambiguous_animate"
)
animate_categories <- c("otherdeer", "bird", "human", "ambiguous_animate")

fire_scene_whole <- TRUE   # every valid sample in Scene 2 counts as fire

# Video: scenes and AOIs -------------------------------------------------------

# Seconds from VideoStimulusStart.
video_scenes <- tribble(
  ~Scene, ~start_s, ~end_s,
  "S1",   0.0,      211.0,
  "S2",   219.0,    240.1,
  "S3",   250.6,    308.7
)
video_screen_px <- c(width = 1920, height = 1080)
aoi_area_step_s <- 0.1
aoi_area_cell_px <- 5
video_max_sample_gap_s <- 1.5 / 120

# AOI name -> category, first match wins. Clash AOIs are not used.
video_aoi_map <- tribble(
  ~pattern,           ~category,
  "(?i)^clash",       NA,
  "(?i)fire",         "fire",
  "(?i)mirror",       "self",
  "(?i)^deer",        "otherdeer",
  "(?i)^bird",        "bird",
  "(?i)^human",       "human"
)

# While the clash-free AOI is on screen, the full AOI is not used.
video_aoi_clash_free <- c("Human3 -help" = "Human3")

# VR: Unity object -> category, first match wins -------------------------------

vr_object_map <- tribble(
  ~pattern,                          ~category,    ~source,
  "^Scene1\\.Mirror$",               "self",       "AOINote: Deer1_mirror",
  "^Scene1\\.NPC0[123]\\.NPC",       "otherdeer",  "AOINote: Deer2-6",
  "\\.Birds\\.",                     "bird",       "AOINote: Bird1; others",
  "\\.NPCHuman\\.Medical_Kit",       "inanimate",  "object, not a human",
  "\\.NPCHuman\\.",                  "human",      "AOINote: Human1-6",
  "^Scene2\\.",                      "fire",       "Firetrees and NPCDie",
  "^Scene3\\.NPC\\.",                "otherdeer",  "AOINote: Deer8-10",
  "\\.Food\\.",                      "inanimate",  "food patches and trees"
)
vr_max_sample_gap_s <- 0.05

# Exclusions (05_qc.R) ---------------------------------------------------------

min_usable_prop <- 0.5   # minimum share of valid gaze per scene

# First 40 sessions per condition by session time; no replacement.
planned_sessions_per_condition <- 40

video_max_val_accuracy_deg <- 1

# Relative speed index (Leiner, 2019) above 2 on a pre questionnaire.
max_relative_speed_index <- 2

excluded_by_decision <- c(
  P10 = "motion sickness (lab note)",
  P30 = "motion sickness (lab note)"
)

# Visits and transitions (06_measures.R) ---------------------------------------

gap_fill_s <- 0.075    # bridge short invalid gaps within one category
min_visit_s <- 0.100   # drop shorter visits

# Models (08_models.R) ---------------------------------------------------------

confirmatory_scenes <- c("S1", "S3")   # Scene 2 is fire only
beta_boundary_offset <- 0.001          # keeps shares inside (0, 1)
model_seed <- 20261113
