# Quality checks and exclusions ------------------------------------------------

source("R/00_config.R")
source("R/utils.R")

sessions <- read_rds(file.path(dir_out, "sessions.rds"))
survey_selection <- read_rds(file.path(dir_out, "survey_selection.rds"))
qc_flags <- read_rds(file.path(dir_out, "qc_flags.rds"))
grid <- bind_rows(
  read_rds(file.path(dir_out, "video_grid.rds")),
  read_rds(file.path(dir_out, "vr_grid.rds"))
)

# Planned sample ---------------------------------------------------------------

# First 40 sessions per condition; excluded sessions are not replaced.
planned_sessions <-
  sessions %>%
  mutate(session_time = coalesce(narrative_start_utc, session_start_xlsx)) %>%
  arrange(Condition, session_time) %>%
  group_by(Condition) %>%
  mutate(session_order = row_number()) %>%
  ungroup() %>%
  filter(session_order <= planned_sessions_per_condition)

# Questionnaire completion speed -----------------------------------------------

# Relative speed index (Leiner, 2019): median duration / own duration.
speed_index <-
  survey_selection %>%
  filter(Phase == "pre", decision == "use", Part %in% planned_sessions$Part) %>%
  mutate(questionnaire = str_remove(Response, ":.*")) %>%
  group_by(questionnaire) %>%
  mutate(speed_index = median(duration_s, na.rm = TRUE) / duration_s) %>%
  group_by(Part) %>%
  summarise(max_speed_index = max(speed_index, na.rm = TRUE), .groups = "drop")

# Participant level ------------------------------------------------------------

participant_inclusion <-
  planned_sessions %>%
  left_join(speed_index, by = "Part") %>%
  mutate(
    has_grid = Part %in% grid$Part,
    reason = case_when(
      Part %in% names(excluded_by_decision) ~
        unname(excluded_by_decision[Part]),
      Condition == "Video" & is.na(video_file) ~ "no Tobii export",
      Condition == "Video" &
        video_val_accuracy_deg > video_max_val_accuracy_deg ~
        sprintf("validation accuracy above %g degree",
                video_max_val_accuracy_deg),
      Condition == "VR" & is.na(unity_log) ~ "no Unity log",
      Condition == "VR" & is.na(imotions_file) ~
        "no iMotions recording (gaze validity unknown)",
      Condition == "VR" & n_unity_gaze_events < vr_min_gaze_events ~
        "eye tracking failed (almost no Unity gaze events)",
      !has_grid ~ "no gaze grid",
      max_speed_index > max_relative_speed_index ~
        "questionnaire completed more than twice as fast as the median",
      TRUE ~ NA_character_
    ),
    included = is.na(reason)
  ) %>%
  select(Part, Condition, included, reason, session_order,
         narrative_start_local, usable_xlsx, max_speed_index,
         video_cal_accuracy_deg, video_val_accuracy_deg, imotions_delay_s,
         s1_lag_s, n_unity_gaze_events)

# Scene level ------------------------------------------------------------------

scene_quality <-
  grid %>%
  filter(!is.na(Scene)) %>%
  group_by(Part, Condition, Scene) %>%
  summarise(
    scene_s = n() / grid_hz,
    validity_known = any(!is.na(valid)),
    usable_s = sum(valid %in% TRUE) / grid_hz,
    usable_prop = usable_s / scene_s,
    .groups = "drop"
  ) %>%
  inner_join(
    select(participant_inclusion, Part, part_included = included,
           part_reason = reason),
    by = "Part"
  ) %>%
  mutate(
    reason = case_when(
      !part_included ~ paste("participant:", part_reason),
      usable_prop < min_usable_prop ~
        sprintf("only %.0f%% valid gaze", 100 * usable_prop),
      TRUE ~ NA_character_
    ),
    included = is.na(reason)
  ) %>%
  select(Part, Condition, Scene, included, reason, scene_s, usable_s,
         usable_prop, validity_known)

# Flags and save ---------------------------------------------------------------

qc_flags <- bind_rows(
  filter(qc_flags, step != "05_qc"),
  participant_inclusion %>%
    filter(!included) %>%
    transmute(Part, step = "05_qc", issue = paste("excluded:", reason)),
  scene_quality %>%
    filter(!included, !str_starts(reason, "participant")) %>%
    transmute(Part, step = "05_qc",
              issue = paste(Scene, "excluded:", reason))
)

save_data(participant_inclusion, "participant_inclusion")
save_data(scene_quality, "scene_quality")
save_data(qc_flags, "qc_flags")
save_table(participant_inclusion, "participant_inclusion")
save_table(qc_flags, "qc_flags")

participant_inclusion %>%
  count(Condition, included) %>%
  print()
scene_quality %>%
  count(Condition, Scene, included) %>%
  pivot_wider(names_from = included, values_from = n, values_fill = 0,
              names_prefix = "included_") %>%
  print()
