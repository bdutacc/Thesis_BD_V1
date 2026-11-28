# Sessions: participants, their files and their narrative start times ----------

source("R/00_config.R")
source("R/utils.R")

# Participants.xlsx: video sessions --------------------------------------------

# Read as a list: the start column mixes Excel dates and text.
cell_text <- function(cell) {
  if (is.null(cell) || all(is.na(cell))) return(NA_character_)
  if (inherits(cell, "POSIXct")) {
    return(format(cell, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  }
  str_trim(as.character(cell[1]))
}

schedule <-
  read_excel(
    path_participants,
    sheet = "Clean List",
    col_types = "list",
    .name_repair = "unique_quiet"
  ) %>%
  select(
    Part = starts_with("Participant ID"),
    usable_xlsx = starts_with("Usable"),
    Condition = starts_with("Condition"),
    session_start_xlsx = starts_with("Start")
  ) %>%
  mutate(across(everything(), function(column) map_chr(column, cell_text))) %>%
  filter(str_detect(Part, "^C[0-9]+")) %>%
  mutate(
    Part = norm_part(Part),
    Condition = "Video",
    session_start_xlsx = parse_date_time(
      session_start_xlsx,
      orders = c("Ymd HMS", "dmY HM"),
      tz = tz_local
    )
  )

# Tobii video exports: start times and VideoStimulusStart ----------------------

# Only the needed columns; cached in output/cache.
read_tobii <- function(file) {
  cache <- file.path(
    dir_cache,
    paste0("tobii_", str_remove(basename(file), "\\.xlsx$"), ".rds")
  )
  if (file.exists(cache) && file.mtime(cache) > file.mtime(file)) {
    return(read_rds(cache))
  }
  message("reading ", basename(file))
  columns <- names(read_excel(file, n_max = 0))
  new_names <- c(
    "^Participant name$" = "participant",
    "^Recording name$" = "recording",
    "^Recording date$" = "date",
    "^Recording date UTC$" = "date_utc",
    "^Recording start time$" = "start",
    "^Recording start time UTC$" = "start_utc",
    "^Recording timestamp \\[" = "ts_us",
    "^Eyetracker timestamp \\[" = "et_us",
    "^Event$" = "event",
    "^Average calibration accuracy \\[[^a-z]+\\]$" = "cal_accuracy_deg",
    "^Average validation accuracy \\[[^a-z]+\\]$" = "val_accuracy_deg"
  )
  short <- map_chr(columns, function(column) {
    hit <- str_detect(column, names(new_names))
    if (any(hit)) new_names[[which(hit)[1]]] else NA_character_
  })
  types <- case_when(
    is.na(short) ~ "skip",
    str_detect(short, "_us$|_deg$") ~ "numeric",
    TRUE ~ "text"
  )
  samples <- read_excel(file, col_types = types, guess_max = 1e5)
  names(samples) <- short[!is.na(short)]
  write_rds(samples, cache, compress = "gz")
  samples
}

summarise_tobii <- function(samples) {
  samples %>%
    summarise(
      Part = norm_part(first(na.omit(participant))),
      n_participant_names = n_distinct(na.omit(participant)),
      tobii_recording = first(recording),
      tobii_start_local = dmy_hms(
        paste(first(date), first(start)),
        tz = tz_local
      ),
      tobii_start_utc = dmy_hms(
        paste(first(date_utc), first(start_utc)),
        tz = "UTC"
      ),
      n_video_start = sum(event == "VideoStimulusStart", na.rm = TRUE),
      video_start_s = first(ts_us[event %in% "VideoStimulusStart"]) / 1e6,
      video_length_s = first(ts_us[event %in% "VideoStimulusEnd"]) / 1e6 -
        video_start_s,
      sample_interval_us = median(diff(ts_us[!is.na(et_us)])),
      video_cal_accuracy_deg = first(cal_accuracy_deg),
      video_val_accuracy_deg = first(val_accuracy_deg)
    )
}

# Exports that cannot be opened are skipped and listed in qc_flags.
tobii_files <-
  tibble(
    path = list.files(path_video, pattern = "\\.xlsx$", full.names = TRUE)
  ) %>%
  filter(!str_starts(basename(path), "~\\$")) %>%
  mutate(
    video_file = basename(path),
    summary = map(path, possibly(~ summarise_tobii(read_tobii(.x)), NULL))
  )

unreadable_exports <-
  tobii_files$video_file[map_lgl(tobii_files$summary, is.null)]

tobii_files <-
  tobii_files %>%
  unnest(summary) %>%
  select(-path) %>%
  mutate(narrative_start_utc = tobii_start_utc + video_start_s)

# Unity logs: narrative start, scene transitions, gaze events ------------------

read_unity <- function(file) {
  name_parts <- str_match(
    basename(file),
    "PlayLog_(\\d{4}-\\d\\d-\\d\\d)_\\d\\d-\\d\\d-\\d\\d_P(\\d+)\\.log$"
  )
  tibble(text = read_lines(file)) %>%
    filter(str_detect(text, "^\\[\\d\\d:\\d\\d:\\d\\d\\.\\d+\\]")) %>%
    mutate(
      Part = sprintf("P%02d", as.integer(name_parts[3])),
      unity_log = basename(file),
      day = ymd(name_parts[2], tz = tz_local),
      clock_s = text %>%
        str_extract("\\d\\d:\\d\\d:\\d\\d\\.\\d+") %>%
        hms() %>%
        period_to_seconds()
    )
}

unity_lines <-
  list.files(
    path_unity,
    pattern = "^PlayLog_.*_P\\d+\\.log$",
    full.names = TRUE
  ) %>%
  map_dfr(read_unity)

unity_transitions <-
  unity_lines %>%
  filter(str_detect(text, "Starting transition at")) %>%
  group_by(Part) %>%
  mutate(
    Transition = row_number(),
    unity_s = text %>%
      str_extract("(?<=Starting transition at )[0-9,\\.]+") %>%
      str_replace(",", ".") %>%
      as.numeric()
  ) %>%
  ungroup()

unity_logs <-
  unity_lines %>%
  group_by(Part, unity_log, day) %>%
  summarise(
    start_clock_s = first(
      clock_s[str_detect(text, "Starting animation sequence")]
    ),
    end_clock_s = first(
      clock_s[str_detect(text, "Animation sequence completed")]
    ),
    last_clock_s = last(clock_s),
    n_unity_gaze_events = sum(str_count(text, "GAZE:(ENTER|EXIT):")),
    .groups = "drop"
  ) %>%
  left_join(
    unity_transitions %>%
      filter(Transition <= 2) %>%
      select(Part, Transition, clock_s, unity_s) %>%
      pivot_wider(names_from = Transition, values_from = c(clock_s, unity_s)),
    by = "Part"
  ) %>%
  mutate(
    narrative_start_utc = with_tz(day + start_clock_s, "UTC"),
    s1_lag_s = (clock_s_1 - start_clock_s) - unity_s_1
  )

# Scene 1 in VR starts with ~70 s of free exploration. Only the last part,
# as long as video Scene 1, is analysed. Transitions last 8 s.
video_s1_length_s <-
  with(video_scenes, end_s[Scene == "S1"] - start_s[Scene == "S1"])

vr_scene_times <-
  unity_logs %>%
  transmute(
    Part,
    S1_start = pmax(0, (clock_s_1 - start_clock_s) - video_s1_length_s),
    S1_end = clock_s_1 - start_clock_s,
    S2_start = S1_end + 8,
    S2_end = clock_s_2 - start_clock_s,
    S3_start = S2_end + 8,
    S3_end = coalesce(end_clock_s, last_clock_s) - start_clock_s
  ) %>%
  pivot_longer(-Part, names_to = c("Scene", ".value"), names_sep = "_") %>%
  rename(start_s = start, end_s = end)

# iMotions exports: respondent and recording start -----------------------------

# File names are NNN_XX.csv, XX = P number.
read_imotions_header <- function(file) {
  header <- read_lines(file, n_max = 15)
  recording <- header %>%
    str_subset("^#Recording time") %>%
    str_match("Date: ([0-9/]+),Time: ([0-9:\\.]+) ([+-][0-9]{2}):([0-9]{2})")
  tibble(
    imotions_file = basename(file),
    respondent_in_name = str_match(basename(file), "^\\d{3}_(.+)\\.csv$")[, 2],
    respondent_in_header = header %>%
      str_subset("Respondent Name") %>%
      str_match("Respondent Name,([^,]*)") %>%
      .[, 2] %>%
      str_trim(),
    imotions_start_utc =
      dmy_hms(paste(recording[2], recording[3]), tz = "UTC") -
      hours(as.integer(recording[4])) -
      minutes(as.integer(recording[5]) * sign(as.integer(recording[4])))
  )
}

imotions_files <-
  list.files(
    path_imotions,
    pattern = "^\\d{3}_.+\\.csv$",
    full.names = TRUE
  ) %>%
  map_dfr(read_imotions_header) %>%
  mutate(
    is_test = respondent_in_name %in% test_respondents |
      !str_detect(respondent_in_name, "^[0-9]{1,2}$"),
    Part = if_else(
      is_test,
      NA_character_,
      sprintf("P%02d", suppressWarnings(as.integer(respondent_in_name)))
    )
  )

# One table of participants ----------------------------------------------------

video_sessions <-
  schedule %>%
  full_join(tobii_files, by = "Part") %>%
  filter(!is.na(video_file) | session_start_xlsx < now()) %>%
  mutate(
    Condition = "Video",
    survey_reference = session_start_xlsx
  )

vr_sessions <-
  unity_logs %>%
  select(
    Part, unity_log, narrative_start_utc, s1_lag_s, n_unity_gaze_events
  ) %>%
  full_join(
    imotions_files %>%
      filter(!is_test) %>%
      select(Part, imotions_file, imotions_start_utc),
    by = "Part"
  ) %>%
  mutate(
    Condition = "VR",
    imotions_delay_s = as.numeric(imotions_start_utc - narrative_start_utc,
                                  units = "secs"),
    survey_reference = with_tz(narrative_start_utc, tz_local)
  ) %>%
  select(-imotions_start_utc)

sessions <-
  bind_rows(video_sessions, vr_sessions) %>%
  mutate(
    narrative_start_local = format_ms(narrative_start_utc, tz_local),
    survey_reference = with_tz(survey_reference, tz_local),
    across(c(imotions_delay_s, s1_lag_s), ~ round(.x, 3)),
    across(c(video_start_s, video_length_s), ~ round(.x, 6))
  ) %>%
  select(
    Part, Condition, usable_xlsx, session_start_xlsx, narrative_start_local,
    narrative_start_utc, survey_reference, video_file, tobii_recording,
    video_start_s, video_length_s, video_cal_accuracy_deg,
    video_val_accuracy_deg, unity_log, imotions_file, imotions_delay_s,
    s1_lag_s, n_unity_gaze_events
  ) %>%
  arrange(Condition, Part)

# Quality checks ---------------------------------------------------------------

flag <- function(table, issue) {
  table %>%
    transmute(Part, step = "01_sessions", issue = {{ issue }})
}

qc_flags <- bind_rows(
  tibble(Part = NA_character_, video_file = unreadable_exports) %>%
    flag(paste("Tobii export could not be opened:", video_file)),
  tobii_files %>%
    filter(n_participant_names != 1) %>%
    flag(paste(video_file, "has", n_participant_names, "participant names")),
  tobii_files %>%
    filter(
      abs(as.numeric(difftime(tobii_start_local, tobii_start_utc,
                              units = "secs"))) >= 1
    ) %>%
    flag("Tobii local and UTC start disagree with Dutch time zone"),
  tobii_files %>%
    filter(n_video_start != 1) %>%
    flag(paste(n_video_start, "VideoStimulusStart events")),
  tobii_files %>%
    filter(
      !(abs(video_length_s - video_expected_length_s) <= video_length_tol_s)
    ) %>%
    flag(sprintf("video length %.2f s", video_length_s)),
  tobii_files %>%
    filter(abs(sample_interval_us - video_sample_us) > 5) %>%
    flag(sprintf("median sample interval %.0f us", sample_interval_us)),
  tobii_files %>%
    count(Part) %>%
    filter(n > 1) %>%
    flag("more than one Tobii export"),
  video_sessions %>%
    filter(is.na(video_file), session_start_xlsx < now()) %>%
    flag("session in Participants.xlsx but no Tobii export"),
  tibble(
    unity_log = list.files(path_unity, pattern = "^PlayLog_.*\\.log$")
  ) %>%
    filter(
      !str_detect(unity_log, "_P\\d+\\.log$"),
      !unity_log %in% pilot_unity_logs
    ) %>%
    mutate(Part = NA_character_) %>%
    flag(paste("Unity log without participant code:", unity_log)),
  unity_transitions %>%
    count(Part) %>%
    filter(n != 2) %>%
    flag(paste(n, "'Starting transition' lines (first two used)")),
  unity_logs %>%
    filter(is.na(end_clock_s)) %>%
    flag(paste("Unity log has no 'Animation sequence completed' line:",
               "Scene 3 ends with the last log line")),
  unity_logs %>%
    filter(n_unity_gaze_events < vr_min_gaze_events) %>%
    flag(paste("only", n_unity_gaze_events, "Unity gaze events")),
  unity_logs %>%
    filter(s1_lag_s > vr_lag_flag_s) %>%
    flag(sprintf("Unity clock %.1f s behind wall clock in Scene 1", s1_lag_s)),
  imotions_files %>%
    filter(respondent_in_name != respondent_in_header) %>%
    mutate(Part = respondent_in_name) %>%
    flag(paste(imotions_file, ": header says", respondent_in_header)),
  imotions_files %>%
    filter(is_test) %>%
    mutate(Part = respondent_in_name) %>%
    flag(paste(imotions_file, "is a test recording")),
  vr_sessions %>%
    filter(is.na(unity_log)) %>%
    flag("iMotions recording without Unity log"),
  vr_sessions %>%
    filter(is.na(imotions_file)) %>%
    flag("Unity log without iMotions recording"),
  vr_sessions %>%
    filter(!between(imotions_delay_s, 0, vr_max_imotions_delay_s)) %>%
    flag(sprintf("iMotions starts %.1f s after Unity: check", imotions_delay_s))
)

# Save -------------------------------------------------------------------------

save_data(sessions, "sessions")
save_data(vr_scene_times, "vr_scene_times")
save_data(qc_flags, "qc_flags")

message(
  "01_sessions: ", sum(sessions$Condition == "Video"), " video and ",
  sum(sessions$Condition == "VR"), " VR participants; ",
  nrow(qc_flags), " QC flags"
)
if (length(unreadable_exports) > 0) {
  warning("Tobii exports skipped (could not be opened): ",
          paste(unreadable_exports, collapse = ", "))
}
