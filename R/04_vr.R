# VR eye tracking: from Unity gaze events and iMotions samples to the grid -----

source("R/00_config.R")
source("R/utils.R")

sessions <- read_rds(file.path(dir_out, "sessions.rds"))
vr_scene_times <- read_rds(file.path(dir_out, "vr_scene_times.rds"))

# Unity gaze events -> intervals -----------------------------------------------

read_unity_gaze <- function(Part, unity_log, narrative_start_utc) {
  day <- str_match(unity_log, "PlayLog_(\\d{4}-\\d\\d-\\d\\d)")[, 2]
  read_lines(file.path(path_unity, unity_log)) %>%
    str_subset("\\[ExternalEvents\\] Sending datagram") %>%
    tibble(text = .) %>%
    mutate(
      clock = str_extract(text, "\\d\\d:\\d\\d:\\d\\d\\.\\d+"),
      time_utc = with_tz(ymd_hms(paste(day, clock), tz = tz_local), "UTC"),
      t_s = as.numeric(time_utc - narrative_start_utc, units = "secs"),
      event = str_extract_all(text, "GAZE:(ENTER|EXIT):[^;]+")
    ) %>%
    select(t_s, event) %>%
    unnest(event) %>%
    mutate(
      Part = Part,
      kind = str_match(event, "GAZE:(ENTER|EXIT):")[, 2],
      object = str_trim(str_remove(event, "GAZE:(ENTER|EXIT):"))
    ) %>%
    select(Part, t_s, kind, object)
}

# A visit ends at the EXIT of the same object or at the next ENTER.
events_to_intervals <- function(events) {
  enters <- events %>%
    mutate(row = row_number()) %>%
    filter(kind == "ENTER")
  enters %>%
    mutate(
      next_enter_t = lead(t_s),
      exit_t = map2_dbl(row, object, function(r, o) {
        later <- events$t_s[events$kind == "EXIT" & events$object == o &
                              seq_len(nrow(events)) > r]
        if (length(later) == 0) NA_real_ else later[1]
      }),
      end_s = pmin(exit_t, next_enter_t, na.rm = TRUE),
      end_s = coalesce(end_s, t_s)        # ENTER never closed: no duration
    ) %>%
    transmute(Part, object, start_s = t_s, end_s)
}

object_category <- function(object) {
  map_chr(object, function(o) {
    hit <- str_detect(o, vr_object_map$pattern)
    if (any(hit)) vr_object_map$category[which(hit)[1]] else "UNMAPPED"
  })
}

vr_parts <- sessions %>%
  filter(Condition == "VR", !is.na(unity_log))

vr_gaze_events <-
  vr_parts %>%
  select(Part, unity_log, narrative_start_utc) %>%
  pmap_dfr(read_unity_gaze)

vr_gaze_visits <-
  vr_gaze_events %>%
  split(.$Part) %>%
  map_dfr(events_to_intervals) %>%
  mutate(
    object_base = str_remove(object, " \\(\\d+\\)$"),
    category = object_category(object_base),
    category = if_else(category == "UNMAPPED", "inanimate", category)
  )

vr_object_counts <-
  vr_gaze_visits %>%
  mutate(mapped = object_category(object_base) != "UNMAPPED") %>%
  group_by(object_base, category, mapped) %>%
  summarise(
    n_visits = n(),
    n_participants = n_distinct(Part),
    .groups = "drop"
  ) %>%
  arrange(category, object_base)

# iMotions samples -> validity -------------------------------------------------

# iMotions gives only validity; the gaze target comes from Unity.
read_imotions_validity <- function(Part, imotions_file, imotions_delay_s) {
  file <- file.path(path_imotions, imotions_file)
  header_lines <- read_lines(file, n_max = 60)
  skip <- which(str_starts(header_lines, "Row,"))[1] - 1
  read_csv(
    file,
    skip = skip,
    col_select = c(Timestamp, ET_GazeLeftx, `Gaze X`, `Gaze Y`),
    show_col_types = FALSE
  ) %>%
    filter(!is.na(ET_GazeLeftx)) %>%
    transmute(
      Part = Part,
      t_s = imotions_delay_s + Timestamp / 1000,
      valid = !is.na(`Gaze X`) & !is.na(`Gaze Y`) &
        `Gaze X` >= 0 & `Gaze Y` >= 0
    ) %>%
    arrange(t_s)
}

# Build the grid for one participant -------------------------------------------

vr_to_grid <- function(Part, imotions_file, imotions_delay_s) {
  scenes <- filter(vr_scene_times, Part == !!Part)
  end_s <- max(scenes$end_s, na.rm = TRUE)
  visits <- filter(vr_gaze_visits, Part == !!Part)
  grid <- tibble(Part = Part, t_s = seq(0, end_s, by = 1 / grid_hz))

  which_visit <- findInterval(grid$t_s, visits$start_s)
  inside <- which_visit > 0 &
    grid$t_s < visits$end_s[pmax(which_visit, 1)]
  grid$hit_category <- if_else(
    inside, visits$category[pmax(which_visit, 1)], "inanimate"
  )

  if (is.na(imotions_file)) {
    grid$valid <- NA
  } else {
    samples <- read_imotions_validity(Part, imotions_file, imotions_delay_s)
    row <- findInterval(grid$t_s, samples$t_s)
    gap_s <- grid$t_s - samples$t_s[pmax(row, 1)]
    grid$valid <- row > 0 & gap_s <= vr_max_sample_gap_s &
      samples$valid[pmax(row, 1)]
  }

  grid %>%
    mutate(
      Scene = case_when(
        t_s >= scenes$start_s[1] & t_s < scenes$end_s[1] ~ "S1",
        t_s >= scenes$start_s[2] & t_s < scenes$end_s[2] ~ "S2",
        t_s >= scenes$start_s[3] & t_s <= scenes$end_s[3] ~ "S3",
        TRUE ~ NA_character_                # transition between scenes
      ),
      category = case_when(
        valid %in% FALSE ~ NA_character_,
        fire_scene_whole & Scene %in% "S2" ~ "fire",
        TRUE ~ hit_category
      )
    ) %>%
    select(-hit_category)
}

vr_grid <-
  vr_parts %>%
  filter(Part %in% vr_scene_times$Part) %>%
  select(Part, imotions_file, imotions_delay_s) %>%
  pmap_dfr(vr_to_grid) %>%
  left_join(select(sessions, Part, narrative_start_utc), by = "Part") %>%
  mutate(
    Condition = "VR",
    time_utc = narrative_start_utc + t_s
  ) %>%
  select(Part, Condition, t_s, time_utc, Scene, valid, category)

# Save -------------------------------------------------------------------------

write_rds(vr_grid, file.path(dir_out, "vr_grid.rds"), compress = "gz")
save_table(vr_object_counts, "vr_object_counts")

message(
  "04_vr: grid for ", n_distinct(vr_grid$Part), " participants (",
  n_distinct(vr_grid$Part[!is.na(vr_grid$valid)]), " with iMotions validity); ",
  sum(!vr_object_counts$mapped), " Unity objects not in vr_object_map ",
  "(counted as inanimate, see output/vr_object_counts.csv)"
)
