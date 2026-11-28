# Video eye tracking: from Tobii samples to the common 100 Hz grid -------------

source("R/00_config.R")
source("R/utils.R")

sessions <- read_rds(file.path(dir_out, "sessions.rds"))

# Read the samples of one export ---------------------------------------------

read_video_samples <- function(file) {
  cache <- file.path(
    dir_cache,
    paste0("samples_", str_remove(basename(file), "\\.xlsx$"), ".rds")
  )
  if (file.exists(cache) && file.mtime(cache) > file.mtime(file)) {
    return(read_rds(cache))
  }
  message("reading samples ", basename(file))
  columns <- names(read_excel(file, n_max = 0))
  types <- case_when(
    str_detect(columns, "^AOI hit \\[") ~ "numeric",
    str_detect(columns, "^Recording timestamp \\[") ~ "numeric",
    str_detect(columns, "^Gaze point [XY] \\[DACS px\\]$") ~ "numeric",
    columns == "Event" ~ "text",
    TRUE ~ "skip"
  )
  samples <- read_excel(file, col_types = types, guess_max = 1e5)
  names(samples) <- columns[types != "skip"] %>%
    str_replace("^Recording timestamp.*", "ts_us") %>%
    str_replace("^Gaze point X.*", "gaze_x") %>%
    str_replace("^Gaze point Y.*", "gaze_y") %>%
    str_replace("^Event$", "event") %>%
    str_replace("^AOI hit \\[.* - (.*)\\]$", "aoi_\\1")
  samples <- samples %>%
    mutate(across(starts_with("aoi_"), as.integer))
  write_rds(samples, cache, compress = "gz")
  samples
}

# AOI columns -> one category per sample ---------------------------------------

aoi_category <- function(aoi_names) {
  map_chr(aoi_names, function(aoi) {
    hit <- str_detect(aoi, video_aoi_map$pattern)
    if (any(hit)) video_aoi_map$category[which(hit)[1]] else "UNMAPPED"
  })
}

use_clash_free_aois <- function(samples) {
  reduce2(
    paste0("aoi_", names(video_aoi_clash_free)),
    paste0("aoi_", video_aoi_clash_free),
    function(samples, full_column, free_column) {
      if (!all(c(full_column, free_column) %in% names(samples))) {
        return(samples)
      }
      mutate(samples, "{full_column}" := if_else(
        coalesce(.data[[free_column]], -1L) >= 0L,
        NA_integer_, .data[[full_column]]
      ))
    },
    .init = samples
  )
}

video_samples_to_grid <- function(file, Part, video_start_s) {
  samples <- read_video_samples(file) %>%
    use_clash_free_aois()
  aoi_columns <- str_subset(names(samples), "^aoi_")
  aoi_map <- tibble(
    aoi = aoi_columns,
    category = aoi_category(str_remove(aoi_columns, "^aoi_"))
  )
  if (any(aoi_map$category %in% "UNMAPPED")) {
    stop(Part, ": AOI without category in video_aoi_map: ",
         paste(aoi_map$aoi[aoi_map$category %in% "UNMAPPED"], collapse = ", "))
  }
  used <- filter(aoi_map, !is.na(category))

  used_categories <- unique(used$category)
  hit <- map(used_categories, function(k) {
    rowSums(samples[used$aoi[used$category == k]] == 1, na.rm = TRUE) > 0
  }) %>%
    set_names(used_categories) %>%
    as_tibble()
  on_screen <- map(used_categories, function(k) {
    rowSums(samples[used$aoi[used$category == k]] >= 0, na.rm = TRUE) > 0
  }) %>%
    set_names(paste0("available_", used_categories)) %>%
    as_tibble()

  # Overlapping AOIs: the category entered last counts.
  run_start <- map(hit, function(on) {
    start <- if_else(on & !lag(on, default = FALSE), seq_along(on), 0L)
    if_else(on, cummax(start), -1L)
  }) %>%
    as_tibble()

  per_sample <- tibble(
    sample = seq_len(nrow(samples)),
    n_hit = rowSums(hit),
    hit_category = used_categories[max.col(as.matrix(run_start), "first")]
  ) %>%
    bind_cols(select(on_screen, any_of(paste0(
      "available_", c("self", "otherdeer", "bird", "human")
    ))))

  samples <- samples %>%
    mutate(
      sample = row_number(),
      t_s = ts_us / 1e6 - video_start_s,
      valid = !is.na(gaze_x) & !is.na(gaze_y) &
        between(gaze_x, 0, video_screen_px[["width"]]) &
        between(gaze_y, 0, video_screen_px[["height"]])
    ) %>%
    left_join(per_sample, by = "sample") %>%
    filter(t_s >= 0, t_s <= max(video_scenes$end_s)) %>%
    mutate(
      category = case_when(
        !valid ~ NA_character_,
        n_hit == 0 ~ "inanimate",          # valid gaze on no animate AOI
        TRUE ~ hit_category                # one category, or the last entered
      )
    )

# Each grid bin takes the last sample; no sample close by = invalid.
  grid <- tibble(t_s = seq(0, max(video_scenes$end_s), by = 1 / grid_hz)) %>%
    mutate(
      sample_row = findInterval(t_s, samples$t_s),
      sample_row = if_else(sample_row == 0, NA_integer_, sample_row),
      gap_s = t_s - samples$t_s[sample_row]
    )
  grid %>%
    bind_cols(
      samples[grid$sample_row, ] %>%
        select(valid, category, starts_with("available_"))
    ) %>%
    mutate(
      Part = Part,
      valid = !is.na(gap_s) & gap_s <= video_max_sample_gap_s & valid,
      category = if_else(valid, category, NA_character_)
    ) %>%
    select(-sample_row, -gap_s)
}

# Build the grid for every video participant -----------------------------------

video_parts <- sessions %>%
  filter(Condition == "Video", !is.na(video_file))

video_grid <-
  video_parts %>%
  select(Part, video_file, video_start_s, narrative_start_utc) %>%
  pmap_dfr(function(Part, video_file, video_start_s, narrative_start_utc) {
    video_samples_to_grid(
      file.path(path_video, video_file), Part, video_start_s
    ) %>%
      mutate(time_utc = narrative_start_utc + t_s)
  }) %>%
  mutate(
    Condition = "Video",
    Scene = case_when(
      t_s >= video_scenes$start_s[1] & t_s < video_scenes$end_s[1] ~ "S1",
      t_s >= video_scenes$start_s[2] & t_s < video_scenes$end_s[2] ~ "S2",
      t_s >= video_scenes$start_s[3] & t_s <= video_scenes$end_s[3] ~ "S3",
      TRUE ~ NA_character_                  # transition between scenes
    ),
    category = if_else(
      fire_scene_whole & Scene %in% "S2" & valid, "fire", category
    )
  ) %>%
  select(Part, Condition, t_s, time_utc, Scene, valid, category,
         starts_with("available_"))

# AOI area ---------------------------------------------------------------------

# Share of the screen covered by each AOI category (5 px cells, every 0.1 s).
area_categories <- c("self", "otherdeer", "bird", "human")

aoi_shapes <-
  jsonlite::read_json(path_video_aois)$Aois %>%
  map_dfr(function(aoi) {
    map_dfr(seq_along(aoi$KeyFrames), function(k) {
      frame <- aoi$KeyFrames[[k]]
      tibble(
        aoi = aoi$Name,
        key_frame = k,
        time_s = frame$Seconds,
        active = frame$IsActive,
        x = map_dbl(frame$Vertices, "X"),
        y = map_dbl(frame$Vertices, "Y")
      )
    })
  }) %>%
  mutate(category = aoi_category(aoi)) %>%
  filter(category %in% area_categories)

polygon_at <- function(shape, t) {
  times <- unique(shape$time_s)
  k <- findInterval(t, times)
  if (k == 0) return(NULL)
  from <- shape[shape$time_s == times[k], ]
  if (!from$active[1]) return(NULL)
  if (k < length(times)) {
    to <- shape[shape$time_s == times[k + 1], ]
    if (nrow(to) == nrow(from)) {
      w <- (t - times[k]) / (times[k + 1] - times[k])
      from$x <- from$x + w * (to$x - from$x)
      from$y <- from$y + w * (to$y - from$y)
    }
  }
  from
}

cell_x <- seq(aoi_area_cell_px / 2, video_screen_px[["width"]],
              by = aoi_area_cell_px)
cell_y <- seq(aoi_area_cell_px / 2, video_screen_px[["height"]],
              by = aoi_area_cell_px)
cells <- expand_grid(cy = cell_y, cx = cell_x)
n_cells <- nrow(cells)

cells_inside <- function(polygon) {
  x <- polygon$x
  y <- polygon$y
  candidates <- which(
    cells$cx >= min(x) & cells$cx <= max(x) &
      cells$cy >= min(y) & cells$cy <= max(y)
  )
  px <- cells$cx[candidates]
  py <- cells$cy[candidates]
  inside <- rep(FALSE, length(candidates))
  j <- length(x)
  for (i in seq_along(x)) {
    crosses <- ((y[i] > py) != (y[j] > py)) &
      (px < (x[j] - x[i]) * (py - y[i]) / (y[j] - y[i]) + x[i])
    inside <- xor(inside, crosses %in% TRUE)
    j <- i
  }
  candidates[inside]
}

shapes_by_aoi <- split(aoi_shapes, aoi_shapes$aoi)

area_at <- function(t) {
  covered <- set_names(vector("list", length(area_categories)),
                       area_categories)
  for (shape in shapes_by_aoi) {
    polygon <- polygon_at(shape, t)
    if (!is.null(polygon)) {
      category <- shape$category[1]
      covered[[category]] <- c(covered[[category]], cells_inside(polygon))
    }
  }
  animate <- unique(unlist(covered[c("otherdeer", "bird", "human")]))
  tibble(
    t_s = t,
    area_self = length(unique(covered$self)) / n_cells,
    area_otherdeer = length(unique(covered$otherdeer)) / n_cells,
    area_bird = length(unique(covered$bird)) / n_cells,
    area_human = length(unique(covered$human)) / n_cells,
    area_animate = length(animate) / n_cells
  )
}

video_aoi_area <-
  seq(0, max(video_scenes$end_s), by = aoi_area_step_s) %>%
  map_dfr(area_at)

# Save -------------------------------------------------------------------------

write_rds(video_grid, file.path(dir_out, "video_grid.rds"), compress = "gz")
save_data(video_aoi_area, "video_aoi_area")
message(
  "03_video: grid for ", n_distinct(video_grid$Part), " participants, ",
  nrow(video_grid), " rows (output/video_grid.rds)"
)
