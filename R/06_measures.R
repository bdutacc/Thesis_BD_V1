# Gaze measures per participant and scene --------------------------------------

source("R/00_config.R")
source("R/utils.R")

scene_quality <- read_rds(file.path(dir_out, "scene_quality.rds"))
grid <-
  bind_rows(
    read_rds(file.path(dir_out, "video_grid.rds")),
    read_rds(file.path(dir_out, "vr_grid.rds"))
  ) %>%
  semi_join(filter(scene_quality, included), by = c("Part", "Scene"))

bin_s <- 1 / grid_hz

# Visits: runs of the same category -------------------------------------------

# Short invalid gaps are bridged; a longer gap ends a segment, and no
# transition is counted across it.
find_visits <- function(category) {
  runs <- rle(replace_na(category, ".invalid"))
  value <- runs$values
  run_length <- runs$lengths
  before <- lag(value)
  after <- lead(value)
  short_gap <- value == ".invalid" & run_length * bin_s <= gap_fill_s
  bridge <- short_gap & !is.na(before) & !is.na(after) & before == after &
    before != ".invalid"
  value[bridge] <- before[bridge]
  value[value == ".invalid" & !short_gap] <- ".gap"
  tibble(category = rep(value, run_length)) %>%
    mutate(run = consecutive_id(category)) %>%
    group_by(run) %>%
    summarise(category = first(category), duration_s = n() * bin_s,
              .groups = "drop") %>%
    filter(category == ".gap" |
             (category != ".invalid" & duration_s >= min_visit_s)) %>%
    mutate(run = consecutive_id(category)) %>%
    group_by(run) %>%
    summarise(category = first(category), duration_s = sum(duration_s),
              .groups = "drop") %>%
    mutate(segment = cumsum(category == ".gap")) %>%
    filter(category != ".gap") %>%
    select(category, duration_s, segment)
}

transition_entropy <- function(from, to) {
  if (length(from) == 0) return(NA_real_)
  tibble(from, to) %>%
    count(from, to) %>%
    group_by(from) %>%
    mutate(n_from = sum(n), p = n / n_from) %>%
    ungroup() %>%
    summarise(entropy = -sum(n_from / sum(n) * p * log2(p))) %>%
    pull(entropy)
}

# Visits per participant and scene ---------------------------------------------

visits <-
  grid %>%
  group_by(Part, Condition, Scene) %>%
  summarise(visit = list(find_visits(category)), .groups = "drop") %>%
  unnest(visit)

visit_pairs <-
  visits %>%
  group_by(Part, Condition, Scene, segment) %>%
  mutate(from = category, to = lead(category)) %>%
  ungroup() %>%
  filter(!is.na(to))

# Dwell per category -----------------------------------------------------------

all_cells <-
  grid %>%
  distinct(Part, Condition, Scene) %>%
  crossing(Category = categories)

dwell <-
  grid %>%
  filter(valid %in% TRUE) %>%
  count(Part, Condition, Scene, Category = category, name = "bins")

availability <-
  grid %>%
  filter(Condition == "Video", valid %in% TRUE) %>%
  pivot_longer(starts_with("available_"), names_to = "Category",
               names_prefix = "available_", values_to = "available") %>%
  filter(available %in% TRUE) %>%
  group_by(Part, Condition, Scene, Category) %>%
  summarise(
    available_s = n() * bin_s,
    dwell_when_available = mean(category == Category),
    .groups = "drop"
  )

# Shares are of valid gaze time, without the mirror (self).
dwell_by_category <-
  all_cells %>%
  left_join(dwell, by = c("Part", "Condition", "Scene", "Category")) %>%
  left_join(
    visits %>%
      group_by(Part, Condition, Scene, Category = category) %>%
      summarise(n_visits = n(), mean_visit_s = mean(duration_s),
                .groups = "drop"),
    by = c("Part", "Condition", "Scene", "Category")
  ) %>%
  left_join(availability, by = c("Part", "Condition", "Scene", "Category")) %>%
  left_join(
    select(scene_quality, Part, Scene, usable_s),
    by = c("Part", "Scene")
  ) %>%
  mutate(
    bins = replace_na(bins, 0),
    n_visits = replace_na(n_visits, 0L),
    dwell_s = bins * bin_s
  ) %>%
  group_by(Part, Scene) %>%
  mutate(
    self_s = sum(dwell_s[Category == "self"]),
    share_of_valid = dwell_s / usable_s,
    share_without_self = if_else(
      Category == "self", NA_real_, dwell_s / (usable_s - self_s)
    )
  ) %>%
  ungroup() %>%
  select(Part, Condition, Scene, Category, dwell_s, share_of_valid,
         share_without_self, n_visits, mean_visit_s, available_s,
         dwell_when_available)

# Measures per scene -----------------------------------------------------------

scene_measures <-
  dwell_by_category %>%
  group_by(Part, Condition, Scene) %>%
  summarise(
    share_animate = sum(share_without_self[Category %in% animate_categories]),
    share_animal = sum(
      share_without_self[Category %in% c("otherdeer", "bird")]
    ),
    share_otherdeer = share_without_self[Category == "otherdeer"],
    share_human = share_without_self[Category == "human"],
    n_visits = sum(n_visits),
    .groups = "drop"
  ) %>%
  left_join(
    select(scene_quality, Part, Scene, scene_s, usable_s, usable_prop),
    by = c("Part", "Scene")
  ) %>%
  left_join(
    visit_pairs %>%
      group_by(Part, Scene) %>%
      summarise(
        n_transitions = n(),
        transition_entropy = transition_entropy(from, to),
        .groups = "drop"
      ),
    by = c("Part", "Scene")
  ) %>%
  left_join(
    visits %>%
      group_by(Part, Scene) %>%
      summarise(n_categories_visited = n_distinct(category), .groups = "drop"),
    by = c("Part", "Scene")
  ) %>%
  mutate(
    n_transitions = replace_na(n_transitions, 0L),
    transitions_per_min = n_transitions / (usable_s / 60)
  ) %>%
  select(Part, Condition, Scene, scene_s, usable_s, usable_prop,
         share_animate, share_animal, share_otherdeer, share_human, n_visits,
         n_transitions, transitions_per_min, transition_entropy,
         n_categories_visited)

# Save -------------------------------------------------------------------------

save_data(dwell_by_category, "dwell_by_category")
save_data(scene_measures, "scene_measures")

scene_measures %>%
  group_by(Condition, Scene) %>%
  summarise(
    n = n(),
    share_animate = round(mean(share_animate), 3),
    share_human = round(mean(share_human), 3),
    .groups = "drop"
  ) %>%
  print()
