# Analysis data ----------------------------------------------------------------

source("R/00_config.R")
source("R/utils.R")

participant_inclusion <-
  read_rds(file.path(dir_out, "participant_inclusion.rds"))
scene_measures <- read_rds(file.path(dir_out, "scene_measures.rds"))
dwell_by_category <- read_rds(file.path(dir_out, "dwell_by_category.rds"))
surveys_scored <- read_rds(file.path(dir_out, "surveys_scored.rds"))
donations <- read_rds(file.path(dir_out, "donations.rds"))

included_participants <-
  participant_inclusion %>%
  filter(included) %>%
  select(Part, Condition)

# Questionnaire scores --------------------------------------------------------

questionnaire_names <- c(
  QCAE_Affective = "affective_empathy",
  QCAE_Cognitive = "cognitive_empathy",
  AAS = "attitude_animals",
  GEB = "ecological_behaviour"
)

z_score <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

questionnaire_scores <-
  surveys_scored %>%
  filter(Phase == "pre", Scale %in% names(questionnaire_names)) %>%
  semi_join(included_participants, by = "Part") %>%
  mutate(Scale = questionnaire_names[Scale]) %>%
  select(Part, Scale, score) %>%
  pivot_wider(names_from = Scale, values_from = score) %>%
  mutate(across(all_of(unname(questionnaire_names)), z_score,
                .names = "{.col}_z"))

# Participant x scene table ---------------------------------------------------

dwell_when_available <-
  dwell_by_category %>%
  filter(Category %in% c("otherdeer", "human")) %>%
  select(Part, Scene, Category, dwell_when_available) %>%
  pivot_wider(
    names_from = Category,
    values_from = dwell_when_available,
    names_glue = "{Category}_when_available"
  )

video_aoi_area <- read_rds(file.path(dir_out, "video_aoi_area.rds"))
video_grid <- read_rds(file.path(dir_out, "video_grid.rds"))

# Video: share of the screen covered by animate AOIs (without the mirror).
area_expected <-
  video_grid %>%
  filter(valid %in% TRUE, !category %in% "self", Scene %in% c("S1", "S3")) %>%
  mutate(area_row = findInterval(t_s, video_aoi_area$t_s)) %>%
  mutate(
    animate_area_without_self =
      video_aoi_area$area_animate[area_row] /
      (1 - video_aoi_area$area_self[area_row])
  ) %>%
  group_by(Part, Scene) %>%
  summarise(
    expected_animate = mean(animate_area_without_self),
    .groups = "drop"
  )

analysis_scenes <-
  scene_measures %>%
  semi_join(included_participants, by = c("Part", "Condition")) %>%
  left_join(dwell_when_available, by = c("Part", "Scene")) %>%
  left_join(area_expected, by = c("Part", "Scene")) %>%
  left_join(questionnaire_scores, by = "Part") %>%
  mutate(
    animate_over_expected = share_animate / expected_animate,
    Condition = factor(Condition, levels = c("Video", "VR")),
    Scene = factor(Scene, levels = c("S1", "S2", "S3")),
    confirmatory_scene = Scene %in% c("S1", "S3")
  ) %>%
  arrange(Condition, Part, Scene)

# AOI composition (H1, H2) ----------------------------------------------------

composition_categories <- c("otherdeer", "bird", "human", "inanimate")

aoi_composition_long <-
  dwell_by_category %>%
  semi_join(included_participants, by = c("Part", "Condition")) %>%
  filter(Scene %in% c("S1", "S3"), Category != "self") %>%
  semi_join(select(analysis_scenes, Part, Scene) %>%
              mutate(Scene = as.character(Scene)),
            by = c("Part", "Scene"))

leftover_categories <-
  aoi_composition_long %>%
  filter(!Category %in% composition_categories, share_without_self > 0)
if (nrow(leftover_categories) > 0) {
  warning("gaze outside the four composition categories in S1/S3: ",
          paste(unique(leftover_categories$Category), collapse = ", "))
}

aoi_composition <-
  aoi_composition_long %>%
  group_by(Part, Condition, Scene) %>%
  mutate(nonself_s = sum(dwell_s)) %>%
  ungroup() %>%
  filter(Category %in% composition_categories) %>%
  select(Part, Condition, Scene, nonself_s, Category, share_without_self) %>%
  pivot_wider(names_from = Category, values_from = share_without_self,
              names_prefix = "share_") %>%
  mutate(
    composition_total = share_otherdeer + share_bird + share_human +
      share_inanimate,
    Condition = factor(Condition, levels = c("Video", "VR"))
  ) %>%
  arrange(Condition, Part, Scene)

if (any(abs(aoi_composition$composition_total - 1) > 1e-6)) {
  stop("AOI composition does not add up to 1 for some participant x scene")
}

# Participant table -----------------------------------------------------------

deer_weighted <-
  aoi_composition %>%
  group_by(Part) %>%
  summarise(
    share_otherdeer_weighted =
      sum(share_otherdeer * nonself_s) / sum(nonself_s),
    .groups = "drop"
  )

analysis_participants <-
  analysis_scenes %>%
  filter(confirmatory_scene) %>%
  group_by(Part, Condition) %>%
  summarise(
    n_scenes = n(),
    share_otherdeer = mean(share_otherdeer),
    share_animal = mean(share_animal),
    .groups = "drop"
  ) %>%
  left_join(deer_weighted, by = "Part") %>%
  mutate(
    share_otherdeer_z = z_score(share_otherdeer),
    share_otherdeer_weighted_z = z_score(share_otherdeer_weighted)
  ) %>%
  left_join(
    select(donations, Part, global_coins, local_coins, kept_coins,
           donated_coins, donated_prop, donated_any),
    by = "Part"
  ) %>%
  left_join(questionnaire_scores, by = "Part") %>%
  arrange(Condition, Part)

# When is each category on screen and looked at? -----------------------------

grid <-
  bind_rows(video_grid, read_rds(file.path(dir_out, "vr_grid.rds"))) %>%
  semi_join(
    select(analysis_scenes, Part, Scene) %>%
      mutate(Scene = as.character(Scene)),
    by = c("Part", "Scene")
  ) %>%
  group_by(Part, Scene) %>%
  mutate(scene_t_s = t_s - min(t_s)) %>%
  ungroup()

visibility_categories <- c("self", "otherdeer", "bird", "human")

category_by_participant <- function(category_name) {
  grid %>%
    mutate(
      looked = valid %in% TRUE & category %in% category_name,
      on_screen = .data[[paste0("available_", category_name)]]
    ) %>%
    group_by(Part, Condition, Scene) %>%
    summarise(
      on_screen_prop =
        if (Condition[1] == "Video") mean(on_screen) else NA_real_,
      first_gaze_s = min(scene_t_s[looked], Inf),
      dwell_s = sum(looked) / grid_hz,
      .groups = "drop"
    ) %>%
    mutate(
      Category = category_name,
      first_gaze_s = na_if(first_gaze_s, Inf)
    )
}

aoi_visibility <-
  map_dfr(visibility_categories, category_by_participant) %>%
  group_by(Condition, Scene, Category) %>%
  summarise(
    n_participants = n(),
    on_screen_prop = median(on_screen_prop),
    prop_participants_looked = mean(dwell_s > 0),
    median_first_gaze_s = median(first_gaze_s, na.rm = TRUE),
    median_dwell_s = median(dwell_s),
    .groups = "drop"
  ) %>%
  mutate(Category = factor(Category, levels = visibility_categories)) %>%
  arrange(Condition, Scene, Category)

# Save -------------------------------------------------------------------------

save_data(analysis_scenes, "analysis_scenes")
save_data(analysis_participants, "analysis_participants")
save_table(aoi_visibility, "aoi_visibility")
save_data(aoi_composition, "aoi_composition")

analysis_participants %>%
  count(Condition, name = "n_participants") %>%
  print()
analysis_participants %>%
  summarise(across(
    c(all_of(unname(questionnaire_names)), donated_coins),
    ~ sum(is.na(.x))
  )) %>%
  print()
analysis_participants %>%
  group_by(Condition) %>%
  summarise(
    n_donated_nothing = sum(!donated_any, na.rm = TRUE),
    n_donated_all = sum(donated_prop == 1, na.rm = TRUE),
    mean_donated_coins = mean(donated_coins, na.rm = TRUE)
  ) %>%
  print()
print(aoi_visibility, n = Inf, width = Inf)
aoi_composition %>%
  count(Condition, Scene, name = "n_participants") %>%
  print()
aoi_composition %>%
  pivot_longer(starts_with("share_"), names_to = "Category",
               values_to = "share") %>%
  group_by(Condition, Scene, Category) %>%
  summarise(n_zero = sum(share == 0), n_below_1pct = sum(share < 0.01),
            median = round(median(share), 3), .groups = "drop") %>%
  print(n = Inf)
