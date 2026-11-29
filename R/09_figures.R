# Figures for the Results section ----------------------------------------------

source("R/00_config.R")
source("R/utils.R")

analysis_scenes <- read_rds(file.path(dir_out, "analysis_scenes.rds"))
analysis_participants <-
  read_rds(file.path(dir_out, "analysis_participants.rds"))
dwell_by_category <- read_rds(file.path(dir_out, "dwell_by_category.rds"))
aoi_composition <- read_rds(file.path(dir_out, "aoi_composition.rds"))
model_predictions <- read_rds(file.path(dir_out, "model_predictions.rds"))
video_grid <- read_rds(file.path(dir_out, "video_grid.rds"))
vr_grid <- read_rds(file.path(dir_out, "vr_grid.rds"))

dir_figures <- file.path(dir_out, "figures")
dir.create(dir_figures, showWarnings = FALSE)
unlink(list.files(dir_figures, pattern = "^figure_", full.names = TRUE))

# Look -------------------------------------------------------------------------

medium_colours <- c(Video = "#2a78d6", VR = "#eb6834")
medium_levels <- names(medium_colours)
category_labels <- c(
  otherdeer = "Conspecifics (other deer)",
  bird = "Heterospecifics (birds)",
  human = "Humans",
  fire = "Fire",
  inanimate = "Inanimate"
)
category_colours <- set_names(
  c("#1baf7a", "#eda100", "#e87ba4", "#e34948", "#c3c2b7"),
  category_labels
)
wrap_category <- function(x) str_replace(x, " \\(", "\n(")
ink <- "#0b0b0b"
ink_secondary <- "#52514e"
grid_colour <- "#e9e8e3"
scene_labels <- c(S1 = "Scene 1\nRoutine forest life", S2 = "Scene 2\nFire",
                  S3 = "Scene 3\nRescue farm")
scene_ticks <- c(S1 = "Scene 1\nRoutine\nforest life", S2 = "Scene 2\nFire",
                 S3 = "Scene 3\nRescue\nfarm")

font_family <- "serif"

theme_thesis <-
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(colour = ink, family = font_family),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = grid_colour, linewidth = 0.35),
    panel.spacing = unit(1.6, "lines"),
    axis.line.x = element_line(colour = "#9f9e98", linewidth = 0.4),
    axis.ticks = element_blank(),
    axis.text = element_text(colour = ink_secondary, size = 9.5),
    axis.text.x = element_text(colour = ink, margin = margin(t = 4)),
    axis.title = element_text(colour = ink_secondary, size = 10),
    axis.title.y = element_text(margin = margin(r = 8)),
    axis.title.x = element_text(margin = margin(t = 8)),
    strip.text = element_text(colour = ink, face = "bold", size = 10.5,
                              hjust = 0, vjust = 1, lineheight = 1.05,
                              margin = margin(b = 8)),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_blank(),
    legend.text = element_text(size = 10, colour = ink,
                               margin = margin(r = 8, l = 3)),
    legend.key.size = unit(1, "lines"),
    legend.margin = margin(0, 0, 0, 0),
    legend.box.spacing = unit(6, "pt"),
    plot.title = element_text(face = "bold", size = 11,
                              margin = margin(b = 6)),
    plot.title.position = "plot",
    plot.margin = margin(8, 10, 6, 6)
  )
theme_set(theme_thesis)
update_geom_defaults("text", list(family = font_family))

save_figure <- function(plot, name, height_cm) {
  ggsave(
    file.path(dir_figures, paste0(name, ".png")),
    plot, width = 16, height = height_cm, units = "cm", dpi = 300,
    bg = "white"
  )
  message("saved ", name)
}

scene_data <-
  analysis_scenes %>%
  mutate(Scene = as.character(Scene),
         Condition = factor(as.character(Condition), levels = medium_levels))
confirmatory_data <- filter(scene_data, Scene %in% confirmatory_scenes)

analysis_participants <-
  mutate(analysis_participants,
         Condition = factor(as.character(Condition), levels = medium_levels))

predictions <-
  model_predictions %>%
  mutate(Condition = factor(Condition, levels = c(medium_levels, "Both")))

medium_offset <- c(Video = -0.2, VR = 0.2)
strip_offset <- 0.075

place <- function(data, x, levels) {
  mutate(data,
         x_pos = match(as.character({{ x }}), levels) +
           unname(medium_offset[as.character(Condition)]))
}
participant_strip <- function() {
  geom_point(aes(x = x_pos - strip_offset),
             position = position_jitter(width = 0.035, height = 0, seed = 1),
             size = 1, alpha = 0.35, stroke = 0)
}
estimate_layers <- function(data) {
  list(
    geom_linerange(data = data,
                   aes(x = x_pos + strip_offset, ymin = lower, ymax = upper,
                       colour = Condition),
                   inherit.aes = FALSE, linewidth = 1),
    geom_point(data = data,
               aes(x = x_pos + strip_offset, y = estimate, fill = Condition),
               inherit.aes = FALSE, shape = 21, colour = "white",
               stroke = 0.7, size = 2.9, show.legend = FALSE)
  )
}
x_ticks <- function(levels, labels) {
  scale_x_continuous(breaks = seq_along(levels), labels = labels,
                     expand = expansion(add = 0.45))
}
legend_points <- guides(
  colour = guide_legend(override.aes = list(size = 2.8, alpha = 1,
                                            linewidth = 0.9))
)

# Figure 2: H1, the four categories in Scene 1 ---------------------------------

h1_labels <- category_labels[c("otherdeer", "bird", "human", "inanimate")]

h1_points <-
  aoi_composition %>%
  filter(Scene == "S1") %>%
  mutate(Condition = factor(as.character(Condition),
                            levels = medium_levels)) %>%
  pivot_longer(
    c(share_otherdeer, share_bird, share_human, share_inanimate),
    names_to = "Category", values_to = "share", names_prefix = "share_"
  ) %>%
  mutate(Category = factor(h1_labels[Category], levels = h1_labels))

h1_estimates <-
  predictions %>%
  filter(model == "h1_categories_s1") %>%
  mutate(Category = factor(h1_labels[Category], levels = h1_labels))

h1_levels <- levels(h1_points$Category)
h1_points <- place(h1_points, Category, h1_levels)
h1_estimates <- place(filter(h1_estimates, Condition != "Both"), Category,
                      h1_levels)
h1_both <-
  predictions %>%
  filter(model == "h1_categories_s1", Condition == "Both") %>%
  mutate(x_pos = match(h1_labels[Category], h1_levels))

figure_2 <-
  ggplot(h1_points, aes(x = x_pos, y = share, colour = Condition)) +
  geom_linerange(data = h1_both, aes(x = x_pos, ymin = lower, ymax = upper),
                 inherit.aes = FALSE, linewidth = 0.8, colour = ink) +
  geom_point(data = h1_both, aes(x = x_pos, y = estimate),
             inherit.aes = FALSE, shape = 23, fill = ink, colour = "white",
             stroke = 0.7, size = 3.2) +
  geom_point(aes(x = x_pos - strip_offset),
             position = position_jitter(width = 0.035, height = 0, seed = 1),
             size = 1.8, alpha = 0.5, stroke = 0) +
  estimate_layers(h1_estimates) +
  scale_colour_manual(values = medium_colours, breaks = medium_levels,
                      aesthetics = c("colour", "fill")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.9),
                     breaks = seq(0, 0.75, 0.25)) +
  x_ticks(h1_levels, wrap_category(h1_levels)) +
  labs(x = NULL, y = "Relative dwell time in Scene 1") +
  legend_points

save_figure(figure_2, "figure_2", 9)

# Figure 3: H2, conspecifics and humans while on screen (video) ----------------

h2_labels <- category_labels[c("otherdeer", "human")]

h2_points <-
  confirmatory_data %>%
  filter(Condition == "Video") %>%
  select(Part, Scene, otherdeer = otherdeer_when_available,
         human = human_when_available) %>%
  pivot_longer(c(otherdeer, human), names_to = "Category",
               values_to = "share") %>%
  filter(!is.na(share)) %>%
  mutate(Category = factor(h2_labels[Category], levels = h2_labels))

h2_estimates <-
  predictions %>%
  filter(model == "h2_onscreen") %>%
  mutate(Category = factor(h2_labels[Category], levels = h2_labels))

h2_end_labels <- filter(h2_estimates, Scene == "S3")

figure_3 <-
  ggplot(h2_points, aes(x = Scene, y = share, colour = Category)) +
  geom_line(aes(group = interaction(Part, Category)), alpha = 0.1,
            linewidth = 0.25) +
  geom_point(size = 0.9, alpha = 0.25, stroke = 0) +
  geom_line(data = h2_estimates, aes(y = estimate, group = Category),
            linewidth = 1.1) +
  geom_linerange(data = h2_estimates,
                 aes(y = estimate, ymin = lower, ymax = upper),
                 linewidth = 1, show.legend = FALSE) +
  geom_point(data = h2_estimates, aes(y = estimate, fill = Category),
             shape = 21, colour = "white", stroke = 0.7, size = 2.9,
             show.legend = FALSE) +
  geom_text(data = h2_end_labels,
            aes(y = estimate, label = sprintf("%s  %.0f%%", Category,
                                              100 * estimate)),
            nudge_x = 0.1, hjust = 0, size = 3.5, fontface = "bold",
            show.legend = FALSE) +
  scale_colour_manual(values = category_colours[h2_labels],
                      aesthetics = c("colour", "fill")) +
  scale_x_discrete(labels = scene_labels,
                   expand = expansion(add = c(0.4, 1.1))) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Share of gaze while on screen (video)") +
  theme(legend.position = "none")

save_figure(figure_3, "figure_3", 9)

# Figure 4: H2 in both media, Scene 3 over time (descriptive) ------------------

scene3_grid <-
  bind_rows(video_grid, vr_grid) %>%
  semi_join(filter(confirmatory_data, Scene == "S3"),
            by = c("Part", "Condition", "Scene")) %>%
  group_by(Part) %>%
  mutate(s_in_scene = t_s - min(t_s)) %>%     # seconds from scene start
  ungroup()

# 10 s bins; the last bin runs from 50 s to the end of the scene.
bin_starts <- seq(0, 50, 10)
bin_mid <- c(bin_starts[-6] + 5, 54)
scene3_end_s <-
  with(video_scenes, end_s[Scene == "S3"] - start_s[Scene == "S3"])

scene3_bins <-
  scene3_grid %>%
  mutate(bin = pmin(floor(s_in_scene / 10), 5)) %>%
  group_by(Condition, Part, bin) %>%
  summarise(valid_prop = mean(valid %in% TRUE),
            otherdeer = mean(category[valid %in% TRUE] == "otherdeer"),
            human = mean(category[valid %in% TRUE] == "human"),
            human_on_screen = mean(available_human),
            .groups = "drop") %>%
  filter(valid_prop >= min_usable_prop) %>%
  pivot_longer(c(otherdeer, human), names_to = "Category",
               values_to = "share") %>%
  group_by(Condition, Category, bin) %>%
  summarise(n_participants = n(),
            mean = mean(share), sd = sd(share),
            lower = mean - qt(0.975, n() - 1) * sd / sqrt(n()),
            upper = mean + qt(0.975, n() - 1) * sd / sqrt(n()),
            human_on_screen = mean(human_on_screen),
            .groups = "drop") %>%
  mutate(bin_start_s = bin_starts[bin + 1], .after = bin,
         human_on_screen = if_else(Category == "human", human_on_screen,
                                   NA_real_))
save_table(scene3_bins, "scene3_bins")

bin_labels <- category_labels[c("otherdeer", "human")]
bin_points <-
  scene3_bins %>%
  mutate(Category = factor(bin_labels[Category], levels = bin_labels),
         Condition = factor(as.character(Condition), levels = medium_levels),
         x = bin_mid[bin + 1] + 0.7 * if_else(Condition == "VR", 1, -1))

on_screen_line <-
  scene3_bins %>%
  filter(Condition == "Video", Category == "human") %>%
  transmute(x = bin_start_s, share = human_on_screen) %>%
  bind_rows(tibble(x = scene3_end_s, share = last(.$share))) %>%
  mutate(Category = factor(bin_labels[["human"]], levels = bin_labels),
         line = "Humans on screen (video)")

figure_4 <-
  ggplot(bin_points, aes(x = x, y = mean, colour = Condition)) +
  geom_step(data = on_screen_line,
            aes(x = x, y = share, linetype = line), inherit.aes = FALSE,
            colour = "#9f9e98", linewidth = 0.5) +
  geom_line(linewidth = 0.6) +
  geom_linerange(aes(ymin = pmax(lower, 0), ymax = pmin(upper, 1)),
                 linewidth = 0.9) +
  geom_point(aes(fill = Condition), shape = 21, colour = "white",
             stroke = 0.7, size = 2.6) +
  scale_colour_manual(values = medium_colours, breaks = medium_levels,
                      aesthetics = c("colour", "fill")) +
  scale_linetype_manual(values = c("Humans on screen (video)" = "22")) +
  scale_x_continuous(breaks = c(bin_starts, round(scene3_end_s)),
                     limits = c(0, scene3_end_s + 1),
                     expand = expansion(add = c(1, 0))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1),
                     breaks = seq(0, 1, 0.25)) +
  facet_wrap(~ Category) +
  labs(x = "Seconds into Scene 3 (10 s bins)",
       y = "Share of valid gaze in Scene 3") +
  legend_points

save_figure(figure_4, "figure_4", 9)

# Figure 5: H3 to H5 -----------------------------------------------------------

panel_labels <- c(
  h3 = "A. H3: Affective empathy and\ngaze on conspecifics",
  aas = "B. H4: Animal attitudes and\ngaze on animals",
  geb = "C. H4: Ecological behaviour and\ngaze on animals",
  h5 = "D. H5: Gaze on conspecifics and\ncoins donated"
)

deer_mean <- mean(analysis_participants$share_otherdeer)
deer_sd <- sd(analysis_participants$share_otherdeer)

predictor_points <-
  bind_rows(
    transmute(analysis_participants, Condition, panel = "h3",
              x = affective_empathy_z, y = share_otherdeer),
    transmute(analysis_participants, Condition, panel = "aas",
              x = attitude_animals_z, y = share_animal),
    transmute(analysis_participants, Condition, panel = "geb",
              x = ecological_behaviour_z, y = share_animal),
    transmute(analysis_participants, Condition, panel = "h5",
              x = share_otherdeer_z, y = donated_coins)
  )

predictor_lines <-
  predictions %>%
  filter(model %in% c("h3_empathy_deer", "h4_aas_geb_animal",
                      "h5_donation")) %>%
  mutate(
    panel = case_when(
      model == "h3_empathy_deer" ~ "h3",
      predictor == "attitude_animals_z" ~ "aas",
      predictor == "ecological_behaviour_z" ~ "geb",
      TRUE ~ "h5"
    ),
    x = if_else(panel == "h5", (x - deer_mean) / deer_sd, x)
  ) %>%
  inner_join(predictor_points %>%
               group_by(panel, Condition) %>%
               summarise(x_min = min(x), x_max = max(x), .groups = "drop"),
             by = c("panel", "Condition")) %>%
  filter(x >= x_min, x <= x_max)

predictor_points <- mutate(predictor_points,
                           panel = factor(panel, levels = names(panel_labels)))
predictor_lines <- mutate(predictor_lines,
                          panel = factor(panel, levels = names(panel_labels)))

share_or_coins <- function(breaks) {
  if (max(breaks, na.rm = TRUE) > 1.5) breaks else scales::percent(breaks)
}

figure_5 <-
  ggplot(predictor_points, aes(x = x, y = y, colour = Condition)) +
  geom_point(data = filter(predictor_points, panel != "h5"),
             size = 1.1, alpha = 0.45, stroke = 0) +
  geom_point(data = filter(predictor_points, panel == "h5"),
             position = position_jitter(width = 0, height = 0.18, seed = 1),
             size = 1.1, alpha = 0.45, stroke = 0) +
  geom_ribbon(data = predictor_lines,
              aes(x = x, ymin = lower, ymax = upper, fill = Condition),
              inherit.aes = FALSE, alpha = 0.18, show.legend = FALSE) +
  geom_line(data = predictor_lines,
            aes(x = x, y = estimate, colour = Condition),
            inherit.aes = FALSE, linewidth = 0.9) +
  scale_colour_manual(values = medium_colours,
                      aesthetics = c("colour", "fill")) +
  scale_y_continuous(labels = share_or_coins) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y",
             labeller = as_labeller(panel_labels)) +
  labs(x = "Predictor (z-score)", y = NULL) +
  legend_points

save_figure(figure_5, "figure_5", 14)

# Figure 6: exploratory viewing-condition comparison per category ------------

condition_order <- category_labels[c("otherdeer", "human", "bird")]

condition_points <-
  confirmatory_data %>%
  left_join(
    dwell_by_category %>%
      filter(Category == "bird") %>%
      select(Part, Scene, share_bird = share_without_self),
    by = c("Part", "Scene")
  ) %>%
  select(Part, Condition, Scene, otherdeer = share_otherdeer,
         human = share_human, bird = share_bird) %>%
  pivot_longer(c(otherdeer, human, bird), names_to = "Category",
               values_to = "share") %>%
  filter(!(Category == "bird" & Scene != "S1")) %>%
  mutate(Category = factor(category_labels[Category], levels = condition_order),
         Scene = factor(Scene, levels = confirmatory_scenes))

condition_estimates <-
  predictions %>%
  filter(model %in% c("condition_deer", "condition_human",
                      "condition_bird_s1")) %>%
  mutate(Category = factor(category_labels[Category], levels = condition_order),
         Scene = factor(Scene, levels = confirmatory_scenes))

condition_absent <- tibble(
  Category = factor(category_labels[["bird"]], levels = condition_order),
  Scene = factor("S3", levels = confirmatory_scenes),
  label = "Not present\nin Scene 3"
)

condition_points <- place(condition_points, Scene, confirmatory_scenes)
condition_estimates <- place(condition_estimates, Scene, confirmatory_scenes)

figure_6 <-
  ggplot(condition_points, aes(x = x_pos, y = share, colour = Condition)) +
  participant_strip() +
  estimate_layers(condition_estimates) +
  geom_text(data = condition_absent, aes(x = 2, y = 0.07, label = label),
            inherit.aes = FALSE, colour = ink_secondary, size = 3.3,
            fontface = "italic", lineheight = 1) +
  scale_colour_manual(values = medium_colours, breaks = medium_levels,
                      aesthetics = c("colour", "fill")) +
  x_ticks(confirmatory_scenes, scene_ticks[confirmatory_scenes]) +
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ Category, nrow = 1, labeller = as_labeller(wrap_category)) +
  labs(x = NULL, y = "Relative dwell time") +
  legend_points

save_figure(figure_6, "figure_6", 9)

# Figure 7: secondary gaze measures --------------------------------------------

secondary_panels <- c(
  secondary_visits = "Visits\nper minute",
  secondary_transitions = "Transitions\nper minute",
  secondary_entropy = "Transition\nentropy (bits)"
)

secondary_points <-
  confirmatory_data %>%
  mutate(
    secondary_visits = n_visits / (usable_s / 60),
    secondary_transitions = n_transitions / (usable_s / 60),
    secondary_entropy = transition_entropy
  ) %>%
  select(Part, Condition, Scene, all_of(names(secondary_panels))) %>%
  pivot_longer(all_of(names(secondary_panels)), names_to = "measure",
               values_to = "value") %>%
  mutate(measure = factor(measure, levels = names(secondary_panels)))

secondary_estimates <-
  predictions %>%
  filter(model %in% names(secondary_panels)) %>%
  mutate(measure = factor(model, levels = names(secondary_panels)))

secondary_points <- place(secondary_points, Scene, confirmatory_scenes)
secondary_estimates <- place(secondary_estimates, Scene, confirmatory_scenes)

figure_7 <-
  ggplot(secondary_points, aes(x = x_pos, y = value, colour = Condition)) +
  participant_strip() +
  estimate_layers(secondary_estimates) +
  scale_colour_manual(values = medium_colours, breaks = medium_levels,
                      aesthetics = c("colour", "fill")) +
  x_ticks(confirmatory_scenes, scene_ticks[confirmatory_scenes]) +
  facet_wrap(~ measure, labeller = as_labeller(secondary_panels),
             scales = "free_y") +
  labs(x = NULL, y = NULL) +
  legend_points

save_figure(figure_7, "figure_7", 9)

# Figure 8: latent profiles (exploratory) --------------------------------------

profile_file <- file.path(dir_out, "exploratory_profile_members.rds")

if (file.exists(profile_file)) {
  profile_members <-
    read_rds(profile_file) %>%
    filter(profile_set == "gaze_donation_empathy")

  profile_levels <- sort(unique(profile_members$profile))
  profile_ticks <- paste0("P", profile_levels)

  profile_panels <- c(
    deer = "Conspecific gaze (%,\nmean of Scenes 1 and 3)",
    coins = "Coins donated\n(of 10)",
    empathy = "Affective empathy\n(QCAE)"
  )

  profile_points <-
    profile_members %>%
    select(Part, profile) %>%
    left_join(
      select(analysis_participants, Part, Condition, share_otherdeer,
             donated_coins, affective_empathy),
      by = "Part"
    ) %>%
    transmute(Part, Condition, profile,
              deer = 100 * share_otherdeer,
              coins = donated_coins,
              empathy = affective_empathy) %>%
    pivot_longer(c(deer, coins, empathy), names_to = "panel",
                 values_to = "value") %>%
    mutate(panel = factor(panel, levels = names(profile_panels)))

  profile_medians <-
    profile_points %>%
    group_by(Condition, profile, panel) %>%
    summarise(value = median(value), .groups = "drop")

  profile_points <- place(profile_points, profile, profile_levels)
  profile_medians <- place(profile_medians, profile, profile_levels)

  figure_8 <-
    ggplot(profile_points, aes(x = x_pos, y = value, colour = Condition)) +
    geom_point(aes(x = x_pos - strip_offset),
               position = position_jitter(width = 0.035, height = 0.1,
                                          seed = 1),
               size = 1, alpha = 0.35, stroke = 0) +
    geom_point(data = profile_medians,
               aes(x = x_pos + strip_offset, fill = Condition),
               shape = 21, colour = "white", stroke = 0.7, size = 2.9,
               show.legend = FALSE) +
    scale_colour_manual(values = medium_colours, breaks = medium_levels,
                        aesthetics = c("colour", "fill")) +
    x_ticks(profile_levels, profile_ticks) +
    facet_wrap(~ panel, nrow = 1, scales = "free_y",
               labeller = as_labeller(profile_panels)) +
    labs(x = NULL, y = NULL) +
    legend_points

  save_figure(figure_8, "figure_8", 8.5)
} else {
  message("exploratory_profile_members.rds not found: run 08b_profiles.R ",
          "for figure_8")
}

# Figure S1: supplementary to H1, animate share --------------------------------

area_points <-
  confirmatory_data %>%
  filter(Condition == "Video", !is.na(expected_animate)) %>%
  select(Part, Scene, Observed = share_animate,
         `Expected from area` = expected_animate) %>%
  pivot_longer(c(Observed, `Expected from area`), names_to = "Value",
               values_to = "share") %>%
  mutate(Value = factor(Value, levels = c("Expected from area", "Observed")))

area_medians <-
  area_points %>%
  group_by(Scene, Value) %>%
  summarise(share = median(share), .groups = "drop")

value_colours <- c("Expected from area" = "#8f8e88",
                   Observed = medium_colours[["Video"]])

figure_s1a <-
  ggplot(area_points, aes(x = Value, y = share)) +
  geom_line(aes(group = Part), colour = "#dcdbd5", linewidth = 0.25) +
  geom_point(aes(colour = Value), size = 0.9, alpha = 0.5, stroke = 0) +
  geom_line(data = area_medians, aes(group = 1), colour = ink,
            linewidth = 0.8) +
  geom_point(data = area_medians, aes(fill = Value), shape = 21,
             colour = "white", stroke = 0.8, size = 3.1) +
  geom_text(data = filter(area_medians, Value != "Observed"),
            aes(label = sprintf("%.0f%%", 100 * share)),
            nudge_x = -0.22, size = 3.3, colour = ink) +
  geom_text(data = filter(area_medians, Value == "Observed"),
            aes(label = sprintf("%.0f%%", 100 * share)),
            nudge_x = 0.22, size = 3.3, colour = ink) +
  scale_colour_manual(values = value_colours, guide = "none") +
  scale_fill_manual(values = value_colours, guide = "none") +
  scale_x_discrete(expand = expansion(add = 0.45)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.8),
                     breaks = seq(0, 0.8, 0.2)) +
  facet_wrap(~ Scene, labeller = as_labeller(scene_labels)) +
  labs(title = "A  Video: observed and area-expected animate share",
       x = NULL, y = "Animate share")

animate_estimates <-
  predictions %>%
  filter(model == "h1_animate") %>%
  mutate(Scene = as.character(Scene))

animate_points <- place(confirmatory_data, Scene, confirmatory_scenes)
animate_estimates <- place(animate_estimates, Scene, confirmatory_scenes)

figure_s1b <-
  ggplot(animate_points, aes(x = x_pos, y = share_animate,
                             colour = Condition)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "#8f8e88",
             linewidth = 0.35) +
  participant_strip() +
  estimate_layers(animate_estimates) +
  scale_colour_manual(values = medium_colours, breaks = medium_levels,
                      aesthetics = c("colour", "fill")) +
  x_ticks(confirmatory_scenes, scene_ticks[confirmatory_scenes]) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.8),
                     breaks = seq(0, 0.8, 0.2)) +
  labs(title = "B  Both media: animate share against 50%",
       x = NULL, y = "Animate share") +
  legend_points

if (requireNamespace("patchwork", quietly = TRUE)) {
  save_figure(patchwork::wrap_plots(figure_s1a, figure_s1b, ncol = 1),
              "figure_S1", 15)
} else {
  message("patchwork not installed: figure_S1a and figure_S1b saved apart")
  save_figure(figure_s1a, "figure_S1a", 7.5)
  save_figure(figure_s1b, "figure_S1b", 7.5)
}
