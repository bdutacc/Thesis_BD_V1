# Method checks and descriptive tables -----------------------------------------

source("R/00_config.R")
source("R/utils.R")

sessions <- read_rds(file.path(dir_out, "sessions.rds"))
analysis_participants <-
  read_rds(file.path(dir_out, "analysis_participants.rds"))
analysis_scenes <- read_rds(file.path(dir_out, "analysis_scenes.rds"))
surveys_items <- read_rds(file.path(dir_out, "surveys_items.rds"))

included <- select(analysis_participants, Part, Condition)

mean_sd <- function(x) {
  tibble(n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE),
         sd = sd(x, na.rm = TRUE))
}

# Session dates ----------------------------------------------------------------

session_dates <-
  sessions %>%
  semi_join(included, by = c("Part", "Condition")) %>%
  mutate(date = as.Date(with_tz(narrative_start_utc, tz_local)))

method_session_dates <-
  bind_rows(
    session_dates %>%
      group_by(Condition) %>%
      summarise(period = "all", n = n(),
                first_session = min(date), last_session = max(date),
                .groups = "drop"),
    session_dates %>%
      mutate(period = format(date, "%Y-%m")) %>%
      group_by(Condition, period) %>%
      summarise(n = n(), first_session = min(date),
                last_session = max(date), .groups = "drop")
  ) %>%
  arrange(Condition, period != "all", period)

# Age and gender (intake questionnaire) ----------------------------------------

intake_raw <- read_delim(
  file.path(path_survey, "intakequestionnaire_ex2.csv"),
  delim = ";", col_types = cols(.default = col_character()),
  col_select = c(STARTDATE, STARTTIME, V8, V9, V13)
)

intake <-
  intake_raw %>%
  transmute(
    Part = norm_part(V13),
    intake_time = ymd_hm(paste(STARTDATE, STARTTIME), tz = tz_local),
    age = suppressWarnings(as.numeric(V8)),
    gender = na_if(na_if(str_trim(V9), "NULL"), "-99")
  ) %>%
  inner_join(select(session_dates, Part, Condition, narrative_start_utc),
             by = "Part") %>%
  group_by(Part) %>%
  mutate(
    n_intake_responses = n(),
    distance = abs(as.numeric(difftime(intake_time, narrative_start_utc,
                                       units = "mins")))
  ) %>%
  slice_min(distance, n = 1, with_ties = FALSE) %>%
  ungroup()

demographics <-
  included %>%
  left_join(select(intake, Part, age, gender, n_intake_responses),
            by = "Part")

describe_demographics <- function(data, group) {
  gender_counts <- data %>%
    mutate(gender = coalesce(gender, "missing")) %>%
    dplyr::count(gender) %>%
    mutate(text = sprintf("%s %d (%.0f%%)", gender, n, 100 * n / sum(n))) %>%
    pull(text) %>%
    paste(collapse = "; ")
  tibble(
    group = group,
    n = nrow(data),
    age_mean = mean(data$age, na.rm = TRUE),
    age_sd = sd(data$age, na.rm = TRUE),
    age_min = min(data$age, na.rm = TRUE),
    age_max = max(data$age, na.rm = TRUE),
    age_missing = sum(is.na(data$age)),
    gender = gender_counts,
    gender_missing = sum(is.na(data$gender)),
    n_with_two_or_more_intakes = sum(data$n_intake_responses > 1,
                                     na.rm = TRUE)
  )
}

method_demographics <- bind_rows(
  describe_demographics(filter(demographics, Condition == "Video"), "Video"),
  describe_demographics(filter(demographics, Condition == "VR"), "VR"),
  describe_demographics(demographics, "Total")
)

# Reliability (pre, included participants) -------------------------------------

pre_items <-
  surveys_items %>%
  filter(Phase == "pre", Part %in% included$Part)

item_matrix <- function(items) {
  items %>%
    select(Part, Item, score) %>%
    pivot_wider(names_from = Item, values_from = score) %>%
    select(-Part) %>%
    as.data.frame()
}

cronbach <- function(items, scale) {
  matrix <- item_matrix(items)
  result <- psych::alpha(matrix, check.keys = FALSE, warnings = FALSE)
  tibble(
    scale = scale,
    statistic = "Cronbach's alpha (raw)",
    value = result$total$raw_alpha,
    n_items = ncol(matrix),
    n_participants = sum(complete.cases(matrix))
  )
}

qcae_affective <- c("EmotionContagion", "ProximalResponsivity",
                    "PeripheralResponsivity")
qcae_cognitive <- c("PerspectiveTaking", "OnlineSimulation")

geb_matrix <-
  surveys_items %>%
  filter(Instrument == "GEB") %>%
  mutate(response = paste(Part, Phase, sep = "|")) %>%
  select(response, Item, score) %>%
  pivot_wider(names_from = Item, values_from = score) %>%
  column_to_rownames("response") %>%
  as.matrix()

geb_rasch <- eRm::RM(geb_matrix)
geb_persons <- eRm::person.parameter(geb_rasch)
geb_separation_all <- eRm::SepRel(geb_persons)

geb_person_table <-
  tibble(
    response = rownames(geb_persons$theta.table),
    theta = geb_persons$theta.table[, "Person Parameter"],
    interpolated = geb_persons$theta.table[, "Interpolated"]
  ) %>%
  left_join(
    tibble(response = names(unlist(geb_persons$se.theta)),
           se = unlist(geb_persons$se.theta)) %>%
      mutate(response = str_remove(response, "^NAgroup\\d+\\.")),
    by = "response"
  ) %>%
  separate(response, c("Part", "Phase"), sep = "\\|")

separation_reliability <- function(theta, se) {
  observed_variance <- var(theta)
  error_variance <- mean(se^2)
  (observed_variance - error_variance) / observed_variance
}

geb_included_pre <-
  geb_person_table %>%
  filter(Phase == "pre", Part %in% included$Part, !interpolated,
         !is.na(se))

method_reliability <- bind_rows(
  cronbach(filter(pre_items, Instrument == "AAS"), "AAS-5"),
  cronbach(filter(pre_items, Instrument == "QCAE",
                  Scale %in% paste0("QCAE_", qcae_affective)),
           "QCAE affective empathy"),
  cronbach(filter(pre_items, Instrument == "QCAE",
                  Scale %in% paste0("QCAE_", qcae_cognitive)),
           "QCAE cognitive empathy"),
  tibble(
    scale = "GEB",
    statistic = "person separation reliability, all responses in the model",
    value = geb_separation_all$sep.rel,
    n_items = ncol(geb_matrix),
    n_participants = nrow(geb_matrix)
  ),
  tibble(
    scale = "GEB",
    statistic = paste("person separation reliability, pre responses of the",
                      "included participants"),
    value = separation_reliability(geb_included_pre$theta,
                                   geb_included_pre$se),
    n_items = ncol(geb_matrix),
    n_participants = nrow(geb_included_pre)
  )
)

# GEB reverse-scored items -----------------------------------------------------

geb_labels <-
  surveys_items %>%
  filter(Instrument == "GEB") %>%
  distinct(Item, label)

method_geb_reverse_items <-
  geb_labels %>%
  mutate(
    reversed_in_script = Item %in% geb_negative_items,
    star_in_export = str_detect(label, "\\*"),
    response_format = if_else(Item <= 32, "frequency", "yes/no"),
    position_in_block = if_else(Item <= 32, Item, Item - 32L)
  ) %>%
  filter(reversed_in_script | star_in_export) %>%
  arrange(Item)

# Secondary gaze measures ------------------------------------------------------

descriptives_secondary <-
  analysis_scenes %>%
  filter(Scene %in% confirmatory_scenes) %>%
  mutate(
    Scene = as.character(Scene),
    visits_per_min = n_visits / (usable_s / 60)
  ) %>%
  select(Condition, Scene, visits_per_min, transitions_per_min,
         transition_entropy, usable_prop) %>%
  pivot_longer(c(visits_per_min, transitions_per_min, transition_entropy,
                 usable_prop),
               names_to = "measure", values_to = "value") %>%
  group_by(Condition, Scene, measure) %>%
  summarise(mean_sd(value), .groups = "drop") %>%
  arrange(measure, Scene, Condition)

# Questionnaires and donation --------------------------------------------------

questionnaire_long <-
  analysis_participants %>%
  select(Condition, attitude_animals, ecological_behaviour,
         affective_empathy, donated_coins) %>%
  pivot_longer(-Condition, names_to = "measure", values_to = "value")

descriptives_questionnaires <-
  bind_rows(
    questionnaire_long %>%
      group_by(Condition, measure) %>%
      summarise(mean_sd(value), .groups = "drop"),
    questionnaire_long %>%
      group_by(measure) %>%
      summarise(mean_sd(value), .groups = "drop") %>%
      mutate(Condition = "Total")
  ) %>%
  arrange(measure, Condition)

# Save and summary -------------------------------------------------------------

save_table(method_session_dates, "method_session_dates")
save_table(method_demographics, "method_demographics")
save_table(method_reliability, "method_reliability")
save_table(method_geb_reverse_items, "method_geb_reverse_items")
save_table(descriptives_secondary, "descriptives_secondary")
save_table(descriptives_questionnaires, "descriptives_questionnaires")

print(method_session_dates, n = Inf)
print(method_demographics, width = Inf)
print(method_reliability, width = Inf)
print(method_geb_reverse_items, n = Inf, width = Inf)
print(descriptives_secondary, n = Inf)
print(descriptives_questionnaires, n = Inf, width = Inf)
