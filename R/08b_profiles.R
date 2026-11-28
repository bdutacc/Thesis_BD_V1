# Exploratory: latent profiles -------------------------------------------------

source("R/00_config.R")
source("R/utils.R")
suppressWarnings(library(mclust, exclude = c("map", "count", "me")))

analysis_participants <-
  read_rds(file.path(dir_out, "analysis_participants.rds"))

# Data -------------------------------------------------------------------------

standardise <- function(x) as.numeric(scale(x))

profile_base <-
  analysis_participants %>%
  mutate(Condition = as.character(Condition)) %>%
  group_by(Condition) %>%
  mutate(share_otherdeer_z_within = standardise(share_otherdeer)) %>%
  ungroup() %>%
  mutate(
    share_otherdeer_z_all = standardise(share_otherdeer),
    donated_coins_z = standardise(donated_coins),
    attitude_animals_z = standardise(attitude_animals),
    ecological_behaviour_z = standardise(ecological_behaviour),
    affective_empathy_z = standardise(affective_empathy)
  )

profile_sets <- list(
  gaze_donation_empathy = c(
    share_otherdeer_z_all = "deer gaze",
    donated_coins_z = "donation",
    affective_empathy_z = "empathy"
  ),
  gaze_within_medium_donation_empathy = c(
    share_otherdeer_z_within = "deer gaze (within medium)",
    donated_coins_z = "donation",
    affective_empathy_z = "empathy"
  ),
  questionnaires = c(
    attitude_animals_z = "AAS",
    ecological_behaviour_z = "GEB",
    affective_empathy_z = "empathy"
  ),
  questionnaires_donation = c(
    attitude_animals_z = "AAS",
    ecological_behaviour_z = "GEB",
    affective_empathy_z = "empathy",
    donated_coins_z = "donation"
  ),
  behaviour = c(
    share_otherdeer_z_within = "deer gaze (within medium)",
    donated_coins_z = "donation"
  )
)
profile_set_role <- c(
  gaze_donation_empathy = "main",
  gaze_within_medium_donation_empathy = "sensitivity",
  questionnaires = "sensitivity",
  questionnaires_donation = "sensitivity",
  behaviour = "behaviour"
)
sets_without_gaze <- c("questionnaires", "questionnaires_donation")

# Fit --------------------------------------------------------------------------

z_label <- function(z) {
  case_when(z >= 0.25 ~ "higher", z <= -0.25 ~ "lower", TRUE ~ "average")
}

fit_profiles <- function(set_name) {
  variables <- profile_sets[[set_name]]
  scores <- profile_base %>%
    select(Part, Condition, all_of(names(variables))) %>%
    drop_na()
  score_matrix <- select(scores, all_of(names(variables)))

  # Fewest profiles within 2 BIC points of the best; at least 2 are shown.
  bic_fit <- Mclust(score_matrix, G = 1:4, verbose = FALSE)
  best_bic_per_g <- apply(bic_fit$BIC, 1, max, na.rm = TRUE)
  chosen_g <- min(as.integer(names(best_bic_per_g)[
    best_bic_per_g >= bic_fit$bic - 2
  ]))
  shown_fit <- Mclust(score_matrix, G = max(chosen_g, 2), verbose = FALSE)

  bic_table <-
    as.data.frame(unclass(bic_fit$BIC)) %>%
    as_tibble(rownames = "n_profiles") %>%
    pivot_longer(-n_profiles, names_to = "covariance", values_to = "bic") %>%
    filter(!is.na(bic)) %>%
    mutate(profile_set = set_name, n_profiles = as.integer(n_profiles)) %>%
    arrange(desc(bic))

  members <- scores %>%
    mutate(
      mclust_class = shown_fit$classification,
      assignment_certainty = apply(shown_fit$z, 1, max)
    ) %>%
    group_by(mclust_class) %>%
    mutate(order_value = mean(.data[[names(variables)[1]]])) %>%
    ungroup() %>%
    mutate(profile = dense_rank(order_value)) %>%
    select(-mclust_class, -order_value)

  labels <- members %>%
    group_by(profile) %>%
    summarise(across(all_of(names(variables)), mean), .groups = "drop") %>%
    pivot_longer(-profile, names_to = "variable", values_to = "z") %>%
    mutate(text = paste(z_label(z), variables[variable])) %>%
    group_by(profile) %>%
    summarise(profile_label = paste0("P", first(profile), ": ",
                                     paste(text, collapse = ", ")),
              .groups = "drop")

  members <- members %>%
    left_join(labels, by = "profile") %>%
    mutate(profile_set = set_name)

  summary_table <- members %>%
    left_join(
      select(analysis_participants, Part, share_otherdeer, donated_coins,
             affective_empathy, attitude_animals, ecological_behaviour),
      by = "Part"
    ) %>%
    group_by(profile, profile_label) %>%
    summarise(
      n = n(),
      n_video = sum(Condition == "Video"),
      n_vr = sum(Condition == "VR"),
      mean_share_otherdeer = mean(share_otherdeer),
      mean_coins = mean(donated_coins),
      sd_coins = sd(donated_coins),
      prop_all_10_coins = mean(donated_coins == donation_endowment_coins),
      prop_0_coins = mean(donated_coins == 0),
      mean_affective_empathy = mean(affective_empathy),
      mean_aas = mean(attitude_animals),
      mean_geb = mean(ecological_behaviour),
      mean_assignment_certainty = mean(assignment_certainty),
      .groups = "drop"
    ) %>%
    mutate(
      profile_set = set_name,
      role = profile_set_role[[set_name]],
      variables = paste(variables, collapse = ", "),
      small_profile = n < 10,
      shown_model = sprintf("%s, %d profiles (BIC %.1f)",
                            shown_fit$modelName, shown_fit$G, shown_fit$bic),
      bic_preferred_model = sprintf("%s, %d profile(s) (BIC %.1f)",
                                    bic_fit$modelName, bic_fit$G,
                                    bic_fit$bic),
      chosen_n_profiles = chosen_g,
      shown_is_bic_preferred = shown_fit$G == bic_fit$G,
      bic_difference_to_preferred = bic_fit$bic - shown_fit$bic
    ) %>%
    relocate(profile_set, role, variables)

  list(bic = bic_table, members = members, summary = summary_table)
}

profile_results <- map(set_names(names(profile_sets)), fit_profiles)

exploratory_profiles <- map_dfr(profile_results, "summary")
profile_bic <- map_dfr(profile_results, "bic")
profile_members <- map_dfr(profile_results, "members") %>%
  select(profile_set, Part, Condition, profile, profile_label,
         assignment_certainty)

# Deer gaze between profiles that were formed without gaze ---------------------

test_profile_gaze <- function(set_name) {
  model_data <- profile_members %>%
    filter(profile_set == set_name) %>%
    left_join(select(analysis_participants, Part, share_otherdeer),
              by = "Part") %>%
    mutate(profile = factor(profile))
  fit <- lm(share_otherdeer ~ Condition + profile, data = model_data)
  profile_row <- anova(fit)["profile", ]
  tibble(
    profile_set = set_name,
    test = "F test of profile after medium (type I, lm)",
    df_profile = profile_row$Df,
    df_residual = df.residual(fit),
    statistic = profile_row$`F value`,
    p_value = profile_row$`Pr(>F)`,
    n_participants = nrow(model_data)
  )
}

profile_gaze_tests <- map_dfr(sets_without_gaze, test_profile_gaze)

# Questionnaires between the behaviour profiles --------------------------------

questionnaire_outcomes <- c(
  attitude_animals = "AAS-5",
  ecological_behaviour = "GEB",
  affective_empathy = "affective empathy"
)

test_profile_questionnaire <- function(outcome, set_name = "behaviour") {
  model_data <- profile_members %>%
    filter(profile_set == set_name) %>%
    left_join(select(analysis_participants, Part, all_of(outcome)),
              by = "Part") %>%
    mutate(profile = factor(profile), score = .data[[outcome]])
  fit <- lm(score ~ Condition + profile, data = model_data)
  profile_row <- anova(fit)["profile", ]
  means <- model_data %>%
    group_by(profile) %>%
    summarise(mean = mean(score), .groups = "drop")
  tibble(
    profile_set = set_name,
    outcome = questionnaire_outcomes[[outcome]],
    test = "F test of profile after medium (type I, lm)",
    df_profile = profile_row$Df,
    df_residual = df.residual(fit),
    statistic = profile_row$`F value`,
    p_value = profile_row$`Pr(>F)`,
    profile_means = paste0("P", means$profile, " ", round(means$mean, 2),
                           collapse = "; "),
    n_participants = nrow(model_data)
  )
}

profile_questionnaire_tests <-
  map_dfr(names(questionnaire_outcomes), test_profile_questionnaire)

# Save and summary -------------------------------------------------------------

save_table(exploratory_profiles, "exploratory_profiles")
save_table(profile_bic, "exploratory_profile_bic")
save_data(profile_members, "exploratory_profile_members")
save_table(profile_gaze_tests, "exploratory_profile_gaze")
save_table(profile_questionnaire_tests, "exploratory_profile_questionnaires")

exploratory_profiles %>%
  distinct(profile_set, role, bic_preferred_model, shown_model,
           chosen_n_profiles) %>%
  print(width = Inf)
print(select(exploratory_profiles, profile_set, profile_label, n, n_video,
             n_vr, mean_share_otherdeer, mean_coins, prop_all_10_coins,
             mean_affective_empathy, small_profile),
      n = Inf, width = Inf)
print(profile_gaze_tests, width = Inf)
print(profile_questionnaire_tests, width = Inf)
