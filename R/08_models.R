# Hypothesis tests (frequentist) -----------------------------------------------

# Coding: video -0.5, VR +0.5; Scene 1 -0.5, Scene 3 +0.5; deer -0.5,
# humans +0.5. Questionnaires as z-scores.

source("R/00_config.R")
source("R/utils.R")
library(glmmTMB)
library(lmerTest)   # lmer() with Satterthwaite df
library(DirichletReg)

analysis_scenes <- read_rds(file.path(dir_out, "analysis_scenes.rds"))
analysis_participants <-
  read_rds(file.path(dir_out, "analysis_participants.rds"))
dwell_by_category <- read_rds(file.path(dir_out, "dwell_by_category.rds"))
aoi_composition <- read_rds(file.path(dir_out, "aoi_composition.rds"))
surveys_scored <- read_rds(file.path(dir_out, "surveys_scored.rds"))

# Data -------------------------------------------------------------------------

effect_code <- function(x, level_high) if_else(x == level_high, 0.5, -0.5)

to_open_unit <- function(share) {
  (share + beta_boundary_offset) / (1 + 2 * beta_boundary_offset)
}

to_open_composition <- function(shares) {
  shares <- (shares + beta_boundary_offset) /
    (1 + ncol(shares) * beta_boundary_offset)
  shares / rowSums(shares)
}

bird_share <-
  dwell_by_category %>%
  filter(Category == "bird") %>%
  select(Part, Scene, share_bird = share_without_self)

scene_data <-
  analysis_scenes %>%
  filter(Scene %in% confirmatory_scenes) %>%
  mutate(Scene = as.character(Scene)) %>%
  left_join(bird_share, by = c("Part", "Scene")) %>%
  mutate(
    medium_vr = effect_code(Condition, "VR"),
    scene_rescue = effect_code(Scene, "S3"),
    usable_min = usable_s / 60,
    across(
      c(share_animate, share_otherdeer, share_human, share_animal,
        share_bird),
      to_open_unit,
      .names = "{.col}_unit"
    )
  )

participant_data <-
  analysis_participants %>%
  mutate(
    medium_vr = effect_code(Condition, "VR"),
    donated_coins = as.integer(round(donated_coins)),
    kept_coins = donation_endowment_coins - donated_coins
  )

area_data <- filter(scene_data, Condition == "Video", expected_animate > 0)
bird_data <- filter(scene_data, Scene == "S1")

composition_data <-
  aoi_composition %>%
  mutate(
    medium_vr = effect_code(Condition, "VR"),
    scene_rescue = effect_code(Scene, "S3")
  )

onscreen_data <-
  analysis_scenes %>%
  filter(Condition == "Video", Scene %in% confirmatory_scenes) %>%
  mutate(Scene = as.character(Scene)) %>%
  select(Part, Condition, Scene, otherdeer = otherdeer_when_available,
         human = human_when_available) %>%
  pivot_longer(c(otherdeer, human), names_to = "Category",
               values_to = "share_when_on_screen") %>%
  filter(!is.na(share_when_on_screen)) %>%
  mutate(
    category_human = effect_code(Category, "human"),
    scene_rescue = effect_code(Scene, "S3"),
    share_unit = to_open_unit(share_when_on_screen)
  )

# Beta, beta-binomial and negative binomial models (glmmTMB) -------------------

tmb_models <- list(
  h1_animate_area = glmmTMB(
    share_animate_unit ~ scene_rescue + offset(qlogis(expected_animate)) +
      (1 | Part),
    data = area_data, family = beta_family()
  ),
  h1_animate = glmmTMB(
    share_animate_unit ~ medium_vr * scene_rescue + (1 | Part),
    data = scene_data, family = beta_family()
  ),
  h2_onscreen = glmmTMB(
    share_unit ~ category_human * scene_rescue + (1 | Part),
    data = onscreen_data, family = beta_family()
  ),
  h3_empathy_deer = glmmTMB(
    share_otherdeer_unit ~ affective_empathy_z * scene_rescue +
      medium_vr * scene_rescue + (1 | Part),
    data = scene_data, family = beta_family()
  ),
  h4_aas_geb_animal = glmmTMB(
    share_animal_unit ~ attitude_animals_z + ecological_behaviour_z +
      medium_vr * scene_rescue + (1 | Part),
    data = scene_data, family = beta_family()
  ),
  h4_aas_only = glmmTMB(
    share_animal_unit ~ attitude_animals_z + medium_vr * scene_rescue +
      (1 | Part),
    data = scene_data, family = beta_family()
  ),
  h4_geb_only = glmmTMB(
    share_animal_unit ~ ecological_behaviour_z + medium_vr * scene_rescue +
      (1 | Part),
    data = scene_data, family = beta_family()
  ),
  h5_donation = glmmTMB(
    cbind(donated_coins, kept_coins) ~ share_otherdeer_z + medium_vr,
    data = participant_data, family = betabinomial()
  ),
  h5_donation_weighted = glmmTMB(
    cbind(donated_coins, kept_coins) ~ share_otherdeer_weighted_z +
      medium_vr,
    data = participant_data, family = betabinomial()
  ),
  h5_attitudes = glmmTMB(
    cbind(donated_coins, kept_coins) ~ attitude_animals_z +
      ecological_behaviour_z + medium_vr,
    data = participant_data, family = betabinomial()
  ),
  h5_empathy = glmmTMB(
    cbind(donated_coins, kept_coins) ~ affective_empathy_z + medium_vr,
    data = participant_data, family = betabinomial()
  ),
  condition_deer = glmmTMB(
    share_otherdeer_unit ~ medium_vr * scene_rescue + (1 | Part),
    data = scene_data, family = beta_family()
  ),
  condition_human = glmmTMB(
    share_human_unit ~ medium_vr * scene_rescue + (1 | Part),
    data = scene_data, family = beta_family()
  ),
  condition_bird_s1 = glmmTMB(share_bird_unit ~ medium_vr, data = bird_data,
                       family = beta_family()),
  secondary_visits = glmmTMB(
    n_visits ~ medium_vr * scene_rescue + offset(log(usable_min)) +
      (1 | Part),
    data = scene_data, family = nbinom2()
  ),
  secondary_transitions = glmmTMB(
    n_transitions ~ medium_vr * scene_rescue + offset(log(usable_min)) +
      (1 | Part),
    data = scene_data, family = nbinom2()
  )
)

# Linear mixed models (lmerTest) -----------------------------------------------

# H2 secondary: log(human / deer share), both media.
h2_shares <- to_open_composition(cbind(
  otherdeer = composition_data$share_otherdeer,
  human = composition_data$share_human,
  rest = composition_data$share_inanimate + composition_data$share_bird
))
h2_logratio_data <-
  composition_data %>%
  mutate(log_human_deer = log(h2_shares[, "human"] /
                                h2_shares[, "otherdeer"]))

lmer_models <- list(
  h2_logratio = lmer(log_human_deer ~ scene_rescue * medium_vr + (1 | Part),
                     data = h2_logratio_data),
  secondary_entropy = lmer(
    transition_entropy ~ medium_vr * scene_rescue + (1 | Part),
    data = scene_data
  )
)

# H1: Dirichlet regression -----------------------------------------------------

h1_data <- as.data.frame(filter(composition_data, Scene == "S1"))
h1_data$categories <- DR_data(to_open_composition(cbind(
  otherdeer = h1_data$share_otherdeer,
  bird = h1_data$share_bird,
  human = h1_data$share_human,
  inanimate = h1_data$share_inanimate
)), base = 1)
h1_dirichlet <- DirichReg(categories ~ medium_vr | 1, data = h1_data,
                          model = "alternative", base = 1)

h1_beta <- unlist(coef(h1_dirichlet)$beta)
h1_vcov <- vcov(h1_dirichlet)[seq_along(h1_beta), seq_along(h1_beta)]
names(h1_beta) <- names(h1_beta) %>%
  str_replace("\\.\\(Intercept\\)$", ".Intercept")
dimnames(h1_vcov) <- list(names(h1_beta), names(h1_beta))

set.seed(model_seed)
# Pairwise share differences, simulated from the estimates.
h1_draws <- MASS::mvrnorm(10000, h1_beta, h1_vcov)
h1_shares_at <- function(medium_vr) {
  linear <- cbind(
    otherdeer = 0,
    bird = h1_draws[, "bird.Intercept"] +
      medium_vr * h1_draws[, "bird.medium_vr"],
    human = h1_draws[, "human.Intercept"] +
      medium_vr * h1_draws[, "human.medium_vr"],
    inanimate = h1_draws[, "inanimate.Intercept"] +
      medium_vr * h1_draws[, "inanimate.medium_vr"]
  )
  exp(linear) / rowSums(exp(linear))
}
h1_shares_both <- h1_shares_at(0)

# Coefficient tables -----------------------------------------------------------

tmb_table <- function(model, model_name) {
  summary(model)$coefficients$cond %>%
    as_tibble(rownames = "effect") %>%
    transmute(
      model = model_name, effect,
      estimate = Estimate, se = `Std. Error`,
      lower = estimate - qnorm(0.975) * se,
      upper = estimate + qnorm(0.975) * se,
      statistic = `z value`, df = NA_real_, p_value = `Pr(>|z|)`,
      test = "Wald z"
    )
}

lmer_table <- function(model, model_name) {
  summary(model)$coefficients %>%
    as_tibble(rownames = "effect") %>%
    transmute(
      model = model_name, effect,
      estimate = Estimate, se = `Std. Error`,
      lower = estimate - qt(0.975, df) * se,
      upper = estimate + qt(0.975, df) * se,
      statistic = `t value`, df, p_value = `Pr(>|t|)`,
      test = "Satterthwaite t"
    )
}

combination <- function(model, model_name, weights, effect_name) {
  if (inherits(model, "glmmTMB")) {
    b <- fixef(model)$cond
    v <- vcov(model)$cond
  } else {
    b <- fixef(model)
    v <- as.matrix(vcov(model))
  }
  w <- set_names(rep(0, length(b)), names(b))
  w[names(weights)] <- weights
  estimate <- sum(w * b)
  se <- sqrt(as.numeric(t(w) %*% v %*% w))
  tibble(
    model = model_name, effect = effect_name, estimate, se,
    lower = estimate - qnorm(0.975) * se,
    upper = estimate + qnorm(0.975) * se,
    statistic = estimate / se, df = NA_real_,
    p_value = 2 * pnorm(-abs(estimate / se)),
    test = "Wald z, linear combination"
  )
}

derived_effects <- bind_rows(
  combination(tmb_models$h2_onscreen, "h2_onscreen",
              c(scene_rescue = 1, `category_human:scene_rescue` = -0.5),
              "scene change, conspecific deer"),
  combination(tmb_models$h2_onscreen, "h2_onscreen",
              c(scene_rescue = 1, `category_human:scene_rescue` = 0.5),
              "scene change, humans"),
  combination(tmb_models$h3_empathy_deer, "h3_empathy_deer",
              c(affective_empathy_z = 1,
                `affective_empathy_z:scene_rescue` = -0.5),
              "affective_empathy_z in S1"),
  combination(tmb_models$h3_empathy_deer, "h3_empathy_deer",
              c(affective_empathy_z = 1,
                `affective_empathy_z:scene_rescue` = 0.5),
              "affective_empathy_z in S3"),
  combination(lmer_models$h2_logratio, "h2_logratio",
              c(scene_rescue = 1, `scene_rescue:medium_vr` = -0.5),
              "scene change, video"),
  combination(lmer_models$h2_logratio, "h2_logratio",
              c(scene_rescue = 1, `scene_rescue:medium_vr` = 0.5),
              "scene change, VR"),
  combination(lmer_models$h2_logratio, "h2_logratio",
              c(medium_vr = 1, `scene_rescue:medium_vr` = -0.5),
              "medium difference, scene 1"),
  combination(lmer_models$h2_logratio, "h2_logratio",
              c(medium_vr = 1, `scene_rescue:medium_vr` = 0.5),
              "medium difference, scene 3")
)

h1_se <- sqrt(diag(h1_vcov))
h1_pairs <- combn(colnames(h1_shares_both), 2, simplify = FALSE)
h1_estimates <- bind_rows(
  tibble(
    model = "h1_categories_s1", effect = names(h1_beta),
    estimate = h1_beta, se = h1_se,
    lower = h1_beta - qnorm(0.975) * h1_se,
    upper = h1_beta + qnorm(0.975) * h1_se,
    statistic = h1_beta / h1_se, df = NA_real_,
    p_value = 2 * pnorm(-abs(h1_beta / h1_se)),
    test = "Wald z (DirichletReg)"
  ),
  map_dfr(h1_pairs, function(pair) {
    difference <- h1_shares_both[, pair[1]] - h1_shares_both[, pair[2]]
    tibble(
      model = "h1_categories_s1",
      effect = sprintf("%s minus %s (share, S1)", pair[1], pair[2]),
      estimate = mean(difference), se = sd(difference),
      lower = quantile(difference, 0.025),
      upper = quantile(difference, 0.975),
      statistic = mean(difference) / sd(difference), df = NA_real_,
      p_value = 2 * pnorm(-abs(mean(difference) / sd(difference))),
      test = "simulation from the Wald estimates"
    )
  })
)

hypothesis_map <- tribble(
  ~model,                  ~effect,                          ~Hypothesis,
  ~role,
  "h1_categories_s1",      "minus",                          "H1",
  "primary",
  "h1_animate_area",       "Intercept|scene_rescue",          "H1",
  "supplementary",
  "h1_animate",            "Intercept",                      "H1",
  "supplementary",
  "h2_onscreen",           "^category_human:scene_rescue$",  "H2",
  "primary",
  "h2_onscreen",           "scene change",                   "H2",
  "derived",
  "h2_logratio",           "scene",                          "H2",
  "secondary analysis",
  "h3_empathy_deer",       "affective_empathy_z",            "H3",
  "primary",
  "h4_aas_geb_animal",     "_z$",                            "H4",
  "primary",
  "h4_aas_only",           "_z$",                            "H4",
  "sensitivity",
  "h4_geb_only",           "_z$",                            "H4",
  "sensitivity",
  "h5_donation",           "share_otherdeer_z",              "H5",
  "secondary hypothesis",
  "h5_donation_weighted",  "share_otherdeer_weighted_z",     "H5",
  "sensitivity",
  "h5_attitudes",          "_z$",                            "H5",
  "supplementary",
  "h5_empathy",            "affective_empathy_z",            "H5",
  "supplementary",
  "condition_deer",        "medium_vr",                      "Condition",
  "exploratory",
  "condition_human",       "medium_vr",                      "Condition",
  "exploratory",
  "condition_bird_s1",     "medium_vr",                      "Condition",
  "exploratory",
  "secondary_visits",      "medium_vr|scene_rescue",          "secondary",
  "secondary measure",
  "secondary_transitions", "medium_vr|scene_rescue",          "secondary",
  "secondary measure",
  "secondary_entropy",     "medium_vr|scene_rescue",          "secondary",
  "secondary measure"
)

model_sizes <- function(model) {
  frame <- model.frame(model)
  tibble(
    n_participants = if ("Part" %in% names(frame)) {
      n_distinct(frame$Part)
    } else {
      nrow(frame)
    },
    n_observations = nrow(frame)
  )
}
sizes <- bind_rows(
  imap_dfr(tmb_models, ~ mutate(model_sizes(.x), model = .y)),
  imap_dfr(lmer_models, ~ mutate(model_sizes(.x), model = .y)),
  tibble(model = "h1_categories_s1", n_participants = nrow(h1_data),
         n_observations = nrow(h1_data))
)

model_estimates <-
  bind_rows(
    imap_dfr(tmb_models, tmb_table),
    imap_dfr(lmer_models, lmer_table),
    h1_estimates,
    derived_effects
  ) %>%
  left_join(hypothesis_map, by = "model", relationship = "many-to-many") %>%
  mutate(matches = str_detect(effect.x, effect.y)) %>%
  group_by(model, effect.x) %>%
  summarise(
    across(c(estimate, se, lower, upper, statistic, df, p_value, test),
           first),
    Hypothesis = first(Hypothesis),
    role = if (any(matches)) first(role[matches]) else "covariate",
    .groups = "drop"
  ) %>%
  rename(effect = effect.x) %>%
  left_join(sizes, by = "model") %>%
  mutate(model = factor(model, levels = unique(hypothesis_map$model))) %>%
  arrange(model) %>%
  mutate(model = as.character(model)) %>%
  relocate(Hypothesis, model, role, effect)

# Convergence ------------------------------------------------------------------

model_checks <- bind_rows(
  tibble(
    model = names(tmb_models),
    converged = map_lgl(tmb_models, ~ isTRUE(.x$sdr$pdHess) &&
                          .x$fit$convergence == 0),
    note = ""
  ),
  tibble(
    model = names(lmer_models),
    converged = map_lgl(lmer_models, function(m) {
      messages <- m@optinfo$conv$lme4$messages
      is.null(messages) || all(str_detect(messages, "singular"))
    }),
    note = map_chr(lmer_models,
                   ~ if (isSingular(.x)) "singular fit" else "")
  ),
  tibble(
    model = "h1_categories_s1",
    converged = h1_dirichlet$optimization$convergence %in% 1:2,
    note = ""
  )
)

# Expected values for the figures ----------------------------------------------

predict_tmb <- function(model, newdata, scale = 1) {
  newdata$Part <- NA
  link <- predict(model, newdata = newdata, re.form = NA, se.fit = TRUE,
                  type = "link")
  inverse <- family(model)$linkinv
  newdata %>%
    select(-Part) %>%
    mutate(
      estimate = scale * inverse(link$fit),
      lower = scale * inverse(link$fit - qnorm(0.975) * link$se.fit),
      upper = scale * inverse(link$fit + qnorm(0.975) * link$se.fit)
    )
}

medium_rows <- tibble(Condition = c("Video", "VR"), medium_vr = c(-0.5, 0.5))
medium_scene_cells <-
  expand_grid(medium_rows, Scene = confirmatory_scenes) %>%
  mutate(scene_rescue = effect_code(Scene, "S3"))
predictor_grid <- function(values) {
  seq(min(values, na.rm = TRUE), max(values, na.rm = TRUE),
      length.out = 50)
}

h1_predictions <-
  map_dfr(c(Video = -0.5, VR = 0.5, Both = 0), function(code) {
    shares <- h1_shares_at(code)
    tibble(
      Category = colnames(shares),
      estimate = colMeans(shares),
      lower = apply(shares, 2, quantile, 0.025),
      upper = apply(shares, 2, quantile, 0.975)
    )
  }, .id = "Condition") %>%
  mutate(model = "h1_categories_s1", Scene = "S1")

h2_predictions <-
  expand_grid(Category = c("otherdeer", "human"),
              Scene = confirmatory_scenes) %>%
  mutate(category_human = effect_code(Category, "human"),
         scene_rescue = effect_code(Scene, "S3"),
         Condition = "Video") %>%
  predict_tmb(tmb_models$h2_onscreen, .) %>%
  mutate(model = "h2_onscreen")

h3_predictions <-
  expand_grid(
    affective_empathy_z = predictor_grid(scene_data$affective_empathy_z),
    medium_rows
  ) %>%
  mutate(scene_rescue = 0) %>%
  predict_tmb(tmb_models$h3_empathy_deer, .) %>%
  mutate(model = "h3_empathy_deer", predictor = "affective_empathy_z",
         x = affective_empathy_z)

h4_predictions <-
  map_dfr(c("attitude_animals_z", "ecological_behaviour_z"),
          function(predictor) {
            grid <- expand_grid(
              x = predictor_grid(participant_data[[predictor]]),
              medium_rows
            ) %>%
              mutate(attitude_animals_z = 0, ecological_behaviour_z = 0,
                     scene_rescue = 0)
            grid[[predictor]] <- grid$x
            predict_tmb(tmb_models$h4_aas_geb_animal, grid) %>%
              mutate(predictor = predictor)
          }) %>%
  mutate(model = "h4_aas_geb_animal")

deer_mean <- mean(participant_data$share_otherdeer)
deer_sd <- sd(participant_data$share_otherdeer)
h5_predictions <-
  expand_grid(x = predictor_grid(participant_data$share_otherdeer),
              medium_rows) %>%
  mutate(share_otherdeer_z = (x - deer_mean) / deer_sd) %>%
  predict_tmb(tmb_models$h5_donation, ., scale = donation_endowment_coins) %>%
  mutate(model = "h5_donation", predictor = "share_otherdeer")

condition_predictions <- bind_rows(
  predict_tmb(tmb_models$condition_deer, medium_scene_cells) %>%
    mutate(model = "condition_deer", Category = "otherdeer"),
  predict_tmb(tmb_models$condition_human, medium_scene_cells) %>%
    mutate(model = "condition_human", Category = "human"),
  predict_tmb(tmb_models$condition_bird_s1,
              filter(medium_scene_cells, Scene == "S1")) %>%
    mutate(model = "condition_bird_s1", Category = "bird")
)

predict_lmer <- function(model, newdata) {
  design <- model.matrix(delete.response(terms(model)), newdata)
  fit <- as.numeric(design %*% fixef(model))
  se <- sqrt(rowSums((design %*% as.matrix(vcov(model))) * design))
  newdata %>%
    mutate(estimate = fit, lower = fit - qnorm(0.975) * se,
           upper = fit + qnorm(0.975) * se)
}

h1_animate_predictions <-
  predict_tmb(tmb_models$h1_animate, medium_scene_cells) %>%
  mutate(model = "h1_animate", Category = "animate")

secondary_cells <- mutate(medium_scene_cells, usable_min = 1)
secondary_predictions <- bind_rows(
  predict_tmb(tmb_models$secondary_visits, secondary_cells) %>%
    mutate(model = "secondary_visits"),
  predict_tmb(tmb_models$secondary_transitions, secondary_cells) %>%
    mutate(model = "secondary_transitions"),
  predict_lmer(lmer_models$secondary_entropy, medium_scene_cells) %>%
    mutate(model = "secondary_entropy")
)

model_predictions <-
  bind_rows(h1_predictions, h1_animate_predictions, h2_predictions,
            h3_predictions, h4_predictions, h5_predictions,
            condition_predictions,
            secondary_predictions) %>%
  select(model, Condition, Scene, Category, predictor, x, estimate, lower,
         upper)

# Humans within the gaze on deer and humans -----------------------------------

human_within_animate <-
  composition_data %>%
  filter(share_otherdeer + share_human > 0) %>%
  mutate(human_of_deer_human =
           share_human / (share_otherdeer + share_human)) %>%
  group_by(Condition, Scene) %>%
  summarise(
    n_participants = n(),
    mean = mean(human_of_deer_human),
    sd = sd(human_of_deer_human),
    median = median(human_of_deer_human),
    q1 = quantile(human_of_deer_human, 0.25),
    q3 = quantile(human_of_deer_human, 0.75),
    .groups = "drop"
  )

# Comparison with Li et al. (2025) ---------------------------------------------

li_table <- function(model, analysis, outcome) {
  coefficients <- summary(model)$coefficients
  statistic_column <- intersect(c("t value", "z value"), colnames(coefficients))
  p_column <- intersect(c("Pr(>|t|)", "Pr(>|z|)"), colnames(coefficients))
  df <- if ("df" %in% colnames(coefficients)) {
    coefficients[, "df"]
  } else if (inherits(model, "lm") && !inherits(model, "glm")) {
    rep(model$df.residual, nrow(coefficients))
  } else {
    rep(NA_real_, nrow(coefficients))
  }
  critical <- ifelse(is.na(df), qnorm(0.975), qt(0.975, df))
  tibble(
    analysis, outcome,
    parameter = rownames(coefficients),
    estimate = coefficients[, "Estimate"],
    se = coefficients[, "Std. Error"],
    lower = estimate - critical * se,
    upper = estimate + critical * se,
    statistic = coefficients[, statistic_column],
    df, p_value = coefficients[, p_column],
    n_participants = if (inherits(model, "merMod")) {
      n_distinct(model.frame(model)$Part)
    } else {
      nrow(model.frame(model))
    }
  )
}

# Coded as in Li et al. (2025): video 0, VR 1; pre 0, post 1.
li_participants <-
  participant_data %>%
  mutate(condition_vr = as.integer(Condition == "VR"),
         coins_z = as.numeric(scale(donated_coins)))

li_followup <-
  surveys_scored %>%
  filter(Scale %in% c("AAS", "GEB"), Part %in% participant_data$Part) %>%
  group_by(Part, Scale) %>%
  filter(all(c("pre", "post") %in% Phase)) %>%
  ungroup() %>%
  mutate(condition_vr = as.integer(Condition == "VR"),
         time_post = as.integer(Phase == "post")) %>%
  group_by(Scale) %>%
  mutate(score_z = as.numeric(scale(score))) %>%
  ungroup()

li_comparison <- bind_rows(
  li_table(lm(coins_z ~ condition_vr, data = li_participants),
           "donation amount, linear model", "coins donated (z)"),
  map_dfr(c("AAS", "GEB"), function(scale) {
    li_table(lmer(score_z ~ condition_vr * time_post + (1 | Part),
                  data = filter(li_followup, Scale == scale)),
             "one-week follow-up, linear mixed model",
             paste(scale, "score (z)"))
  })
)

# Save and summary -------------------------------------------------------------

save_data(model_estimates, "model_estimates")
save_data(model_predictions, "model_predictions")
save_table(model_estimates, "model_estimates")
save_table(model_checks, "model_checks")
save_table(li_comparison, "li_comparison")
save_table(human_within_animate, "h2_human_within_animate")

model_estimates %>%
  filter(role %in% c("primary", "secondary hypothesis")) %>%
  select(Hypothesis, model, effect, estimate, lower, upper, p_value) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  print(n = Inf, width = Inf)
print(model_checks)
li_comparison %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  print(n = Inf, width = Inf)
print(human_within_animate, width = Inf)
