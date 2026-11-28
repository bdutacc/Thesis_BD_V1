# Sensitivity analyses: do the conclusions depend on analysis decisions? -------
#
# Each variant changes one decision in 00_config.R and reruns 05 to 08 in a
# temporary folder, so the main results in output/ are not touched.
# H1 is summarised with delta-method standard errors (no simulation), so that
# variants are not affected by simulation noise. Takes about 12 minutes.

source("R/00_config.R")
source("R/utils.R")
library(DirichletReg)

variants <- tribble(
  ~variant, ~label, ~override,
  "main", "Main analysis", "",
  "valid_90", "Scenes need at least 90% valid gaze",
  "min_usable_prop <- 0.9",
  "accuracy_05", "Video validation accuracy at most 0.5 deg",
  "video_max_val_accuracy_deg <- 0.5",
  "keep_excluded", "Motion sickness and speed rules dropped",
  "excluded_by_decision <- character(0); max_relative_speed_index <- Inf",
  "offset_01", "Boundary offset 0.01 instead of 0.001",
  "beta_boundary_offset <- 0.01"
)

inputs <- c("sessions", "survey_selection", "qc_flags", "video_grid",
            "vr_grid", "surveys_scored", "donations", "video_aoi_area")
steps <- c("05_qc", "06_measures", "07_analysis_data", "08_models")

run_variant <- function(variant, override) {
  dir_tmp <- file.path(tempdir(), paste0("sensitivity_", variant))
  unlink(dir_tmp, recursive = TRUE)
  dir.create(file.path(dir_tmp, "R"), recursive = TRUE)
  dir.create(file.path(dir_tmp, "output", "cache"), recursive = TRUE)
  file.copy(list.files("R", full.names = TRUE), file.path(dir_tmp, "R"))
  file.copy(file.path(dir_out, paste0(inputs, ".rds")),
            file.path(dir_tmp, "output"))
  if (file.exists(".Renviron")) file.copy(".Renviron", dir_tmp)
  cat("\n", override, "\n", file = file.path(dir_tmp, "R", "00_config.R"),
      append = TRUE)
  for (step in steps) {
    status <- withr::with_dir(
      dir_tmp,
      system2(file.path(R.home("bin"), "Rscript"),
              file.path("R", paste0(step, ".R")),
              stdout = FALSE, stderr = FALSE)
    )
    if (status != 0) stop(variant, ": ", step, " failed")
  }
  message("finished ", variant)
  file.path(dir_tmp, "output")
}

# H1 with delta-method standard errors ----------------------------------------

h1_delta <- function(dir_variant) {
  offset <- beta_boundary_offset
  config <- readLines(file.path(dirname(dir_variant), "R", "00_config.R"))
  if (any(str_detect(config, "beta_boundary_offset <- 0.01"))) offset <- 0.01
  categories <- c("otherdeer", "bird", "human", "inanimate")
  d <- read_rds(file.path(dir_variant, "aoi_composition.rds")) %>%
    filter(Scene == "S1") %>%
    mutate(medium_vr = if_else(Condition == "VR", 0.5, -0.5)) %>%
    as.data.frame()
  shares <- as.matrix(d[paste0("share_", categories)])
  shares <- (shares + offset) / (1 + ncol(shares) * offset)
  d$y <- DR_data(shares / rowSums(shares), base = 1)
  fit <- DirichReg(y ~ medium_vr | 1, data = d, model = "alternative",
                   base = 1)
  beta <- unlist(coef(fit)$beta)
  v <- vcov(fit)[seq_along(beta), seq_along(beta)]
  intercepts <- str_detect(names(beta), "Intercept")
  share_at_zero <- function(b) {
    e <- exp(c(0, b[intercepts]))
    setNames(e / sum(e), categories)
  }
  combn(categories, 2, simplify = FALSE) %>%
    map_dfr(function(p) {
      f <- function(b) share_at_zero(b)[[p[1]]] - share_at_zero(b)[[p[2]]]
      g <- numDeriv::grad(f, beta)
      se <- sqrt(as.numeric(t(g) %*% v %*% g))
      tibble(Hypothesis = "H1", model = "h1_categories_s1",
             effect = paste(p, collapse = " minus "),
             estimate = f(beta), lower = f(beta) - 1.96 * se,
             upper = f(beta) + 1.96 * se,
             p_value = 2 * pnorm(-abs(f(beta) / se)))
    })
}

# Run and collect -------------------------------------------------------------

key_effects <- tribble(
  ~Hypothesis, ~model,               ~effect,
  "H2",        "h2_onscreen",        "category_human:scene_rescue",
  "H3",        "h3_empathy_deer",    "affective_empathy_z",
  "H4",        "h4_aas_geb_animal",  "attitude_animals_z",
  "H4",        "h4_aas_geb_animal",  "ecological_behaviour_z",
  "H5",        "h5_donation",        "share_otherdeer_z",
  "H6",        "h6_deer",            "medium_vr",
  "H6",        "h6_deer",            "medium_vr:scene_rescue",
  "H6",        "h6_human",           "medium_vr",
  "H6",        "h6_human",           "medium_vr:scene_rescue",
  "H6",        "h6_bird_s1",         "medium_vr"
)

sensitivity <- pmap_dfr(variants, function(variant, label, override) {
  dir_variant <- run_variant(variant, override)
  n <- read_rds(file.path(dir_variant, "analysis_participants.rds")) %>%
    count(Condition)
  estimates <- read_rds(file.path(dir_variant, "model_estimates.rds")) %>%
    semi_join(key_effects, by = c("Hypothesis", "model", "effect")) %>%
    select(Hypothesis, model, effect, estimate, lower, upper, p_value)
  bind_rows(h1_delta(dir_variant), estimates) %>%
    mutate(variant = variant, label = label,
           n_video = n$n[n$Condition == "Video"],
           n_vr = n$n[n$Condition == "VR"], .before = 1)
})

# Compare each variant with the main analysis ---------------------------------

main <- sensitivity %>%
  filter(variant == "main") %>%
  select(Hypothesis, model, effect, main_estimate = estimate,
         main_p = p_value)

sensitivity <- sensitivity %>%
  left_join(main, by = c("Hypothesis", "model", "effect")) %>%
  mutate(
    same_direction = sign(estimate) == sign(main_estimate),
    same_decision = (p_value < .05) == (main_p < .05),
    # a non-significant effect may change sign without changing the conclusion
    conclusion_unchanged = same_decision & (same_direction | main_p >= .05)
  ) %>%
  select(-main_estimate, -main_p)

save_table(sensitivity, "sensitivity_analyses")

sensitivity %>%
  group_by(variant, label, n_video, n_vr) %>%
  summarise(effects = n(), unchanged = sum(conclusion_unchanged),
            changed = paste(paste(model, effect)[!conclusion_unchanged],
                            collapse = "; "),
            .groups = "drop") %>%
  print(width = 200)
