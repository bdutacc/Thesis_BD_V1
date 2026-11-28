# Surveys and donation ---------------------------------------------------------

source("R/00_config.R")
source("R/utils.R")

sessions <- read_rds(file.path(dir_out, "sessions.rds"))
qc_flags <- read_rds(file.path(dir_out, "qc_flags.rds"))

# Read ------------------------------------------------------------------------

read_survey <- function(file, Phase) {
  read_delim(
    file.path(path_survey, file),
    delim = ";",
    col_types = cols(.default = col_character()),
    na = c("", "NULL", "-99"),
    name_repair = "unique_quiet"     # item labels repeat (e.g. MOBILITY)
  ) %>%
    mutate(
      Response = paste0(file, ":", row_number() + 1),
      Phase = Phase,
      raw_code = .[[8]],
      Part = norm_part(raw_code),
      start = ymd_hm(paste(STARTDATE, STARTTIME), tz = tz_local),
      duration_s = as.numeric(DURATION)
    ) %>%
    left_join(select(sessions, Part, survey_reference), by = "Part") %>%
    mutate(
      minutes_from_session = as.numeric(start - survey_reference,
                                        units = "mins"),
      known_part = str_detect(Part, "^[CP][0-9]{2}$") &
        !is.na(survey_reference)
    )
}

post_responses <- read_survey("Post_GEB_AAS.csv", "post")
pre_responses <- read_survey("Pre_GEB_AAS.csv", "pre")
qcae_responses <- read_survey("Pre_QCAE.csv", "pre")

# Select: Post_GEB_AAS ---------------------------------------------------------

post_responses <-
  post_responses %>%
  arrange(Part, start) %>%
  group_by(Part) %>%
  mutate(attempt = row_number(), n_responses = n()) %>%
  ungroup() %>%
  mutate(
    days_from_session = minutes_from_session / 1440,
    rule = Part %in% post_rule_part,
    decision = case_when(
      !known_part ~ "check",
      rule & n_responses >= 2 & attempt == 2 ~ "use",
      rule & n_responses >= 2 ~ "exclude",
      rule & days_from_session >= post_min_days ~ "use",
      rule ~ "exclude",
      n_responses == 1 ~ "use",
      TRUE ~ "check"
    ),
    reason = case_when(
      !known_part ~ "code matches no participant",
      rule & n_responses >= 2 & attempt == 2 ~ "C01-C24: second attempt",
      rule & n_responses >= 2 ~ "C01-C24: not the second attempt",
      rule & days_from_session >= post_min_days ~
        "C01-C24: single attempt >= 6 days after session",
      rule ~ "C01-C24: single attempt < 6 days after session",
      n_responses == 1 ~ "single response",
      TRUE ~ "more than one response outside C01-C24"
    )
  )

# Select: pre-surveys ----------------------------------------------------------

select_pre <- function(responses) {
  responses %>%
    mutate(
      in_window = between(
        minutes_from_session, pre_window_min[1], pre_window_min[2]
      ),
      distance = if_else(in_window, abs(minutes_from_session), Inf)
    ) %>%
    group_by(Part) %>%
    mutate(
      n_responses = n(),
      closest = distance == min(distance) & in_window
    ) %>%
    ungroup() %>%
    mutate(
      decision = case_when(
        !known_part ~ "check",
        n_responses == 1 ~ "use",
        closest ~ "use",
        TRUE ~ "exclude"
      ),
      reason = case_when(
        !known_part ~ "code matches no participant",
        n_responses == 1 & !in_window ~ sprintf(
          "single response, %.0f min from session start",
          minutes_from_session
        ),
        n_responses == 1 ~ "single response",
        closest ~ "duplicate code; closest to session start",
        TRUE ~ "duplicate code; another response is closer"
      )
    )
}

pre_responses <- select_pre(pre_responses)
qcae_responses <- select_pre(qcae_responses)

# Score: item level (one row per participant, phase and item) ------------------

items_long <- function(responses, columns, Instrument) {
  responses %>%
    filter(decision == "use") %>%
    select(Response, Part, Phase, all_of(columns)) %>%
    pivot_longer(
      all_of(columns),
      names_to = "label",
      values_to = "answer"
    ) %>%
    group_by(Response) %>%
    mutate(Item = row_number(), Instrument = Instrument) %>%
    ungroup()
}

geb_columns <- names(pre_responses)[9:58]
aas_columns <- names(pre_responses)[59:63]
qcae_columns <- names(qcae_responses)[9:39]

geb_items <-
  bind_rows(
    items_long(pre_responses, geb_columns, "GEB"),
    items_long(post_responses, geb_columns, "GEB")
  ) %>%
  mutate(
    answer = str_trim(answer),
    raw = unname(geb_answer_scores[answer]),     # "Not applicable" -> NA
    score = if_else(Item %in% geb_negative_items, 1 - raw, raw),
    Scale = "GEB"
  )

aas_items <-
  bind_rows(
    items_long(pre_responses, aas_columns, "AAS"),
    items_long(post_responses, aas_columns, "AAS")
  ) %>%
  mutate(
    raw = as.numeric(answer),
    score = if_else(Item %in% aas_reverse_items, 6 - raw, raw),
    Scale = "AAS"
  )

qcae_items <-
  items_long(qcae_responses, qcae_columns, "QCAE") %>%
  mutate(
    raw = as.numeric(answer),
    score = if_else(Item %in% qcae_reverse_items, 5 - raw, raw)
  ) %>%
  left_join(qcae_subscales, by = "Item")

surveys_items <- bind_rows(geb_items, aas_items, qcae_items) %>%
  select(Response, Part, Phase, Instrument, Item, label, answer, raw, score,
         Scale, Dimension)

# Check answers are within the expected ranges ---------------------------------

bad_answers <- bind_rows(
  geb_items %>%
    filter(!is.na(answer), is.na(raw), answer != geb_missing_answer),
  aas_items %>% filter(!is.na(answer), !raw %in% 1:5),
  qcae_items %>% filter(!is.na(answer), !raw %in% 1:4)
)
if (nrow(bad_answers) > 0) {
  print(bad_answers)
  stop("Unexpected survey answers (printed above); scoring stopped.")
}

# Score: scale level (one row per participant, phase and scale) ----------------

# GEB: Rasch person scores (Kaiser, 2020); cached.
geb_matrix <-
  geb_items %>%
  mutate(response = paste(Part, Phase, sep = "|")) %>%
  select(response, Item, score) %>%
  pivot_wider(names_from = Item, values_from = score) %>%
  column_to_rownames("response") %>%
  as.matrix()

rasch_cache <- file.path(
  dir_cache, paste0("geb_rasch_", rlang::hash(geb_matrix), ".rds")
)
if (file.exists(rasch_cache)) {
  geb_person_scores <- read_rds(rasch_cache)
} else {
  message("estimating the GEB Rasch model (a few minutes)")
  geb_rasch <- eRm::RM(geb_matrix)
  geb_person_scores <- coef(eRm::person.parameter(geb_rasch))
  write_rds(geb_person_scores, rasch_cache)
}

geb_scores <-
  tibble(
    response = names(geb_person_scores),
    score = unname(geb_person_scores)
  ) %>%
  separate(response, into = c("Part", "Phase"), sep = "\\|") %>%
  left_join(
    geb_items %>%
      group_by(Part, Phase) %>%
      summarise(n_items = sum(!is.na(score)), .groups = "drop"),
    by = c("Part", "Phase")
  ) %>%
  mutate(Scale = "GEB")

surveys_scored <-
  bind_rows(
    geb_scores,
    geb_items %>%
      group_by(Part, Phase) %>%
      summarise(
        Scale = "GEB_proportion",
        n_items = sum(!is.na(score)),
        score = mean(score, na.rm = TRUE),
        .groups = "drop"
      ),
    aas_items %>%
      group_by(Part, Phase, Scale) %>%
      summarise(
        n_items = sum(!is.na(score)),
        score = if_else(all(!is.na(score)), mean(score), NA_real_),
        .groups = "drop"
      ),
    aas_items %>%
      group_by(Part, Phase) %>%
      summarise(
        Scale = "AAS_sum",
        n_items = sum(!is.na(score)),
        score = if_else(all(!is.na(score)), sum(score), NA_real_),
        .groups = "drop"
      ),
    qcae_items %>%
      pivot_longer(c(Scale, Dimension), values_to = "Scale_name") %>%
      bind_rows(mutate(qcae_items, Scale_name = "QCAE_Total")) %>%
      group_by(Part, Phase, Scale = Scale_name) %>%
      summarise(
        n_items = sum(!is.na(score)),
        score = if_else(all(!is.na(score)), sum(score), NA_real_),
        .groups = "drop"
      )
  ) %>%
  left_join(select(sessions, Part, Condition), by = "Part") %>%
  select(Part, Condition, Phase, Scale, score, n_items) %>%
  arrange(Part, Phase, Scale)

# Donation --------------------------------------------------------------------

as_amount <- function(x) suppressWarnings(as.numeric(x))

# Video: euros in Participants.xlsx, converted to coins. VR: coins.
video_donations <-
  read_excel(
    path_participants,
    sheet = "Clean List",
    col_types = "text",
    .name_repair = "unique_quiet"
  ) %>%
  select(
    Part = starts_with("Participant ID"),
    global = starts_with("Global"),
    local = starts_with("Local"),
    kept = "Self"
  ) %>%
  filter(str_detect(Part, "^C[0-9]+")) %>%
  mutate(
    Part = norm_part(Part),
    Condition = "Video",
    across(c(global, local, kept), function(euros) {
      as_amount(euros) / coin_eur
    })
  )

vr_donations <-
  read_excel(
    path_vr_donations,
    sheet = "Ongoing",
    skip = 1,                # row 1 only says "Donation" and "Note"
    col_types = "text",
    .name_repair = "unique_quiet"
  ) %>%
  select(ID, kept = Keep, global = Global, local = Local) %>%
  filter(!is.na(as_amount(ID))) %>%
  mutate(
    Part = sprintf("P%02d", as.integer(ID)),
    Condition = "VR",
    across(c(global, local, kept), as_amount)
  ) %>%
  select(-ID)

donations <-
  bind_rows(video_donations, vr_donations) %>%
  transmute(
    Part, Condition,
    global_coins = global,
    local_coins = local,
    kept_coins = kept,
    donated_coins = global_coins + local_coins,
    donated_prop = donated_coins / donation_endowment_coins,
    donated_any = donated_coins > 0,
    total_coins = donated_coins + kept_coins
  ) %>%
  filter(!is.na(total_coins)) %>%
  arrange(Condition, Part)

# Responses table and flags ----------------------------------------------------

survey_selection <-
  bind_rows(pre_responses, post_responses, qcae_responses) %>%
  transmute(
    Response, Phase, raw_code, Part,
    start = format(start, "%Y-%m-%d %H:%M"),
    minutes_from_session = round(minutes_from_session),
    days_from_session = round(minutes_from_session / 1440, 2),
    duration_s, n_responses, attempt, decision, reason
  )

qc_flags <- bind_rows(
  filter(qc_flags, step != "02_surveys"),
  survey_selection %>%
    filter(decision == "check") %>%
    transmute(Part, step = "02_surveys", issue = paste(Response, reason)),
  donations %>%
    filter(abs(total_coins - donation_endowment_coins) > 0.001) %>%
    transmute(
      Part, step = "02_surveys",
      issue = sprintf("donation adds up to %.1f coins, not %d",
                      total_coins, donation_endowment_coins)
    )
)

# Save -------------------------------------------------------------------------

save_data(survey_selection, "survey_selection")
save_data(surveys_items, "surveys_items")
save_data(surveys_scored, "surveys_scored")
save_data(donations, "donations")
save_data(qc_flags, "qc_flags")

survey_selection %>%
  count(file = str_remove(Response, ":.*"), decision) %>%
  pivot_wider(names_from = decision, values_from = n, values_fill = 0) %>%
  print()

message(
  "02_surveys: post GEB available for ",
  surveys_scored %>% filter(Phase == "post", Scale == "GEB") %>% nrow(),
  " participants"
)

donations %>%
  group_by(Condition) %>%
  summarise(
    n = n(),
    n_donated_nothing = sum(!donated_any),
    n_total_not_10 = sum(abs(total_coins - donation_endowment_coins) > 0.001)
  ) %>%
  print()
