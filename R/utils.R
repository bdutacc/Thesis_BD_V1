# Helper functions ------------------------------------------------------------

# One spelling for every participant code (C01, P07) ---------------------------

norm_part <- function(x) {
  x <- x %>%
    as.character() %>%
    str_trim() %>%
    str_to_upper() %>%
    str_remove(",+$")
  number <- x %>%
    str_extract("[0-9]+") %>%
    as.integer()
  case_when(
    x %in% pilot_codes ~ "PILOT",
    str_detect(x, "^C[0-9]{1,2}$") ~ sprintf("C%02d", number),
    str_detect(x, "^[0-9]{1,2}C$") ~ sprintf("C%02d", number),
    str_detect(x, "^[0-9]{1,2}$") ~ sprintf("P%02d", number),
    TRUE ~ x
  )
}

# Clock time as text with milliseconds -----------------------------------------

format_ms <- function(time, tz) {
  format(time + 0.0005, format = "%Y-%m-%d %H:%M:%OS3", tz = tz)
}

# Save data for later steps (.rds) or a result table (.csv) --------------------

save_data <- function(table, name) {
  write_rds(table, file.path(dir_out, paste0(name, ".rds")), compress = "gz")
}

save_table <- function(table, name) {
  table %>%
    mutate(
      across(where(is.POSIXct) & ends_with("_utc"), ~ format_ms(.x, "UTC")),
      across(where(is.POSIXct), ~ format_ms(.x, tz_local))
    ) %>%
    write_csv(file.path(dir_out, paste0(name, ".csv")), na = "")
}
