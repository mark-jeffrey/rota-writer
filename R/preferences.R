# Standing preferences (the optional `preferences` sheet, rule PREFERENCES):
# one row per doctor and preference, with a weight. Pattern preferences
# (prefer_pattern, avoid_pattern) are costed with the blocks in
# R/patterns.R; the rest cost each shift worked against them:
# * prefer_shift S: any other shift filling a slot S fills, e.g. a 2nd-on
#   day without the night for a doctor who prefers 24-hour shifts. A shift
#   whose `open_to` is "preference" is only open to doctors who prefer it.
# * avoid_shift S: each S.
# * day_off Mon...Sun: each shift starting that weekday.
# * avoid_shift_day S:Day, e.g. 2ND:Mon: each shift filling slot S that
#   starts on that weekday, so a 24-hour shift covering 2ND counts too.
#
# A preference with a start_date or end_date counts only for shifts starting
# within its dates, and for blocks whose Monday is within them; blank means
# no limit. A preference-only shift or pattern stays open all year to a
# doctor with any row preferring it.

preference_types <- c("prefer_shift", "avoid_shift", "day_off", "avoid_shift_day", "prefer_pattern",
                      "avoid_pattern")

# An avoid_shift_day value split into its slot and weekday: "2ND:Mon" gives
# slot "2ND" and weekday "Mon"
split_shift_day <- function(value) {
  parts <- stringr::str_split_fixed(coalesce(value, ""), ":", 2)
  tibble::tibble(slot = stringr::str_trim(parts[, 1]), weekday = stringr::str_trim(parts[, 2]))
}

# One-off requests in the requests sheet (requests_part(), check_requests())
request_types <- c("no_oncall", "no_night", "no_day", "no_weekend", "prefer_oncall")

# Shifts that work the day, for no_day requests: those filling any slot that
# is not a night, so a 24-hour 2nd on into the night counts
day_shift_codes <- function(shifts) {
  covers <- shift_covers(shifts)
  night_slots <- shifts$shift_code[shifts$is_night %in% TRUE]
  unique(covers$shift_code[!covers$slot %in% night_slots])
}

# Each preference's dates, blank meaning no limit: `from` and `to`
preference_dates <- function(prefs) {
  dates <- \(col) if (col %in% names(prefs)) as.Date(prefs[[col]]) else rep(as.Date(NA), nrow(prefs))
  mutate(prefs,
         from = coalesce(dates("start_date"), as.Date(-1e6)),
         to = coalesce(dates("end_date"), as.Date(1e6)))
}

# Which requests are firm (REQUESTS_FIRM): the optional firm column, which a
# requests table built in code may leave out
firm_requests <- function(requests) {
  if ("firm" %in% names(requests)) requests$firm %in% TRUE else rep(FALSE, nrow(requests))
}

# Shift-level preference costs (before the rule weight): doctor_id, then
# shift_code, weekday or both, weight and what the preference is
shift_preference_costs <- function(inputs) {
  prefs <- inputs$preferences |>
    mutate(weight = coalesce(weight, 1)) |>
    preference_dates()
  covers <- shift_covers(inputs$shifts)
  prefer <- prefs |>
    filter(preference == "prefer_shift") |>
    select(doctor_id, preferred = value, weight, from, to) |>
    inner_join(covers, by = c(preferred = "shift_code"), relationship = "many-to-many") |>
    inner_join(rename(covers, other = shift_code), by = "slot", relationship = "many-to-many") |>
    filter(other != preferred) |>
    distinct(doctor_id, preferred, shift_code = other, weight, from, to) |>
    transmute(doctor_id, shift_code, weight, from, to, what = paste("prefers", preferred))
  avoid <- prefs |>
    filter(preference == "avoid_shift") |>
    transmute(doctor_id, shift_code = value, weight, from, to, what = paste("avoids", value))
  day_off <- prefs |>
    filter(preference == "day_off") |>
    transmute(doctor_id, weekday = value, weight, from, to, what = paste("prefers", value, "off"))
  shift_day <- prefs |>
    filter(preference == "avoid_shift_day")
  shift_day <- bind_cols(select(shift_day, doctor_id, value, weight, from, to),
                         split_shift_day(shift_day$value)) |>
    inner_join(covers, by = "slot", relationship = "many-to-many") |>
    transmute(doctor_id, shift_code, weekday, weight, from, to, what = paste("avoids", slot, "on", weekday))
  bind_rows(prefer, avoid, day_off, shift_day)
}

# Each worked shift (doctor_id, date, shift_code, ...) against the
# preferences it goes against: one row per shift and preference
shift_preference_hits <- function(worked, inputs) {
  costs <- shift_preference_costs(inputs)
  if (nrow(costs) == 0) {
    return(NULL)
  }
  if (!"weekday" %in% names(costs)) costs$weekday <- NA_character_
  if (!"shift_code" %in% names(costs)) costs$shift_code <- NA_character_
  worked <- mutate(worked, weekday = weekday_of(date))
  bind_rows(
    inner_join(worked, select(filter(costs, !is.na(shift_code), is.na(weekday)), -weekday),
               by = c("doctor_id", "shift_code"), relationship = "many-to-many"),
    inner_join(worked, select(filter(costs, is.na(shift_code), !is.na(weekday)), -shift_code),
               by = c("doctor_id", "weekday"), relationship = "many-to-many"),
    inner_join(worked, filter(costs, !is.na(shift_code), !is.na(weekday)),
               by = c("doctor_id", "shift_code", "weekday"), relationship = "many-to-many")
  ) |>
    filter(date >= from, date <= to) |>
    select(-from, -to)
}

preferences_part <- function(x, inputs) {
  weight <- soft_weight(inputs, "PREFERENCES")
  if (weight == 0) {
    return(NULL)
  }
  hits <- shift_preference_hits(x, inputs)
  if (is.null(hits) || nrow(hits) == 0) {
    return(NULL)
  }
  list(costs = transmute(hits, rule = "PREFERENCES", j, coef = .data$weight * .env$weight))
}

check_preferences <- function(si, inputs) {
  hits <- shift_preference_hits(rename(si, shift_code = code), inputs)
  if (is.null(hits) || nrow(hits) == 0) {
    return(NULL)
  }
  with(hits, violations("PREFERENCES", doctor_id, date, weight = weight,
                        detail = paste(shift_code, "-", what)))
}
