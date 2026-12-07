# Doctors kept apart (the optional `apart` sheet, rule APART): one row per
# pair, such as two parents who can't both be at work overnight. If either
# doctor works one of the row's `shifts` (cover slots, separated by ";"; a
# 24-hour shift filling the night counts as a night), the other works no
# shift starting the same day. Blank `shifts` keeps them apart on every
# shift. Both may work the same day otherwise, e.g. 1st and 2nd on.

# Each row both ways round: doctor_id works one of `slots`, other_id must be off
apart_rows <- function(inputs) {
  rows <- inputs$apart |>
    filter(!is.na(doctor_a), !is.na(doctor_b)) |>
    mutate(slots = map(shifts, \(s) {
      if (is_blank(s)) NA_character_ else stringr::str_trim(unlist(stringr::str_split(s, ";")))
    }))
  bind_rows(
    transmute(rows, doctor_id = doctor_a, other_id = doctor_b, slots),
    transmute(rows, doctor_id = doctor_b, other_id = doctor_a, slots)
  ) |>
    unnest(slots) |>
    rename(slot = slots)
}

# The shift codes each row's slots are filled by (all shifts for a blank row)
apart_triggers <- function(inputs) {
  covers <- shift_covers(inputs$shifts)
  rows <- apart_rows(inputs)
  bind_rows(
    inner_join(filter(rows, !is.na(slot)), covers, by = "slot", relationship = "many-to-many"),
    cross_join(filter(rows, is.na(slot)), distinct(covers, shift_code))
  ) |>
    distinct(doctor_id, other_id, shift_code)
}

# x[a, t, trigger] + x[b, t, any] <= 1 for each pair of shift variables
apart_part <- function(x, inputs) {
  if (!rule_on(inputs, "APART") || nrow(inputs$apart) == 0) {
    return(NULL)
  }
  pairs <- x |>
    select(doctor_id, t, shift_code, j) |>
    inner_join(apart_triggers(inputs), by = c("doctor_id", "shift_code")) |>
    inner_join(select(x, other_id = doctor_id, t, other_j = j), by = c("other_id", "t"),
               relationship = "many-to-many") |>
    transmute(lo_j = pmin(j, other_j), hi_j = pmax(j, other_j)) |>
    distinct() |>
    mutate(con = paste("APART", lo_j, hi_j))
  if (nrow(pairs) == 0) {
    return(NULL)
  }
  list(terms = bind_rows(
    transmute(pairs, con, j = lo_j, coef = 1),
    transmute(pairs, con, j = hi_j, coef = 1)
  ) |>
    constraint("APART", hi = 1))
}

check_apart <- function(si, inputs) {
  if (nrow(inputs$apart) == 0) {
    return(NULL)
  }
  si |>
    select(doctor_id, date, code) |>
    inner_join(apart_triggers(inputs), by = c("doctor_id", code = "shift_code")) |>
    inner_join(select(si, other_id = doctor_id, date, other_code = code), by = c("other_id", "date"),
               relationship = "many-to-many") |>
    # A pair both on trigger shifts is one breach, not two
    mutate(key = paste(date, pmin(doctor_id, other_id), pmax(doctor_id, other_id))) |>
    distinct(key, .keep_all = TRUE) |>
    with(violations("APART", doctor_id, date,
                    detail = sprintf("%s while %s works %s the same day", code, other_id, other_code)))
}
