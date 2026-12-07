# Firm requests, back-to-back weekends, a shift avoided on one weekday, and
# doctors kept apart. The consultant example (week 1 starts Monday 1 Feb 2027)
# lists none of these rules, so each test adds the ones it needs.

with_rule <- function(inputs, rule_id, hard_soft, weight = NA_real_) {
  inputs$rules <- dplyr::bind_rows(
    inputs$rules,
    tibble::tibble(rule_id, hard_soft, weight, enabled = TRUE)
  )
  inputs
}

has_var <- function(model, doctor_id, date, shift_code) {
  x <- model$vars[model$vars$kind == "x", ]
  any(x$doctor_id == doctor_id & x$date == as.Date(date) & x$shift_code == shift_code)
}

test_that("avoid_shift_day costs a shift on that weekday, 24-hour shifts included", {
  inputs <- consultant_inputs()
  inputs$preferences <- dplyr::bind_rows(
    inputs$preferences,
    tibble::tibble(doctor_id = c("C01", "C02"), preference = "avoid_shift_day",
                   value = c("2ND:Mon", "2ND:Wed"), weight = c(20, 10))
  )
  prefs <- \(rota) {
    v <- hits(rota, inputs)
    v[v$rule_id == "PREFERENCES" & grepl("avoids", v$detail), ]
  }

  expect_equal(prefs(rota_of("C01", "2027-02-01", "2ND"))$penalty, 20)  # Monday 2nd on
  expect_equal(nrow(prefs(rota_of("C01", "2027-02-01", "1ST"))), 0)     # 1st on is fine
  expect_equal(nrow(prefs(rota_of("C01", "2027-02-02", "2ND"))), 0)     # so is Tuesday
  expect_equal(prefs(rota_of("C02", "2027-02-03", "24H"))$penalty, 10)  # 24H fills the 2nd on

  inputs$preferences$value[nrow(inputs$preferences)] <- "2ND:Funday"
  expect_match(validate_inputs(inputs)$problem, "avoid_shift_day: 2ND:Funday", all = FALSE)
})

test_that("firm requests are never broken, in the model or the checker", {
  inputs <- consultant_inputs() |> with_rule("REQUESTS_FIRM", "hard")
  inputs$requests <- tibble::tibble(
    doctor_id = c("C01", "C03", "C04"), date = as.Date(c("2027-02-03", "2027-02-04", "2027-02-06")),
    request = c("no_night", "no_oncall", "no_weekend"), weight = 50, firm = TRUE
  )
  model <- build_rota_model(inputs)
  expect_false(has_var(model, "C01", "2027-02-03", "NIGHT"))
  expect_true(has_var(model, "C01", "2027-02-03", "1ST"))
  expect_false(has_var(model, "C03", "2027-02-04", "1ST"))
  expect_false(has_var(model, "C04", "2027-02-05", "NIGHT"))  # a Friday night touches the weekend
  expect_true(has_var(model, "C04", "2027-02-04", "NIGHT"))
  expect_false(any(model$costs$rule == "REQUESTS"))

  v <- hits(rota_of(c("C01", "C04"), c("2027-02-03", "2027-02-05"), "NIGHT"), inputs)
  firm <- v[v$rule_id == "REQUESTS_FIRM", ]
  expect_equal(firm$doctor_id, c("C01", "C04"))
  expect_true(all(firm$hard_soft == "hard"))

  # The same requests, not firm, are soft at their weight
  inputs$requests$firm <- FALSE
  v <- hits(rota_of("C01", "2027-02-03", "NIGHT"), inputs)
  expect_equal(v$penalty[v$rule_id == "REQUESTS"], 50)

  inputs$requests$request[1] <- "prefer_oncall"
  inputs$requests$firm[1] <- TRUE
  expect_match(validate_inputs(inputs)$problem, "can't be firm", all = FALSE)
})

test_that("weekends back to back are penalised per pair, Friday nights included", {
  inputs <- consultant_inputs(weeks = 4) |> with_rule("CONSEC_WEEKENDS", "soft", 100)
  pairs <- \(rota) {
    v <- hits(rota, inputs)
    v[v$rule_id == "CONSEC_WEEKENDS", ]
  }

  expect_equal(pairs(rota_of("C01", c("2027-02-06", "2027-02-13"), "2ND"))$penalty, 100)
  expect_equal(nrow(pairs(rota_of("C01", c("2027-02-06", "2027-02-20"), "2ND"))), 0)
  # A Friday night ends on Saturday, so it counts as a weekend
  expect_equal(nrow(pairs(rota_of("C01", c("2027-02-06", "2027-02-12"), c("2ND", "NIGHT")))), 1)
  expect_equal(nrow(pairs(rota_of("C01", c("2027-02-06", "2027-02-13", "2027-02-20"), "2ND"))), 2)

  inputs$staff$consec_weekends_ok[inputs$staff$doctor_id == "C01"] <- TRUE
  expect_equal(nrow(pairs(rota_of("C01", c("2027-02-06", "2027-02-13"), "2ND"))), 0)
})

test_that("the model scores back-to-back weekends and avoided weekdays as the checker does", {
  inputs <- consultant_inputs(weeks = 4) |> with_rule("CONSEC_WEEKENDS", "soft", 100)
  inputs$preferences <- dplyr::bind_rows(
    inputs$preferences,
    tibble::tibble(doctor_id = "C01", preference = "avoid_shift_day", value = "2ND:Mon", weight = 20)
  )
  inputs$staff$consec_weekends_ok[inputs$staff$doctor_id == "C07"] <- TRUE
  rota <- dplyr::bind_rows(
    rota_of("C01", c("2027-02-06", "2027-02-13", "2027-02-20"), "2ND"), # three weekends running
    rota_of("C01", "2027-02-08", "2ND"),                                # a Monday 2nd on
    rota_of("C06", c("2027-02-05", "2027-02-13"), "NIGHT"),             # Friday night, then Saturday
    rota_of("C07", c("2027-02-06", "2027-02-13"), "1ST")                # happy to work both
  )
  checked <- check_rota(rota, inputs) |>
    dplyr::filter(hard_soft == "soft") |>
    dplyr::summarise(penalty = sum(penalty), .by = rule_id) |>
    dplyr::arrange(rule_id)
  expect_equal(checked$penalty[checked$rule_id == "CONSEC_WEEKENDS"], 300) # C01 twice, C06 once
  expect_equal(checked$penalty[checked$rule_id == "PREFERENCES"], 20)

  modelled <- model_penalties(rota, inputs)
  expect_equal(modelled$rule, checked$rule_id)
  expect_equal(modelled$penalty, checked$penalty)
})

test_that("doctors kept apart never work the day the other is on nights", {
  inputs <- consultant_inputs() |> with_rule("APART", "hard")
  inputs$apart <- tibble::tibble(doctor_a = "C07", doctor_b = "C08", shifts = "NIGHT")
  apart <- \(rota) {
    v <- hits(rota, inputs)
    v[v$rule_id == "APART", ]
  }

  expect_equal(nrow(apart(rota_of(c("C07", "C08"), "2027-02-02", c("NIGHT", "1ST")))), 1)
  expect_equal(nrow(apart(rota_of(c("C08", "C07"), "2027-02-02", c("NIGHT", "2ND")))), 1)
  expect_equal(nrow(apart(rota_of(c("C07", "C08"), "2027-02-02", c("1ST", "2ND")))), 0) # both on days
  expect_equal(nrow(apart(rota_of(c("C07", "C08"), c("2027-02-02", "2027-02-03"),
                                  c("NIGHT", "1ST")))), 0)                             # the day after
  # A 24-hour shift fills the night
  expect_equal(nrow(apart(rota_of(c("C07", "C08"), "2027-02-02", c("1ST", "24H")))), 1)
  expect_equal(apart(rota_of(c("C07", "C08"), "2027-02-02", c("1ST", "24H")))$hard_soft, "hard")

  # In the model, each clashing pair of shifts is one constraint
  model <- build_rota_model(inputs)
  j_of <- \(d, s) model$vars$j[model$vars$kind == "x" & model$vars$doctor_id == d &
                                 model$vars$date == as.Date("2027-02-02") & model$vars$shift_code == s]
  apart_rows <- model$rows$i[model$rows$rule == "APART"]
  rows_with <- \(j) model$terms$i[model$terms$j == j & model$terms$i %in% apart_rows]
  expect_length(intersect(rows_with(j_of("C07", "NIGHT")), rows_with(j_of("C08", "1ST"))), 1)
  expect_length(intersect(rows_with(j_of("C07", "1ST")), rows_with(j_of("C08", "2ND"))), 0)

  inputs$apart$doctor_b <- "C99"
  expect_match(validate_inputs(inputs)$problem, "Unknown doctor_id: C99", all = FALSE)
})

test_that("a solved rota keeps firm requests and doctors apart, and scores as checked", {
  inputs <- consultant_inputs() |>
    with_rule("REQUESTS_FIRM", "hard") |>
    with_rule("APART", "hard") |>
    with_rule("CONSEC_WEEKENDS", "soft", 100)
  inputs$apart <- tibble::tibble(doctor_a = "C07", doctor_b = "C08", shifts = "NIGHT")
  inputs$requests <- tibble::tibble(doctor_id = "C01", date = as.Date("2027-02-03"),
                                    request = "no_oncall", weight = 1, firm = TRUE)
  solution <- solve_rota(inputs, time_limit = 30)

  expect_equal(solution$status, "Feasible")
  v <- check_rota(solution$rota, inputs)
  expect_equal(nrow(v[v$hard_soft == "hard", ]), 0)
  checked <- v |>
    dplyr::summarise(penalty = sum(penalty), .by = rule_id) |>
    dplyr::arrange(rule_id)
  solved <- solution$penalties |>
    dplyr::filter(!startsWith(rule, "FAIR_"), penalty != 0) |>
    dplyr::arrange(rule)
  expect_equal(solved$rule, checked$rule_id)
  expect_equal(solved$penalty, checked$penalty)
})

test_that("consec_night_weeks_ok lets a doctor work nights in two weeks running", {
  inputs <- consultant_inputs(weeks = 3)
  # 24-hour shifts Mon/Wed/Fri/Sun, then Tue/Thu/Sat the week after
  rota <- rota_of("C02", as.Date("2027-02-01") + c(0, 2, 4, 6, 8, 10, 12), "24H")
  night_weeks <- \(inputs) sum(hits(rota, inputs)$rule_id == "CONSEC_NIGHT_WEEKS")
  expect_equal(night_weeks(inputs), 1)
  expect_true("CONSEC_NIGHT_WEEKS" %in% model_penalties(rota, inputs)$rule)

  inputs$staff$consec_night_weeks_ok[inputs$staff$doctor_id == "C02"] <- TRUE
  expect_equal(night_weeks(inputs), 0)
  expect_false("CONSEC_NIGHT_WEEKS" %in% model_penalties(rota, inputs)$rule)
})

test_that("a preference with dates counts only within them, for shifts and for blocks", {
  inputs <- consultant_inputs(weeks = 4)
  # C03 prefers 7-day 1st-on weeks, but only from week 3; C01 avoids Monday 2nd on in week 1
  c03 <- inputs$preferences$doctor_id == "C03" & inputs$preferences$value == "1ST_7D"
  inputs$preferences$start_date[c03] <- as.Date("2027-02-15")
  inputs$preferences <- dplyr::bind_rows(
    inputs$preferences,
    tibble::tibble(doctor_id = "C01", preference = "avoid_shift_day", value = "2ND:Mon", weight = 20,
                   end_date = as.Date("2027-02-07"))
  )
  rota <- dplyr::bind_rows(
    rota_of("C03", days_from("2027-02-01", 4), "1ST"),  # Mon-Thu in week 1: no preference yet
    rota_of("C03", days_from("2027-02-15", 4), "1ST"),  # Mon-Thu in week 3: against it
    rota_of("C01", c("2027-02-01", "2027-02-08"), "2ND") # Mondays in weeks 1 and 2
  )
  v <- check_rota(rota, inputs)
  prefs <- v[v$rule_id == "PREFERENCES", ]
  expect_equal(prefs$start_date, as.Date(c("2027-02-01", "2027-02-15")))
  expect_equal(prefs$doctor_id, c("C01", "C03"))

  checked <- v |>
    dplyr::filter(hard_soft == "soft") |>
    dplyr::summarise(penalty = sum(penalty), .by = rule_id) |>
    dplyr::arrange(rule_id)
  modelled <- model_penalties(rota, inputs)
  expect_equal(modelled$rule, checked$rule_id)
  expect_equal(modelled$penalty, checked$penalty)

  inputs$preferences$end_date[c03] <- as.Date("2027-02-01")
  expect_match(validate_inputs(inputs)$problem, "ends before it starts", all = FALSE)
})

test_that("each week with on-call work costs once, so 2nd ons bunch into weeks already worked", {
  inputs <- consultant_inputs(weeks = 3) |> with_rule("ONCALL_WEEKS", "soft", 20)
  weeks <- \(rota) {
    v <- hits(rota, inputs)
    v[v$rule_id == "ONCALL_WEEKS", ]
  }
  together <- rota_of("C01", c(days_from("2027-02-01", 4), as.Date("2027-02-06")),
                      c(rep("1ST", 4), "2ND"))                # Mon-Thu 1st on, 2nd on Saturday
  apart <- rota_of("C01", c(days_from("2027-02-01", 4), as.Date("2027-02-13")),
                   c(rep("1ST", 4), "2ND"))                   # 2nd on the next Saturday
  expect_equal(sum(weeks(together)$penalty), 20)
  expect_equal(sum(weeks(apart)$penalty), 40)

  for (rota in list(together, apart)) {
    checked <- check_rota(rota, inputs) |>
      dplyr::filter(hard_soft == "soft") |>
      dplyr::summarise(penalty = sum(penalty), .by = rule_id) |>
      dplyr::arrange(rule_id)
    modelled <- model_penalties(rota, inputs)
    expect_equal(modelled$rule, checked$rule_id)
    expect_equal(modelled$penalty, checked$penalty)
  }
})

test_that("the doctors summary gives each doctor's weekend frequency, 1 in N", {
  inputs <- consultant_inputs(weeks = 4)
  # Four whole weekends in post; C01 works two (one by a Friday night), C02 none
  rota <- rota_of("C01", c("2027-02-05", "2027-02-20"), c("NIGHT", "2ND"))
  d <- summarise_doctors(rota, inputs)
  expect_equal(d$weekends[d$doctor_id == "C01"], 2)
  expect_equal(d$weekend_frequency[d$doctor_id == "C01"], 2)
  expect_true(is.na(d$weekend_frequency[d$doctor_id == "C02"]))
  expect_equal(match("weekend_frequency", names(d)), match("weekends", names(d)) + 1)
})

test_that("a no_day request rules out day shifts and 24-hour shifts, but not nights", {
  inputs <- consultant_inputs() |> with_rule("REQUESTS_FIRM", "hard")
  inputs$requests <- tibble::tibble(doctor_id = c("C01", "C02"), date = as.Date("2027-02-03"),
                                    request = "no_day", weight = 50, firm = c(TRUE, FALSE))
  model <- build_rota_model(inputs)
  expect_false(has_var(model, "C01", "2027-02-03", "1ST"))
  expect_false(has_var(model, "C01", "2027-02-03", "2ND"))
  expect_true(has_var(model, "C01", "2027-02-03", "NIGHT"))

  v <- hits(rota_of(c("C01", "C02"), "2027-02-03", c("NIGHT", "24H")), inputs)
  expect_equal(v$rule_id[v$rule_id %in% c("REQUESTS", "REQUESTS_FIRM")], "REQUESTS") # C02's 24H
  expect_equal(v$penalty[v$rule_id == "REQUESTS"], 50)
  v <- hits(rota_of("C01", "2027-02-03", "2ND"), inputs)
  expect_true("REQUESTS_FIRM" %in% v$rule_id)

  rota <- rota_of("C02", "2027-02-03", "24H")
  checked <- check_rota(rota, inputs) |>
    dplyr::filter(hard_soft == "soft") |>
    dplyr::summarise(penalty = sum(penalty), .by = rule_id) |>
    dplyr::arrange(rule_id)
  modelled <- model_penalties(rota, inputs)
  expect_equal(modelled$rule, checked$rule_id)
  expect_equal(modelled$penalty, checked$penalty)
})

test_that("the doctors summary gives each doctor's on-call frequency, 1 day in N", {
  inputs <- consultant_inputs(weeks = 4)
  # 28 days in post; C01 is on call on 4 days (a 24-hour shift is one day)
  rota <- rota_of("C01", as.Date("2027-02-01") + c(0, 2, 9, 16), c("1ST", "24H", "2ND", "NIGHT"))
  d <- summarise_doctors(rota, inputs)
  expect_equal(d$oncall_frequency[d$doctor_id == "C01"], 7)
  expect_true(is.na(d$oncall_frequency[d$doctor_id == "C03"]))
  expect_equal(match("oncall_frequency", names(d)), match("on_calls", names(d)) + 1)
})
