# ==============================================================================
# 05_panel_children.R
# National panel survey 2010/11 to 2019/20: the same children over time.
#   (a) Do children do more farm work in school holidays than in term?
#   (b) Do children who work in a term week move more slowly through school?
#   Output: panel_calendar, panel_calendar_means, panel_progress, panel_followed,
#           panel_siblings
# ==============================================================================

source("code/00_settings.R")

persons <- fread(file.path(CLEAN, "panel_persons.csv"))
persons[, `:=`(date = as.IDate(date), age_sex = paste(age, female))]
rural <- persons[rural == 1 & !is.na(farm)]

# ------------------------------------------------------------------------------
# 1. Term and holiday weeks: children aged 10 to 17 and adults aged 25 to 55
# ------------------------------------------------------------------------------

weeks <- rural[period %in% c("term", "holiday") &
                 (age %between% c(10, 17) | age %between% c(25, 55))]
weeks[, `:=`(child = as.integer(age <= 17), holiday = as.integer(period == "holiday"))]

save_result("panel_calendar_means", weeks[, .(
  farm  = mean(farm),
  hours = mean(farm_hours, na.rm = TRUE),
  n     = .N), keyby = .(child, period)]) |> print()

calendar <- list()
add <- function(spec, y, right, data) {
  m <- feols(as.formula(paste(y, "~", right)), data, cluster = ~village, notes = FALSE)
  calendar[[length(calendar) + 1]] <<- cbind(spec = spec, y = y, coefs(m, "holiday"))
}

for (y in c("farm", "farm_hours")) {
  # Children against adults of the same household and week.
  add("child minus adult", y, "child:holiday | hh + age_sex + child^round", weeks)

  # The same person seen in a term week in one round and in a holiday week in another.
  add("same child", y, "holiday | person + round + age", weeks[child == 1])
  add("same adult", y, "holiday | person + round + age", weeks[child == 0])
  add("same person, child minus adult", y,
      "holiday + child:holiday | person + child^round + age_sex", weeks)

  # Children in school against siblings who are not in school.
  add("in school minus out of school", y,
      "attend:holiday + attend | hh + age_sex", weeks[child == 1])

  # Households that grow cash crops against other households.
  add("cash crop growers", y,
      paste("child:holiday + child:holiday:cash_grower + child:cash_grower |",
            "hh + age_sex + child^round"), weeks)
}

# Each round on its own.
for (r in sort(unique(weeks$round))) {
  add(paste("round", r), "farm", "child:holiday | hh + age_sex", weeks[round == r])
}
calendar <- rbindlist(calendar)
save_result("panel_calendar", calendar)
print(calendar[, .(spec, y, term, b = round(b, 3), se = round(se, 3), p = round(p, 4), n)],
      nrows = 60)

# ------------------------------------------------------------------------------
# 2. School progress until the next round
# ------------------------------------------------------------------------------

# "gain" is the number of school years completed between two rounds.
setorder(persons, person, round)
persons[, `:=`(next_years  = shift(school_years, -1),
               next_attend = shift(attend, -1),
               next_date   = shift(date, -1),
               next_age    = shift(age, -1)), by = person]
persons[, `:=`(gain = next_years - school_years,
               gap  = as.numeric(next_date - date) / 365.25,
               work_10h = farm_hours / 10)]

pupils <- persons[rural == 1 & age %between% c(6, 17) & attend == 1 &
                    !is.na(farm) & !is.na(school_years) & round < 2019]

# Are working children followed less often? A yes would bias the comparison.
pupils[, followed := as.integer(!is.na(gain) & !is.na(gap))]
followed <- rbindlist(lapply(c("term", "holiday"), function(p) {
  m <- feols(followed ~ farm + school_years | age_sex + round + place,
             pupils[period == p], cluster = ~village, notes = FALSE)
  cbind(period = p, share = pupils[period == p, mean(followed)], coefs(m, "^farm$"))
}))
save_result("panel_followed", followed) |> print()

# A gain below -1 or above 6 years points to an error in one of the two rounds.
moved <- pupils[followed == 1 & gain %between% c(-1, 6)]
cat("Pupils with a next round:", pupils[followed == 1, .N],
    " left out because of an impossible gain:", pupils[followed == 1, .N] - nrow(moved), "\n")

progress <- list()
add <- function(spec, y, work, effect, data) {
  right <- if (effect == "village") "| age_sex + round + place" else "| age_sex + hh"
  m <- feols(as.formula(paste(y, "~", work, "+ school_years + gap", right)), data,
             cluster = ~village, notes = FALSE)
  used <- data[obs(m)]
  progress[[length(progress) + 1]] <<-
    cbind(spec = spec, y = y, effect = effect, coefs(m, paste0("^", work, "$")),
          mean = mean(used[[y]]), mean_work = mean(used[[work]]), mean_gap = mean(used$gap))
}

for (y in c("gain", "next_attend")) {
  for (work in c("farm", "work_10h")) {
    for (effect in c("village", "siblings")) {
      add("term week", y, work, effect, moved[period == "term"])
      add("holiday week", y, work, effect, moved[period == "holiday"])
      add("term week, age 10 and above", y, work, effect, moved[period == "term" & age >= 10])
    }
  }
}

# Is the difference between term and holiday weeks itself significant?
both <- moved[period %in% c("term", "holiday")][, term := as.integer(period == "term")]
for (y in c("gain", "next_attend")) {
  for (work in c("farm", "work_10h")) {
    m <- feols(as.formula(sprintf(
      "%s ~ %s + %s:term + school_years + gap | age_sex + round^term + place", y, work, work)),
      both, cluster = ~village, notes = FALSE)
    progress[[length(progress) + 1]] <-
      cbind(spec = "term minus holiday", y = y, effect = "village", coefs(m, ":term$"),
            mean = NA, mean_work = NA, mean_gap = NA)
  }
}
progress <- rbindlist(progress)
save_result("panel_progress", progress)
print(progress[, .(spec, y, effect, term, b = round(b, 3), se = round(se, 3), p = round(p, 4),
                   n, mean = round(mean, 2), work = round(mean_work, 2))], nrows = 60)

# ------------------------------------------------------------------------------
# 3. School years and attendance: children who work and their siblings
# ------------------------------------------------------------------------------

children <- rural[age %between% c(6, 17)]
siblings <- list()
for (y in c("school_years", "attend")) {
  for (weeks_used in c("all weeks", "term weeks")) {
    d <- if (weeks_used == "all weeks") children else children[period == "term"]
    m <- feols(as.formula(paste(y, "~ farm | hh + age_sex")), d, cluster = ~village,
               notes = FALSE)
    siblings[[length(siblings) + 1]] <-
      cbind(spec = weeks_used, y = y, coefs(m), mean = mean(d[[y]], na.rm = TRUE))
  }
}

# Later schooling: children aged 8 to 15 in 2010-2011, seen again in 2018-2019.
early <- persons[round %in% 2010:2011 & age %between% c(8, 15) & rural == 1 &
                   !is.na(farm) & !is.na(school_years)][, .SD[1], by = person]
late  <- persons[round %in% 2018:2019 & !is.na(school_years)][, .SD[.N], by = person]
early <- merge(early, late[, .(person, late_years = school_years, late_age = age)], by = "person")
cat("Children of 2010-2011 seen again in 2018-2019:", nrow(early),
    " mean age then:", round(mean(early$late_age), 1), "\n")
m <- feols(late_years ~ farm + school_years | age_sex + round + place, early,
           cluster = ~village, notes = FALSE)
siblings[[length(siblings) + 1]] <-
  cbind(spec = "eight years later, village", y = "late_years", coefs(m, "^farm$"),
        mean = mean(early$late_years))
m <- feols(late_years ~ farm + school_years | age_sex + hh, early,
           cluster = ~village, notes = FALSE)
siblings[[length(siblings) + 1]] <-
  cbind(spec = "eight years later, siblings", y = "late_years", coefs(m, "^farm$"),
        mean = mean(early$late_years))
save_result("panel_siblings", rbindlist(siblings)) |> print()

# ------------------------------------------------------------------------------
# 5. Days of work over the whole year, on cash crops and on food crops
# ------------------------------------------------------------------------------

# The farm questionnaire counts the days of each child on each plot in two seasons.
year_days <- fread(file.path(CLEAN, "family_days.csv"))[
  round %in% c(2013, 2015, 2019) & age %between% c(5, 17),
  .(days_100 = sum(days, na.rm = TRUE) / 100,
    cash_100 = sum(days[type %in% "cash"], na.rm = TRUE) / 100), by = .(hh, person)]
add_days <- function(d) {
  d <- merge(d[round %in% c(2013, 2015, 2019) & farm_household == 1], year_days,
             by = c("hh", "person"), all.x = TRUE)
  for (v in c("days_100", "cash_100")) d[is.na(get(v)), (v) := 0]
  d[, `:=`(days_100 = cap_at(days_100), cash_100 = cap_at(cash_100, 0.995))]
  d[, food_100 := pmax(0, days_100 - cash_100)][]
}

# (a) School progress of pupils until the next round.
following <- add_days(persons[rural == 1 & age %between% c(6, 17) & attend == 1 &
                                !is.na(gain) & gain %between% c(-1, 6) & !is.na(gap)])
# (b) School years and attendance of all children against their siblings.
everyone <- add_days(persons[rural == 1 & age %between% c(6, 17)])

days <- list()
add <- function(spec, y, right, data) {
  m <- feols(as.formula(paste(y, "~", right)), data, cluster = ~village, notes = FALSE)
  days[[length(days) + 1]] <<- cbind(spec = spec, y = y, coefs(m, "_100"),
                                     mean = mean(data[[y]], na.rm = TRUE),
                                     mean_days = 100 * mean(data$days_100),
                                     mean_gap = mean(data$gap))
}
for (x in c("days_100", "cash_100 + food_100")) {
  for (y in c("gain", "next_attend")) {
    add("progress, village", y,
        paste(x, "+ school_years + gap | age_sex + round + place"), following)
    add("progress, siblings", y, paste(x, "+ school_years + gap | age_sex + hh"), following)
  }
  for (y in c("school_years", "attend")) {
    add("level, village", y, paste(x, "| age_sex + round^place"), everyone)
    add("level, siblings", y, paste(x, "| age_sex + hh"), everyone)
  }
}
days <- rbindlist(days)
save_result("panel_year_days", days)
print(days[, .(spec, y, term, b = round(b, 3), se = round(se, 3), p = round(p, 4), n,
               mean = round(mean, 2), mean_days = round(mean_days, 1))])
