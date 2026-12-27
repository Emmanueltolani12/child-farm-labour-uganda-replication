# ==============================================================================
# 04_school_calendar.R
# National survey 2019/20: farm work of children and adults during school terms,
# holidays and the school closure of 2020. Also: farm work and schooling among
# siblings, and the return to a school year.
#   Output: calendar, calendar_means, calendar_months, calendar_balance,
#           unhs_school, returns, school_cost
# ==============================================================================

source("code/00_settings.R")

persons <- fread(file.path(CLEAN, "unhs_persons.csv"))
persons[, date := as.IDate(date)]

# ------------------------------------------------------------------------------
# 1. Sample: rural children aged 6 to 17 and adults aged 25 to 55
# ------------------------------------------------------------------------------

rural <- persons[relation %in% 1:9 & !is.na(farm) & urban == 0 & period != "mixed"]
rural[, group := fcase(age %between% c(6, 17), "child",
                       age %between% c(25, 55), "adult")]
rural <- rural[!is.na(group)]
rural[, `:=`(child   = as.integer(group == "child"),
             closure = as.integer(period == "closure"),
             holiday = as.integer(period == "holiday"),
             age_sex = paste(age, female),
             in_school = as.integer(attend == 1))]
kids   <- rural[child == 1]
adults <- rural[child == 0]

save_result("calendar_means", rural[, .(farm = mean(farm), n = .N), keyby = .(group, period)])
save_result("calendar_months", rural[, .(
  farm  = mean(farm),
  se    = sqrt(var(tapply(farm, ea, mean)) / uniqueN(ea)),
  n     = .N,
  areas = uniqueN(ea)), keyby = .(group, year, month)])

# ------------------------------------------------------------------------------
# 2. Regressions
# ------------------------------------------------------------------------------

results <- list()
add <- function(spec, formula, data, weights = NULL) {
  m <- feols(formula, data, weights = weights, cluster = ~ea, notes = FALSE)
  results[[length(results) + 1]] <<- cbind(spec = spec, coefs(m, "closure|holiday|planned"))
}

# Children and adults separately, then children against adults of the same household.
add("children", farm ~ closure + holiday | age_sex + district, kids)
add("adults", farm ~ closure + holiday | age_sex + district, adults)
MAIN <- farm ~ child:closure + child:holiday | hh + age_sex
add("child minus adult", MAIN, rural)

# The same calendar months in 2019 (term) and 2020 (closure).
add("same months", farm ~ child:closure | hh + age_sex + child^month,
    rural[month %in% c(9, 11)])

# Children in school against siblings out of school, age 10 and above.
add("in school minus out of school",
    farm ~ closure:in_school + holiday:in_school + in_school | hh + age_sex, kids[age >= 10])

# Other samples and specifications.
add("district by child", farm ~ child:closure + child:holiday | ea + age_sex + child^district,
    rural)
add("before 15 October", MAIN, rural[date < as.IDate("2020-10-15")])
add("survey weights", MAIN, rural, ~weight)
add("age 6 to 9", MAIN, rural[child == 0 | age %between% c(6, 9)])
add("age 10 to 13", MAIN, rural[child == 0 | age %between% c(10, 13)])
add("age 14 to 17", MAIN, rural[child == 0 | age %between% c(14, 17)])
add("boys", MAIN, rural[child == 0 | female == 0])
add("girls", MAIN, rural[child == 0 | female == 1])
for (r in 1:4) add(c("Central", "Eastern", "Northern", "Western")[r], MAIN, rural[region == r])

# Inside the closure: weeks planned as holiday (22 August to 13 September 2020)
# against weeks planned as term. Both had no lessons.
closed <- rural[closure == 1 & date < as.IDate("2020-10-15")]
closed[, planned := as.integer(date >= as.IDate("2020-08-29") &
                               date <= as.IDate("2020-09-13"))]
add("planned holiday", farm ~ child:planned | hh + age_sex, closed)

results <- rbindlist(results)
save_result("calendar", results)
print(results[, .(spec, term, b = round(b, 3), se = round(se, 3), p = round(p, 4), n)],
      nrows = 60)

# ------------------------------------------------------------------------------
# 3. Are households interviewed before and during the closure alike?
# ------------------------------------------------------------------------------

heads <- unique(persons[urban == 0 & period != "mixed" & relation == 1], by = "hh")
heads[, `:=`(closure = as.integer(period == "closure"),
             log_consumption = log(consumption))]
balance <- rbindlist(lapply(
  c("age", "female", "school_years", "hsize", "log_consumption"),
  function(v) {
    m <- feols(as.formula(paste(v, "~ closure | district")), heads, cluster = ~ea,
               notes = FALSE)
    cbind(variable = v, before = mean(heads[closure == 0][[v]], na.rm = TRUE), coefs(m))
  }))
save_result("calendar_balance", balance)

# ------------------------------------------------------------------------------
# 4. Farm work and schooling among siblings, before the closure
# ------------------------------------------------------------------------------

siblings <- persons[age %between% c(6, 17) & relation %in% c(3, 4, 5, 8) & !is.na(farm) &
                      date < as.IDate("2020-03-20")]
setorder(siblings, hh, -age)
siblings[, birth_order := seq_len(.N), by = hh]
siblings[, own_child := as.integer(relation %in% c(3, 5))]

groups <- list(
  "all"                  = siblings,
  "rural"                = siblings[urban == 0],
  "rural, term weeks"    = siblings[urban == 0 & period == "term"],
  "age 10 and above"     = siblings[age >= 10])
school <- rbindlist(lapply(names(groups), function(g) {
  rbindlist(lapply(c("attend", "school_years"), function(y) {
    m <- feols(as.formula(paste(y, "~ farm + own_child + birth_order | age^female + hh")),
               groups[[g]], cluster = ~ea, notes = FALSE)
    cbind(sample = g, y = y, coefs(m, "^farm$"))
  }))
}))
save_result("unhs_school", school)
print(school)

# ------------------------------------------------------------------------------
# 5. Return to a school year and the cost of schooling
# ------------------------------------------------------------------------------

workers <- persons[age %between% c(18, 60) & !is.na(wage_hour) & !is.na(school_years)]
limits  <- workers[, quantile(wage_hour, c(0.01, 0.99))]
workers[, log_wage := log(pmin(pmax(wage_hour, limits[1]), limits[2]))]
workers[, experience := pmax(0, age - school_years - 6)]

groups <- list(
  "all"                  = workers,
  "rural"                = workers[urban == 0],
  "rural, not farming for wages" = workers[urban == 0 & !(farm %in% 1)])
returns <- rbindlist(lapply(names(groups), function(g) {
  m <- feols(log_wage ~ school_years + experience + I(experience^2) + female | district + urban,
             groups[[g]], cluster = ~ea, notes = FALSE)
  cbind(sample = g, coefs(m, "^school_years$"), wage = median(groups[[g]]$wage_hour))
}))
save_result("returns", returns)
print(returns)

pupils <- persons[age %between% c(6, 17) & attend == 1 & school_cost > 0 & urban == 0]
save_result("school_cost", pupils[, .(median = median(school_cost), n = .N)]) |> print()
