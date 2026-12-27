# ==============================================================================
# 02_value_by_crop.R
# How much do children work on each crop, and what is the work worth?
#   Output: child_work_age, child_definition, crop_mix, crop_table, cost_total,
#           cost_rounds, cost_households, cost_profile
#           data/clean/household_costs.csv     one row per farm household and round
# ==============================================================================

source("code/00_settings.R")
source("code/00_model.R")

homes   <- read_homes()
workers <- fread(file.path(CLEAN, "family_days.csv"))
persons <- fread(file.path(CLEAN, "panel_persons.csv"))
wages   <- read_result("day_wages")
value   <- read_result("relative_value")
PAY           <- value[source == "wages" & spec == "village", setNames(b, parameter)]
HARVEST_VALUE <- value[source == "harvest" & spec == "household", setNames(b, parameter)]

# ------------------------------------------------------------------------------
# 1. Plots with days of work (2013/14, 2015/16 and 2019/20)
# ------------------------------------------------------------------------------

plots <- value_plots(read_plots(homes)[!is.na(w)], wages, PAY, HARVEST_VALUE)

# ------------------------------------------------------------------------------
# 2. Days of children by age and by crop
# ------------------------------------------------------------------------------

children <- persons[age %between% c(5, 17) & farm_household == 1 & !is.na(weight) &
                      round %in% c(2013, 2015, 2019)]
per_child <- workers[round %in% c(2013, 2015, 2019),
                     .(plot_days = sum(days, na.rm = TRUE), worked = 1L), by = .(hh, person)]
children <- merge(children, per_child, by = c("hh", "person"), all.x = TRUE)
children[is.na(worked), `:=`(worked = 0L, plot_days = 0)]
children[, age_group := cut(age, c(4, 6, 8, 10, 12, 14, 17),
                            labels = c("5-6", "7-8", "9-10", "11-12", "13-14", "15-17"))]
describe <- function(d) {
  m <- feols(worked ~ 1, d, weights = ~weight, cluster = ~village, notes = FALSE)
  d[, .(children  = .N,
        worked    = weighted.mean(worked, weight),
        se        = se(m)[[1]],
        days      = weighted.mean(plot_days[worked == 1], weight[worked == 1]),
        last_week = weighted.mean(farm, weight, na.rm = TRUE))]
}
by_age <- function(d, who) {
  rbindlist(lapply(levels(d$age_group), function(g) {
    cbind(who = who, age_group = g, describe(d[age_group == g]))
  }))
}
work_age <- rbind(by_age(children, "all"), by_age(children[female == 0], "boys"),
                  by_age(children[female == 1], "girls"),
                  cbind(who = "all", age_group = "all", describe(children)),
                  cbind(who = "boys", age_group = "all", describe(children[female == 0])),
                  cbind(who = "girls", age_group = "all", describe(children[female == 1])))
save_result("child_work_age", work_age)
print(work_age[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

# International definition of child labour, applied to farm work alone: any work below age
# 12, at least 14 hours a week at ages 12 to 14 and at least 43 hours at ages 15 to 17.
hours <- children[age >= 10 & !is.na(farm_hours)]
hours[, meets := farm_hours >= fcase(age < 12, 1, age < 15, 14, default = 43)]
save_result("child_definition", rbind(
  children[worked == 1, .(measure = "workers below age 12", share = weighted.mean(age < 12, weight),
                          children = .N)],
  children[worked == 1, .(measure = "days of children below age 12",
                          share = sum(weight * plot_days * (age < 12)) / sum(weight * plot_days),
                          children = .N)],
  hours[, .(measure = "ages 10-17, farm work in the last 7 days",
            share = weighted.mean(farm_hours > 0, weight), children = .N)],
  hours[, .(measure = "ages 10-17, meets the definition in the last 7 days",
            share = weighted.mean(meets, weight), children = .N)],
  hours[worked == 1, .(measure = "ages 10-17, workers on plots who meet the definition",
                       share = weighted.mean(meets, weight), children = .N)])) |> print()

# Children who work on cash crops: do they also work on food crops in the same year?
crop_mix <- workers[round %in% c(2013, 2015, 2019) & age %between% c(5, 17) & days > 0,
                    .(coffee = any(crop %in% "Coffee"), cash = any(type %in% "cash"),
                      food = any(type %in% "food")), by = .(hh, person)]
save_result("crop_mix", crop_mix[, .(
  cash_children   = sum(cash),   cash_and_food   = mean(food[cash]),
  coffee_children = sum(coffee), coffee_and_food = mean(food[coffee]))]) |> print()

shares <- function(d) {
  d[, .(records      = .N,
        child_share  = sum(w * child_days) / sum(w * family_days),
        women_share  = sum(w * days_women) / sum(w * family_days),
        with_child   = weighted.mean(child_days > 0, w),
        of_all_child = sum(w * child_days),
        hired_share  = sum(w * (hired_men + hired_women + hired_children)) /
          sum(w * (family_days + hired_men + hired_women + hired_children)),
        harvest      = sum(w * harvest),
        cost_child   = sum(w * cost_child) / sum(w * harvest),
        cost_adult   = sum(w * cost_adult) / sum(w * harvest),
        lost_harvest = sum(w * lost_harvest) / sum(w * harvest))]
}
crop_table <- rbind(plots[, cbind(level = "crop", shares(.SD)), by = .(type, crop)],
                    plots[, cbind(level = "type", crop = type, shares(.SD)), by = type],
                    cbind(type = "all", crop = "all", level = "all", shares(plots)),
                    use.names = TRUE)
all_plots <- crop_table[level == "all"]
crop_table[, `:=`(of_all_child = of_all_child / all_plots$of_all_child,
                  harvest = harvest / all_plots$harvest)]

# Share of the harvest of each crop that is sold.
sold <- merge(fread(file.path(CLEAN, "plot_crops.csv"))[round %in% c(2013, 2015, 2019) & value > 0],
              homes[weight > 0, .(hh, weight)], by = "hh")
part <- function(d, group) {
  d[, .(sold = weighted.mean(sold_share, weight * value, na.rm = TRUE)), by = group]
}
sold <- rbind(part(sold, "crop"), setnames(part(sold, "type"), "type", "crop"))
crop_table <- merge(crop_table, sold, by = "crop", all.x = TRUE, sort = FALSE)
save_result("crop_table", crop_table)
print(crop_table[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

# ------------------------------------------------------------------------------
# 3. Value of the work for each household
# ------------------------------------------------------------------------------

# Script 09 adds the intervals.
costs <- household_costs(plots)
total <- cost_totals(costs)
save_result("cost_total", data.table(measure = names(total), est = total)) |> print()
save_result("cost_rounds", costs[, as.list(cost_totals(.SD)), keyby = round]) |> print()
fwrite(costs, file.path(CLEAN, "household_costs.csv"))

# Households whose children work: the cost differs widely between them.
users <- costs[child_days > 0 & harvest > 0]
users[, `:=`(share = cost_child / harvest, share_adult = cost_adult / harvest,
             last_day = HARVEST_VALUE[["gamma"]] * harvest / labour)]
all_weight <- sum(costs$w)
save_result("cost_households", users[, .(
  households = .N,
  of_all     = sum(w) / all_weight,
  p25 = w_quantile(share, w, 0.25), p50 = w_quantile(share, w, 0.50),
  p75 = w_quantile(share, w, 0.75), p90 = w_quantile(share, w, 0.90),
  p50_adult = w_quantile(share_adult, w, 0.50), p75_adult = w_quantile(share_adult, w, 0.75),
  last_day_ratio = w_quantile(last_day / wage, w, 0.50),       # man's day against the wage
  last_day_below = weighted.mean(last_day < wage, w))]) |> print()

# The quarter of households with the highest cost compared with all others.
top <- users[, w_quantile(share, w, 0.75)]
save_result("cost_profile", users[, .(
  harvest_days = w_quantile(harvest / wage, w, 0.50),          # harvest in daily wages of a man
  child_days   = w_quantile(child_days, w, 0.50),
  no_cash      = weighted.mean(cash_harvest == 0, w),
  cash_share   = sum(w * cash_harvest) / sum(w * harvest)), keyby = .(highest = share >= top)]) |>
  print()
