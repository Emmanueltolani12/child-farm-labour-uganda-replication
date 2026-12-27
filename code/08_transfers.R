# ==============================================================================
# 08_transfers.R
# How much farm income does a household lose if its children stop working on the farm,
# and which payment makes up for most of these losses?
#   (a) Loss per household: the harvest that is lost, and the cost of a replacement
#   (b) Payment rules compared at the same total cost
#   (c) Fixed amounts for each child
#   (d) Subsidy on the wage of hired workers
#   (e) Other assumptions about the value of the work
#   (f) Part of the work that falls in school weeks
#   Output: transfer_need, transfer_choice, transfer_spread, transfer_groups,
#           transfer_rules, transfer_curve, transfer_amounts, transfer_national,
#           transfer_fit, transfer_sensitivity, wage_subsidy, term_share
#           data/clean/transfer_households.csv     one row per farm household and round
# ==============================================================================

source("code/00_settings.R")
source("code/00_model.R")

SCHOOL_WEEKS <- 38                                       # three terms of 12 to 13 weeks

value         <- read_result("relative_value")
PAY           <- value[source == "wages" & spec == "village", setNames(b, parameter)]
HARVEST_VALUE <- value[source == "harvest" & spec == "household", setNames(b, parameter)]
wages         <- read_result("day_wages")
DAY           <- usd_per_day(wages)                      # USD for one daily wage of a man

# ------------------------------------------------------------------------------
# 1. Farm households
# ------------------------------------------------------------------------------

homes <- fread(file.path(CLEAN, "panel_households.csv"))
farms <- merge(fread(file.path(CLEAN, "household_costs.csv")),
               homes[, .(hh, weight, kids_5_11, kids_12_17, consumption, adult_equiv, rural,
                         cash_grower)],
               by = "hh")
stopifnot(!anyDuplicated(farms$hh))
farms <- merge(farms, wages[, .(national_wage = median(day_wage)), by = round], by = "round")
farms[, `:=`(year_consumption = 12 * consumption / national_wage,
             per_adult = consumption / adult_equiv / national_wage,
             kids  = kids_5_11 + kids_12_17,
             older = cut(kids_12_17, c(-1, 0, 1, 2, Inf), labels = c("0", "1", "2", "3 or more")),
             crops = fifelse(cash_grower == 1, "with cash crops", "food crops only"))]

# Five groups of equal weight by consumption per adult, in each round.
farms[!is.na(per_adult), fifth := {
  o <- order(per_adult)
  position <- numeric(.N)
  position[o] <- cumsum(w[o]) / sum(w)
  pmin(5L, 1L + as.integer(floor(position * 5 - 1e-9)))
}, by = round]
fwrite(farms, file.path(CLEAN, "transfer_households.csv"))
users <- farms[child_days > 0]
AMOUNTS <- c(lost = "lost_harvest", hire = "cost_child", best = "best_loss")

# ------------------------------------------------------------------------------
# 2. Loss per household and year
# ------------------------------------------------------------------------------

need <- rbindlist(lapply(names(AMOUNTS), function(a) {
  x <- users[, .(loss = get(AMOUNTS[[a]]), w, harvest, year_consumption)]
  x[, .(amount = a, households = .N,
        mean = weighted.mean(loss, w) * DAY,
        p25  = w_quantile(loss, w, 0.25) * DAY, p50 = w_quantile(loss, w, 0.50) * DAY,
        p75  = w_quantile(loss, w, 0.75) * DAY, p90 = w_quantile(loss, w, 0.90) * DAY,
        of_harvest     = sum(w * loss) / sum(w * harvest),
        of_consumption = sum((w * loss)[!is.na(year_consumption)]) /
          sum((w * year_consumption)[!is.na(year_consumption)]))]
}))
save_result("transfer_need", need) |> print()

# What a household does if it may hire men for the work that children leave.
phi_c <- HARVEST_VALUE[["phi_c"]]
save_result("transfer_choice", users[, .(
  farm_households = nrow(farms), households = .N, no_consumption = sum(is.na(consumption)),
  no_cash_crop = weighted.mean(cash_grower == 0, w),
  no_cash_sale = weighted.mean(cash_sales == 0, w),
  no_sale      = weighted.mean(all_sales == 0, w),
  hire_cheaper = weighted.mean(cost_child < lost_harvest, w),
  would_hire   = weighted.mean(replaced > 0, w),
  replaced     = sum(w * replaced) / sum(w * phi_c * child_days),
  saved        = 1 - sum(w * best_loss) / sum(w * lost_harvest))]) |> print()

save_result("transfer_spread", rbindlist(lapply(seq(0.05, 0.9, 0.01), function(p) {
  data.table(position = p, lost = users[, w_quantile(lost_harvest, w, p)] * DAY,
             hire = users[, w_quantile(cost_child, w, p)] * DAY)
})))

# By consumption, number of older children and crops.
by_group <- function(name) {
  x <- farms[!is.na(get(name))]
  x[, `:=`(level = as.character(get(name)), works = child_days > 0,
           known = child_days > 0 & !is.na(consumption))]
  x <- x[, .(with_child = weighted.mean(works, w),
             child_days = sum(w * child_days) / sum(w * works),
             lost = sum(w * lost_harvest) / sum(w * works) * DAY,
             hire = sum(w * cost_child) / sum(w * works) * DAY,
             best = sum(w * best_loss) / sum(w * works) * DAY,
             of_consumption_lost = sum((w * lost_harvest)[known]) /
               sum((w * year_consumption)[known]),
             of_consumption_hire = sum((w * cost_child)[known]) /
               sum((w * year_consumption)[known]),
             households = sum(works)), keyby = level]
  cbind(group = name, x)
}
save_result("transfer_groups", rbindlist(lapply(c("fifth", "older", "crops"), by_group))) |> print()

# How much of the difference between households do the number and age of children explain?
fit <- function(y) {
  summary(lm(users[[y]] ~ factor(pmin(users$kids_12_17, 4)) + factor(pmin(users$kids_5_11, 4)),
             weights = users$w))$r.squared
}
save_result("transfer_fit", data.table(lost = fit("lost_harvest"), hire = fit("cost_child"))) |>
  print()

# ------------------------------------------------------------------------------
# 3. Payment rules at the same total cost
# ------------------------------------------------------------------------------

# The total cost equals the sum of all losses. The amount per unit follows from it.
RULES       <- payment_rules(farms)
ALL_HARVEST <- farms[, sum(w * harvest)]
ratio       <- age_ratio(farms)

rules <- rbindlist(lapply(names(AMOUNTS), function(a) {
  loss   <- farms[[AMOUNTS[[a]]]]
  budget <- sum(farms$w * loss)
  rbindlist(lapply(names(RULES), function(r) {
    unit <- budget / sum(farms$w * RULES[[r]])
    data.table(need = a, of_harvest = budget / ALL_HARVEST, rule = r, unit = unit,
               unit_usd = unit * DAY,
               unit_younger_usd = if (r %like% "age") unit * DAY * ratio else NA_real_,
               t(judge(unit * RULES[[r]], loss, farms$w, farms$child_days)))
  }))
}))
save_result("transfer_rules", rules)
print(rules[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

# Total cost from 0 to 10% of the harvest.
curve <- rbindlist(lapply(names(RULES), function(r) rbindlist(lapply(seq(0, 0.10, 0.0025),
  function(s) {
    pay <- pay_rule(RULES[[r]], s * ALL_HARVEST, farms$w)
    data.table(rule = r, budget = s,
               t(judge(pay, farms$lost_harvest, farms$w, farms$child_days)))
  }))))
save_result("transfer_curve", curve)

# A price that is 10% higher for cash crops.
pay <- 0.10 * farms$cash_sales
save_result("transfer_price10", data.table(
  of_harvest = sum(farms$w * pay) / ALL_HARVEST,
  lost = t(judge(pay, farms$lost_harvest, farms$w, farms$child_days)),
  hire = t(judge(pay, farms$cost_child, farms$w, farms$child_days)))) |> print()

# ------------------------------------------------------------------------------
# 4. Fixed amounts for each child, and the cost for the country in 2019/20
# ------------------------------------------------------------------------------

last <- farms[round == 2019]
save_result("transfer_amounts", rbindlist(lapply(c(5, 10, 20, 30, 40, 60), function(usd) {
  pay  <- usd / DAY * farms$kids
  lost <- judge(pay, farms$lost_harvest, farms$w, farms$child_days)
  hire <- judge(pay, farms$cost_child, farms$w, farms$child_days)
  data.table(usd = usd, of_harvest = farms[, sum(w * pay)] / ALL_HARVEST,
             lost_covered = lost[["covered"]], lost_met = lost[["met"]],
             hire_covered = hire[["covered"]], hire_met = hire[["met"]],
             cost_million      = usd * last[, sum(weight * kids)] / 1e6,
             cost_poor_million = usd * last[fifth <= 2, sum(weight * kids)] / 1e6)
}))) |> print()

save_result("transfer_national", last[, .(
  farm_households = sum(weight), with_child = sum(weight * (child_days > 0)),
  children = sum(weight * kids),
  lost_million = sum(weight * lost_harvest) * DAY / 1e6,
  hire_million = sum(weight * cost_child) * DAY / 1e6,
  best_million = sum(weight * best_loss) * DAY / 1e6,
  harvest_million = sum(weight * harvest) * DAY / 1e6)]) |> print()

# ------------------------------------------------------------------------------
# 5. Subsidy on the wage of hired workers
# ------------------------------------------------------------------------------

# If children stop, a household hires men as long as the wage that it still pays is not
# higher than what the last day adds to the harvest. The subsidy is also paid for all
# workers whom farms hire today. The wage itself is taken as given.
plots <- read_plots(read_homes())[!is.na(w)]
subsidy <- rbindlist(lapply(c(0, 0.25, 0.5, 0.75, 0.9), function(s) {
  x <- value_plots(plots, wages, PAY, HARVEST_VALUE, subsidy = s)
  h <- household_costs(x)[child_days > 0]
  x[, .(subsidy    = s,
        households = h[, weighted.mean(replaced > 0, w)],
        replaced   = sum(w * replaced) / sum(w * phi_c * child_days),
        new_cost   = s * sum(w * wage * replaced) / ALL_HARVEST,
        old_cost   = s * sum(w * wage * hired_equal) / ALL_HARVEST)]
}))
save_result("wage_subsidy", subsidy) |> print()

# ------------------------------------------------------------------------------
# 6. Other assumptions about the value of the work
# ------------------------------------------------------------------------------

# Each row changes the relative pay, the value of a child's day in the harvest or the
# elasticity, and repeats the losses and two payment rules at the cost of the losses.
from_harvest <- function(s) value[source == "harvest" & spec == s, setNames(b, parameter)]
range_of <- function(src, s, par) value[source == src & spec == s & parameter == par, c(lo, hi)]
change   <- function(base, par, to) { base[[par]] <- to; base }
pay_range   <- range_of("wages", "village", "phi_c")
phi_range   <- range_of("harvest", "household", "phi_c")
gamma_range <- range_of("harvest", "household", "gamma")
SCENARIOS <- list(
  "main"             = list(PAY, HARVEST_VALUE),
  "pay, low"         = list(change(PAY, "phi_c", pay_range[1]), HARVEST_VALUE),
  "pay, high"        = list(change(PAY, "phi_c", pay_range[2]), HARVEST_VALUE),
  "half a day"       = list(change(PAY, "phi_c", PAY[["phi_c"]] / 2), HARVEST_VALUE),
  "child, low"       = list(PAY, change(HARVEST_VALUE, "phi_c", phi_range[1])),
  "child, high"      = list(PAY, change(HARVEST_VALUE, "phi_c", phi_range[2])),
  "gamma, low"       = list(PAY, change(HARVEST_VALUE, "gamma", gamma_range[1])),
  "gamma, high"      = list(PAY, change(HARVEST_VALUE, "gamma", gamma_range[2])),
  "village"          = list(PAY, from_harvest("village")),
  "inputs"           = list(PAY, from_harvest("inputs")),
  "land quality"     = list(PAY, from_harvest("land quality")),
  "no hired workers" = list(PAY, from_harvest("no hired workers")))
sensitivity <- rbindlist(lapply(names(SCENARIOS), function(s) {
  x <- value_plots(plots, wages, SCENARIOS[[s]][[1]], SCENARIOS[[s]][[2]])
  h <- merge(household_costs(x), farms[, .(hh, kids, kids_5_11, kids_12_17, fifth)], by = "hh")
  basis  <- payment_rules(h)
  budget <- h[, sum(w * lost_harvest)]
  result <- lapply(c(price = "Higher price for cash crops", age = "Amount by age of the child"),
                   function(r) judge(pay_rule(basis[[r]], budget, h$w), h$lost_harvest, h$w,
                                     h$child_days))
  totals <- cost_totals(h)
  data.table(scenario = s, pay = SCENARIOS[[s]][[1]][["phi_c"]],
             phi_c = SCENARIOS[[s]][[2]][["phi_c"]], gamma = SCENARIOS[[s]][[2]][["gamma"]],
             lost = totals[["need_lost"]] * DAY, hire = totals[["need_hire"]] * DAY,
             price_covered = result$price[["covered"]], age_covered = result$age[["covered"]],
             price_met = result$price[["met"]], age_met = result$age[["met"]])
}))
save_result("transfer_sensitivity", sensitivity)
print(sensitivity[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

# ------------------------------------------------------------------------------
# 7. Part of the work that falls in school weeks
# ------------------------------------------------------------------------------

# Average weekly hours of rural children in farm households, with zeros, in term weeks
# and in holiday weeks. The same questions were asked from age 10 in all but one round.
children <- fread(file.path(CLEAN, "panel_persons.csv"))[
  rural == 1 & farm_household == 1 & age %between% c(10, 17) & round != 2018 &
    period %in% c("term", "holiday") & !is.na(farm_hours) & weight > 0]
hours <- children[, .(hours = weighted.mean(farm_hours, weight), n = .N), keyby = period]
in_term    <- SCHOOL_WEEKS * hours["term", hours]
in_holiday <- (52 - SCHOOL_WEEKS) * hours["holiday", hours]
save_result("term_share", data.table(hours_term = hours["term", hours],
  hours_holiday = hours["holiday", hours], n_term = hours["term", n],
  n_holiday = hours["holiday", n], share = in_term / (in_term + in_holiday))) |> print()
