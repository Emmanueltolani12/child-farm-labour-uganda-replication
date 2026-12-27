# ==============================================================================
# 01_wages_and_productivity.R
# What is a day of a child's work worth relative to a day of a man's work?
#   (a) Wages: what farmers pay for hired men, women and children
#         log(pay)     = log(men + phi_w * women + phi_c * children) + effects
#   (b) Harvest: what a day of work adds to the harvest
#         log(harvest) = gamma * log(men + phi_w * women + phi_c * children)
#                        + beta * log(area) + effects
#   Output: relative_value, wage_levels, day_wages
# ==============================================================================

source("code/00_settings.R")
source("code/00_model.R")

homes <- read_homes()

# ------------------------------------------------------------------------------
# 1. Wages of hired workers
# ------------------------------------------------------------------------------

# Twice as many days cost twice as much: gamma is 1, and phi_c compares the pay for one
# day. One row of the table below lets the pay rise less than in proportion to the days.
hired     <- read_hired(homes)
all_rates <- read_hired(homes, trim = 0)
local     <- hired[!is.na(place)]
one_group <- local[(men == days) | (children == days)]
BY_VILLAGE <- c("time", "place")

wage_specs <- list(
  "region"              = list(hired, c("time", "region")),
  "village"             = list(local, BY_VILLAGE),
  "village, crop"       = list(local, c("crop_time", "place")),
  "village and season"  = list(local, "place_time"),
  "household"           = list(hired, "hh_time"),
  "cash crops"          = list(local[type == "cash"], BY_VILLAGE),
  "food crops"          = list(local[type == "food"], BY_VILLAGE),
  "2010 to 2013"        = list(local[round <= 2013], BY_VILLAGE),
  "2015 to 2019"        = list(local[round >= 2015], BY_VILLAGE),
  "only men or only children" = list(one_group, BY_VILLAGE),
  "all records"         = list(all_rates[!is.na(place)], BY_VILLAGE))

wages <- rbindlist(lapply(names(wage_specs), function(s) {
  x <- wage_specs[[s]]
  cbind(source = "wages", spec = s, fit_relative_value(x[[1]], x[[2]], gamma = 1))
}))
wages <- rbind(wages, cbind(source = "wages", spec = "elasticity estimated",
                            fit_relative_value(local, BY_VILLAGE)))

# ------------------------------------------------------------------------------
# 2. Contribution to the harvest
# ------------------------------------------------------------------------------

plots   <- read_plots(homes)[value > 0 & !is.na(acres)]
local   <- plots[!is.na(place)]
VILLAGE <- c("crop_time", "place_time")
HOUSE   <- c("crop_time", "hh_time")
INPUTS  <- c("log_acres", "organic", "mineral", "pesticide", "improved_seed")
LAND    <- c(INPUTS, "good_soil", "steep", "erosion")
no_hire <- plots[hired_men + hired_women + hired_children == 0]
early   <- plots[round != 2019 & !is.na(good_soil + steep + erosion)]

harvest_specs <- list(
  "region"           = list(plots, c("crop_time", "region")),
  "village"          = list(local, VILLAGE),
  "household"        = list(plots, HOUSE),
  "inputs"           = list(plots, HOUSE, INPUTS),
  "2013 and 2015"    = list(early, HOUSE),
  "land quality"     = list(early, HOUSE, LAND),
  "cash crops"       = list(local[type == "cash"], VILLAGE),
  "food crops"       = list(local[type == "food"], VILLAGE),
  "no hired workers" = list(no_hire, HOUSE),
  "one crop only"    = list(local[crop_count == 1], VILLAGE))

harvests <- rbindlist(lapply(names(harvest_specs), function(s) {
  x <- harvest_specs[[s]]
  cbind(source = "harvest", spec = s,
        fit_relative_value(x[[1]], x[[2]], if (length(x) > 2) x[[3]] else "log_acres"))
}))

# Older and younger children of the family, hired children left out.
by_age <- fit_relative_value(plots[hired_children == 0], HOUSE, "log_acres",
                             groups = c(phi_w = "women", phi_older = "child_older",
                                        phi_younger = "child_younger"))
harvests <- rbind(harvests, cbind(source = "harvest", spec = "by age", by_age))

result <- rbind(wages, harvests)
result[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se)]
save_result("relative_value", result)
print(dcast(result[, .(source, spec, parameter, n, with_children,
                       text = sprintf("%.2f (%.2f)", b, se))],
            source + spec + n + with_children ~ parameter, value.var = "text"))

# ------------------------------------------------------------------------------
# 3. Pay for one day of a man's work, by region and round
# ------------------------------------------------------------------------------

pay <- result[source == "wages" & spec == "village", setNames(b, parameter)]
save_result("day_wages", man_wages(hired, pay)) |> print()
save_result("wage_levels", hired[, .(
  records = .N, with_children = sum(children > 0),
  child_days = sum(children) / sum(days),
  only_men = median(rate[men == days]), only_women = median(rate[women == days]),
  only_children = median(rate[children == days]), n_only_children = sum(children == days)),
  keyby = round]) |> print()
