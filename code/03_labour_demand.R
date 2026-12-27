# ==============================================================================
# 03_labour_demand.R
# Do children replace hired workers? Household regressions of farm labour on the
# number of children, within villages and within the same household over time.
#   Output: labour_demand, labour_means
# ==============================================================================

source("code/00_settings.R")

homes <- fread(file.path(CLEAN, "panel_households.csv"))
plots <- fread(file.path(CLEAN, "plots.csv"))[round %in% c(2013, 2015, 2019) & has_days == TRUE]

# ------------------------------------------------------------------------------
# 1. Labour, land and harvest of each household and year
# ------------------------------------------------------------------------------

farms <- plots[, .(
  child_days = sum(days_child_5_11 + days_child_12_17),
  adult_days = sum(days_men + days_women),
  hired_days = sum(hired_men + hired_women + hired_children),
  harvest    = sum(value),
  acres      = sum(acres, na.rm = TRUE)), by = hh]
farms <- merge(farms, homes, by = "hh")[acres > 0]

farms[, `:=`(all_days  = child_days + adult_days + hired_days,
             any_hired = as.integer(hired_days > 0),
             kids      = kids_5_11 + kids_12_17,
             log_acres = log(acres),
             travel    = log1p(travel_time_city_min),
             people    = log(pop_km2),
             village_round = paste(place, round),
             region_round  = paste(region, round))]
farms[, log_days := log(all_days)]
farms[, hired_days := cap_at(hired_days)]

farms[, times_seen := .N, by = household]
save_result("labour_means", farms[, .(
  records = .N, households = uniqueN(household), seen_again = sum(times_seen > 1),
  hires = mean(any_hired),
  child_days = mean(child_days), adult_days = mean(adult_days), hired_days = mean(hired_days),
  kids = mean(kids), acres = mean(acres), acres_median = median(acres))]) |> print()

# ------------------------------------------------------------------------------
# 2. Regressions
# ------------------------------------------------------------------------------

FAMILY <- "men + women + old + kids_0_4 + head_age + head_female + head_school"
MAPS   <- paste("travel + people + elevation_m + slope_deg + soil_ph +",
                "soil_organic_carbon_g_kg + rain_mean")

# Days and values contain zeros and are estimated by Poisson regression.
outcomes <- data.table(
  y       = c("log_days", "adult_days", "child_days", "any_hired", "hired_days", "harvest"),
  poisson = c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE))

# Same village and year; same household in different years; region with maps.
effects <- c(village = "village_round", household = "household + region_round",
             region = "region_round")

demand <- list()
for (e in names(effects)) {
  for (children in c("kids", "kids_5_11 + kids_12_17")) {
    for (i in seq_len(nrow(outcomes))) {
      right   <- c("log_acres", children, FAMILY, if (e == "region") MAPS)
      formula <- as.formula(paste(outcomes$y[i], "~", paste(right, collapse = " + "),
                                  "|", effects[[e]]))
      fit <- if (outcomes$poisson[i]) fepois else feols
      d   <- if (e == "village") farms[!is.na(place)] else farms
      m   <- fit(formula, d, cluster = ~village, notes = FALSE)
      joint <- wald(m, "^(kids|kids_5_11|kids_12_17|kids_0_4|men|women|old)$", print = FALSE)$p
      demand[[length(demand) + 1]] <-
        cbind(effect = e, y = outcomes$y[i], coefs(m, "^(kids|kids_5_11|kids_12_17|men|travel)$"),
              p_family = joint)
    }
  }
}
demand <- rbindlist(demand)
save_result("labour_demand", demand)
print(demand[, .(effect, y, term, b = round(b, 3), se = round(se, 3), p = round(p, 3), n,
                 joint = signif(p_family, 2))], nrows = 200)
