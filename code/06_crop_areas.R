# ==============================================================================
# 06_crop_areas.R
# Villages of the Demographic and Health Surveys (DHS) joined to maps.
#   (a) Does the crop map show where crops grow? Check against the panel survey.
#   (b) Is schooling lower where more households grow cash crops?
#   (c) Hours of work in term and holiday weeks, DHS 2000-01
#   Output: crop_map_check, crop_areas, crop_areas_means, dhs_calendar,
#           dhs_calendar_means
# ==============================================================================

source("code/00_settings.R")

panel    <- fread(file.path(CLEAN, "panel_persons.csv"))
children <- fread(file.path(CLEAN, "dhs_children.csv"))
children[, `:=`(age_sex = paste(age, female),
                travel = log1p(travel_time_city_min),
                people = log(pop_km2))]
rural <- children[urban == 0]

# ------------------------------------------------------------------------------
# 1. Crop map against the crops of the panel survey
# ------------------------------------------------------------------------------

# Both sources on the grid of 0.1 degrees: share of households that grow the crop
# (panel survey) and share of the crop in the value of all crops (MapSPAM).
growing <- fread(file.path(SPATIAL, "crop_growing.csv"))
map     <- fread(file.path(SPATIAL, "crop_map.csv"))
MAJOR   <- CROPS[type != "other", unique(crop)]
near    <- mean_around(growing, map, c(MAJOR, "all_crops"), 25)
check   <- rbindlist(lapply(MAJOR, function(v) {
  x <- growing[[v]]
  y <- near[[v]] / near$all_crops
  data.table(crop = v, cells = sum(!is.na(y)), growers = mean(x), map = mean(y, na.rm = TRUE),
             correlation = cor(x, y, use = "complete.obs"),
             rank_correlation = cor(x, y, use = "complete.obs", method = "spearman"))
}))
save_result("crop_map_check", check) |> print()

# ------------------------------------------------------------------------------
# 2. Schooling and cash crops around DHS villages
# ------------------------------------------------------------------------------

ENVIRONMENT <- paste("travel + people + elevation_m + slope_deg + soil_ph +",
                     "soil_organic_carbon_g_kg + rain_mean")
HOUSEHOLD   <- "head_age + head_female + head_school + adults + children"
ALL         <- c(ENVIRONMENT, HOUSEHOLD)

pupils <- rural[age >= 6 & !is.na(cash_share)]
save_result("crop_areas_means", pupils[, .(
  children = .N,
  villages = uniqueN(village),
  attend   = mean(attend, na.rm = TRUE),
  years    = mean(school_years, na.rm = TRUE)),
  keyby = .(growers = cut(cash_share, c(-1, 0.25, 0.5, 1),
                          labels = c("under 25%", "25 to 50%", "over 50%")))]) |>
  print()

areas <- list()
add <- function(spec, y, exposure, controls, data, effect = "survey^region") {
  m <- feols(as.formula(paste(y, "~", paste(c(exposure, controls), collapse = " + "),
                              "| age_sex +", effect)),
             data, cluster = ~village, notes = FALSE)
  areas[[length(areas) + 1]] <<-
    cbind(spec = spec, y = y, coefs(m, "_share$"),
          mean = mean(data[[y]], na.rm = TRUE), villages = uniqueN(data$village))
}
for (y in c("attend", "school_years")) {
  add("no controls", y, "cash_share", NULL, pupils)
  add("environment", y, "cash_share", ENVIRONMENT, pupils)
  add("environment and household", y, "cash_share", ALL, pupils)
  add("coffee and other cash crops", y, c("coffee_share", "other_cash_share"), ALL, pupils)
  add("age 6 to 9", y, "cash_share", ALL, pupils[age <= 9])
  add("age 10 to 17", y, "cash_share", ALL, pupils[age >= 10])
  add("without the north", y, "cash_share", ALL,
      pupils[!grepl("north", region, ignore.case = TRUE)])
  for (s in sort(unique(pupils$survey))) {
    add(s, y, "cash_share", ALL, pupils[survey == s], "region")
  }
}
work <- rural[survey == "UG_2000-01_DHS" & !is.na(cash_share)]
add("hours, 2000-01", "family_hours", "cash_share", ALL, work, "region")
add("hours, 2000-01", "chore_hours", "cash_share", ALL, work, "region")

# Panel survey: growers of cash crops against other farm households of the same place.
growers <- panel[rural == 1 & farm_household == 1 & age %between% c(6, 17)]
growers[, age_sex := paste(age, female)]
for (y in c("attend", "school_years", "farm", "farm_hours")) {
  m <- feols(as.formula(paste(y, "~ cash_grower | age_sex + round + place")), growers,
             cluster = ~village, notes = FALSE)
  areas[[length(areas) + 1]] <-
    cbind(spec = "panel survey, growers", y = y, coefs(m),
          mean = mean(growers[[y]], na.rm = TRUE), villages = uniqueN(growers$village))
}
areas <- rbindlist(areas)
save_result("crop_areas", areas)
print(areas[, .(spec, y, term, b = round(b, 3), se = round(se, 3), p = round(p, 4), n,
                mean = round(mean, 2), villages)], nrows = 80)

# ------------------------------------------------------------------------------
# 3. Hours of work in term and holiday weeks, DHS 2000-01
# ------------------------------------------------------------------------------

weeks <- rural[survey == "UG_2000-01_DHS" & period %in% c("term", "holiday")]
weeks[, holiday := as.integer(period == "holiday")]

save_result("dhs_calendar_means", weeks[age >= 10, .(
  family_hours = mean(family_hours, na.rm = TRUE),
  chore_hours  = mean(chore_hours, na.rm = TRUE),
  children = .N, villages = uniqueN(village)), keyby = period]) |> print()

calendar <- list()
for (y in c("family_hours", "chore_hours")) {
  for (a in c(5, 10)) {
    m <- feols(as.formula(paste(y, "~ holiday | age_sex + region")), weeks[age >= a],
               cluster = ~village, notes = FALSE)
    calendar[[length(calendar) + 1]] <-
      cbind(spec = sprintf("age %d to 17", a), y = y, coefs(m),
            mean_term = weeks[age >= a & holiday == 0, mean(get(y), na.rm = TRUE)])
  }
  m <- feols(as.formula(paste(y, "~ holiday:attend + attend | age_sex + hh_id")),
             weeks[age >= 10], cluster = ~village, notes = FALSE)
  calendar[[length(calendar) + 1]] <-
    cbind(spec = "in school minus out of school", y = y, coefs(m, "holiday"), mean_term = NA)
}
save_result("dhs_calendar", rbindlist(calendar)) |> print()
