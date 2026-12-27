# ==============================================================================
# 10_tables.R
# Turns the results into the tables of the paper (LaTeX) and writes every number
# quoted in the text to output/tables/numbers.tex.
# ==============================================================================

source("code/00_settings.R")

TEX <- file.path(TABLES, "tex")
dir.create(TEX, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Helper functions
# ------------------------------------------------------------------------------

# Number with a fixed number of decimals and a proper minus sign.
num <- function(x, digits = 2) {
  text <- formatC(abs(x), format = "f", digits = digits, big.mark = "{,}")
  sign <- ifelse(x < 0 & round(x, digits) != 0, "$-$", "")
  ifelse(is.na(x), "", paste0(sign, text))
}
percent <- function(x, digits = 0) num(100 * x, digits)
stars <- function(p) {
  mark <- fcase(is.na(p), "", p < 0.01, "***", p < 0.05, "**", p < 0.10, "*", default = "")
  ifelse(mark == "", "", sprintf("\\textsuperscript{%s}", mark))
}
interval <- function(lo, hi, digits = 2) sprintf("[%s, %s]", num(lo, digits), num(hi, digits))

# Estimate with stars, and its standard error in parentheses. "x" is one row of a
# table of results; an empty table gives an empty cell.
estimate <- function(x, digits = 3) {
  if (nrow(x) == 0) return("")
  stopifnot(nrow(x) == 1)
  paste0(num(x$b, digits), stars(x$p))
}
std_error <- function(x, digits = 3) {
  if (nrow(x) == 0) return("")
  paste0("(", num(x$se, digits), ")")
}

# Two table rows: estimates of several regressions and their standard errors.
two_rows <- function(label, cells, digits = 3) {
  digits <- rep_len(digits, length(cells))
  list(c(label, mapply(estimate, cells, digits)),
       c("", mapply(std_error, cells, digits)))
}

# Writes one table. "rows" is a list: a vector with all cells of a row, a single
# text for a panel heading, or RULE for a horizontal line.
RULE <- "RULE"
SIGNIFICANCE <- "*~$p<0.10$, **~$p<0.05$, ***~$p<0.01$."

write_table <- function(name, caption, align, head, rows, note, size = "\\small",
                        columns = nchar(align)) {
  body <- character()
  for (i in seq_along(rows)) {
    row <- rows[[i]]
    nxt <- if (i < length(rows)) rows[[i + 1]] else RULE
    if (identical(row, RULE)) {
      body <- c(body, "\\midrule")
      next
    }
    line <- if (length(row) == 1) {
      sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", columns, row)
    } else {
      paste0(paste(row, collapse = " & "), " \\\\")
    }
    body <- c(body, line)
    # A light rule separates rows, except between an estimate and its error.
    error_follows <- length(row) > 1 && length(nxt) > 1 && row[1] != "" && nxt[1] == ""
    if (!identical(nxt, RULE) && !error_follows) body <- c(body, "\\rowsep")
  }
  writeLines(c(
    "\\begin{table}", "\\centering",
    sprintf("\\caption{%s}\\label{tab:%s}", caption, name), size,
    sprintf("\\begin{tabular}{%s}", align), "\\toprule", head, "\\midrule", body,
    "\\bottomrule", "\\end{tabular}",
    sprintf("\\par\\vspace{3pt}\\parbox{\\linewidth}{\\footnotesize \\textit{Notes:} %s}", note),
    "\\end{table}"), file.path(TEX, paste0("tab_", name, ".tex")), useBytes = TRUE)
}

# Numbers quoted in the text.
NUMBERS <- list()
number <- function(key, value) NUMBERS[[key]] <<- trimws(value)

# ------------------------------------------------------------------------------
# 2. Data sources and description of the farm households
# ------------------------------------------------------------------------------

persons <- fread(file.path(CLEAN, "unhs_persons.csv"))
panel   <- fread(file.path(CLEAN, "panel_persons.csv"))
homes   <- fread(file.path(CLEAN, "panel_households.csv"))
plots   <- fread(file.path(CLEAN, "plots.csv"))
dhs     <- fread(file.path(CLEAN, "dhs_children.csv"))

count <- function(x) num(x, 0)
YEARS_WITH_DAYS <- c(2013, 2015, 2019)
panel_children  <- panel[age %between% c(6, 17) & rural == 1 & !is.na(farm)]
dhs_children    <- dhs[age %between% c(6, 17) & urban == 0 & !is.na(cash_share)]
unhs_children   <- persons[age %between% c(6, 17) & urban == 0 & !is.na(farm)]

LEFT <- function(cm) sprintf(">{\\raggedright\\arraybackslash}p{%.1fcm}", cm)
write_table("sources", "Data used in the paper",
  paste0(LEFT(4.6), LEFT(2.2), "r", LEFT(6.6)),
  "Survey & Years & Children & Used for \\\\",
  list(
    c("National Panel Survey", "2010--2020", count(uniqueN(panel_children$person)),
      paste("Days of work and harvest on every plot, wages of hired workers,",
              "the same children over time")),
    c("National Household Survey", "2019/20", count(nrow(unhs_children)),
      "Farm work in term, in holidays and while schools were closed"),
    c("Demographic and Health Surveys", "2000--2016", count(nrow(dhs_children)),
      "Schooling in villages with many and few cash crops; hours of work in 2000--01"),
    c("Maps", "", "", "Crops, travel time, terrain, soil, rain, population")),
  "Rural children aged 6--17.", "\\footnotesize", columns = 4)

# Farm households in the years with days of work.
farms <- plots[round %in% YEARS_WITH_DAYS & has_days == TRUE, .(
  child_days = sum(days_child_5_11 + days_child_12_17), women_days = sum(days_women),
  men_days = sum(days_men), hired_days = sum(hired_men + hired_women + hired_children),
  acres = sum(acres, na.rm = TRUE) / uniqueN(season), crops = uniqueN(crop),
  harvest = sum(value)), by = hh]
farms <- merge(farms, homes, by = "hh")
farms[, `:=`(size = kids_0_4 + kids_5_11 + kids_12_17 + men + women + old,
             kids = kids_5_11 + kids_12_17)]
pupils <- merge(panel[age %between% c(5, 17) & farm_household == 1 & round %in% YEARS_WITH_DAYS],
                farms[, .(hh)], by = "hh")

mean_median <- function(x, digits = 2) {
  c(num(mean(x, na.rm = TRUE), digits), num(median(x, na.rm = TRUE), digits))
}
share <- function(x) c(num(mean(x, na.rm = TRUE)), "")
write_table("sample", "Farm households and their children", "lrr", "& Mean & Median \\\\",
  list(
    sprintf("Farm households ($n=%s$)", count(nrow(farms))),
    c("Household members", mean_median(farms$size, 1)),
    c("Children aged 5--17", mean_median(farms$kids, 1)),
    c("Area planted per season (acres)", mean_median(farms$acres, 1)),
    c("Number of crops in a year", mean_median(farms$crops, 1)),
    c("Grows a cash crop (share)", share(farms$cash_grower)),
    c("Days of farm work in a year: children", mean_median(farms$child_days, 0)),
    c("\\quad women", mean_median(farms$women_days, 0)),
    c("\\quad men", mean_median(farms$men_days, 0)),
    c("\\quad hired workers", mean_median(cap_at(farms$hired_days), 0)),
    c("Children work on the farm (share)", share(farms$child_days > 0)),
    c("Hires workers (share)", share(farms$hired_days > 0)),
    c("Travel time to a city (minutes)", mean_median(farms$travel_time_city_min, 0)),
    RULE,
    sprintf("Children aged 5--17 in these households ($n=%s$)", count(nrow(pupils))),
    c("Age", mean_median(pupils$age, 1)),
    c("Girl (share)", share(pupils$female)),
    c("Completed school years", mean_median(pupils$school_years, 1)),
    c("In school (share)", share(pupils$attend)),
    c("Farm work, last 7 days, age 10 and above (share)", share(pupils[age >= 10, farm]))),
  "National Panel Survey 2013/14, 2015/16 and 2019/20, without survey weights. Days cover two seasons.",
  "\\footnotesize")

number("n_farms", count(nrow(farms)))
number("n_farm_families", count(uniqueN(farms$household)))
number("n_plots", count(plots[round %in% YEARS_WITH_DAYS & has_days == TRUE, .N]))
number("n_panel_children", count(uniqueN(panel_children$person)))
number("n_unhs", count(nrow(unhs_children)))
number("n_dhs_children", count(nrow(dhs_children)))
number("n_dhs_villages", count(uniqueN(dhs_children$village)))
number("kids_mean", num(mean(farms$kids), 1))
number("acres_median", num(median(farms$acres), 1))
number("cash_growers", percent(mean(farms$cash_grower)))
number("hires", percent(mean(farms$hired_days > 0)))
number("no_weight", count(farms[is.na(weight) | weight <= 0, .N]))
weights <- fread(file.path(CLEAN, "transfer_households.csv"))[, .(hh, w)]
number("zero_days", percent(merge(plots[has_days == TRUE], weights, by = "hh")[
  , sum(w * (days_child_5_11 + days_child_12_17) * (value == 0)) /
    sum(w * (days_child_5_11 + days_child_12_17))]))
check <- fread(file.path(CLEAN, "harvest_check.csv"))
number("check_low", num(min(check$correlation)))
number("check_high", num(max(check$correlation)))
number("check_ratio_low", percent(min(check$ratio)))
number("check_ratio_high", percent(max(check$ratio)))

# ------------------------------------------------------------------------------
# 3. Work of children by age and by crop
# ------------------------------------------------------------------------------

ages <- read_result("child_work_age")[who == "all"]
number("work_year", percent(ages[age_group == "all", worked]))
number("work_small", percent(ages[age_group == "5-6", worked]))
number("work_teens", percent(ages[age_group == "15-17", worked]))
number("work_days", count(ages[age_group == "all", days]))
number("n_children_days", count(ages[age_group == "all", children]))

crops <- read_result("crop_table")
crop_row <- function(x, label = x$crop) {
  c(label, percent(x$child_share), percent(x$of_all_child, if (x$level == "crop") 1 else 0),
    percent(x$harvest, if (x$level == "crop") 1 else 0), if (is.na(x$sold)) "" else percent(x$sold),
    percent(x$cost_child, 1), percent(x$cost_adult, 1), percent(x$lost_harvest, 1))
}
crop_rows <- function(t) {
  x <- crops[level == "crop" & type == t][order(-of_all_child)]
  lapply(seq_len(nrow(x)), function(i) crop_row(x[i]))
}
write_table("crops", "Farm work of children and its value, by crop", "lrrrrrrr",
  c(paste("& \\multicolumn{2}{c}{Days of children} & \\multicolumn{2}{c}{Harvest}",
          "& \\multicolumn{3}{c}{Value of children's work} \\\\"),
    "& & & & & \\multicolumn{3}{c}{(\\% of harvest value)} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-8}",
    "& \\% of family & \\% of all & \\% of all & \\% sold & At the pay & At the pay & Harvest \\\\",
    "& days on & days of & crop & & of a & of a & lost \\\\",
    "& crop & children & value & & child & man & \\\\",
    "& (1) & (2) & (3) & (4) & (5) & (6) & (7) \\\\"),
  c(list("A. Cash crops"), crop_rows("cash"),
    list(crop_row(crops[level == "type" & crop == "cash"], "All cash crops"), RULE,
         "B. Food crops"),
    crop_rows("food"),
    list(crop_row(crops[level == "type" & crop == "food"], "All food crops"), RULE,
         crop_row(crops[level == "type" & crop == "other"], "Vegetables, fruit, other"),
         crop_row(crops[level == "all"], "All crops"))),
  paste("National Panel Survey 2013/14, 2015/16 and 2019/20, survey weights. Plots count for their",
        "main crop. Columns (5) and (6) value a day of a child at the pay of a hired child or",
        "man; column (7) is the harvest lost if children stop working and nobody replaces them."),
  "\\scriptsize")
mix <- read_result("crop_mix")
number("cash_and_food", percent(mix$cash_and_food))
number("coffee_and_food", percent(mix$coffee_and_food))
get_crop <- function(k) crops[crop == k]
number("cash_share_days", percent(get_crop("cash")$of_all_child))
number("food_share_days", percent(get_crop("food")$of_all_child))
number("cash_child_share", percent(get_crop("cash")$child_share))
number("food_child_share", percent(get_crop("food")$child_share))
number("coffee_child_share", percent(get_crop("Coffee")$child_share))
number("coffee_days", num(100 * get_crop("Coffee")$of_all_child, 1))
number("coffee_cost", percent(get_crop("Coffee")$cost_child, 1))
number("potato_cost", percent(get_crop("Sweet potatoes")$cost_child))
number("cassava_cost", percent(get_crop("Cassava")$cost_child))
number("staples_days", percent(sum(crops[crop %in% c("Maize", "Beans and peas", "Banana", "Cassava",
                                                      "Sweet potatoes"), of_all_child])))
number("sold_low", percent(crops[level == "crop" & type == "cash", min(sold)]))
number("sold_high", percent(crops[level == "crop" & type == "cash", max(sold)]))
number("sold_food", percent(get_crop("food")$sold))
number("cash_harvest", percent(get_crop("cash")$harvest))
number("hired_cash", percent(get_crop("cash")$hired_share))
number("hired_food", percent(get_crop("food")$hired_share))

# ------------------------------------------------------------------------------
# 4. A day of a child's work relative to a day of a man's work
# ------------------------------------------------------------------------------

value <- read_result("relative_value")
get_v <- function(src, s, par) value[source == src & spec == s & parameter == par]
definition <- read_result("child_definition")
defined <- function(m) definition[measure == m, share]
number("below12", percent(defined("workers below age 12")))
number("below12_days", percent(defined("days of children below age 12")))
number("definition", percent(defined("ages 10-17, meets the definition in the last 7 days")))
number("definition_farm", percent(defined("ages 10-17, farm work in the last 7 days")))
value_rows <- function(label, par, sources, specs, digits = 2) {
  cells <- Map(function(a, b) get_v(a, b, par), sources, specs)
  list(c(label, vapply(cells, function(x) if (nrow(x)) num(x$b, digits) else "", "")),
       c("", vapply(cells, function(x) if (nrow(x)) interval(x$lo, x$hi, digits) else "", "")))
}
SRC  <- c("wages", "wages", "harvest", "harvest", "harvest", "harvest")
SPEC <- c("village", "household", "village", "household", "inputs", "land quality")
cells <- function(f) mapply(function(a, b) f(get_v(a, b, "phi_c")), SRC, SPEC)
all_days <- value_rows("Days of all workers ($\\gamma$)", "gamma", SRC, SPEC)
all_days[[1]][2:3] <- "1"
all_days[[2]][2:3] <- "(set)"
write_table("value", "Value of a day of work relative to a day of a man's work", "lcccccc",
  c(paste("& \\multicolumn{2}{c}{Pay of hired workers}",
          "& \\multicolumn{4}{c}{Contribution to the harvest} \\\\"),
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-7}", "& (1) & (2) & (3) & (4) & (5) & (6) \\\\"),
  c(value_rows("Child ($\\phi_c$)", "phi_c", SRC, SPEC),
    value_rows("Woman ($\\phi_w$)", "phi_w", SRC, SPEC),
    all_days,
    value_rows("Area", "log_acres", SRC, SPEC),
    list(RULE,
         c("Comparison within", "Village", "Household", "Village", "Household", "Household",
           "Household"),
         c("Crop-by-season effects", "No", "No", "Yes", "Yes", "Yes", "Yes"),
         c("Seed, fertiliser, pesticides", "No", "No", "No", "No", "Yes", "Yes"),
         c("Soil, slope, erosion", "No", "No", "No", "No", "No", "Yes"),
         c("Records with children", cells(function(x) count(x$with_children))),
         c("Observations", cells(function(x) count(x$n))))),
  paste("Estimates of \\eqnref{eq:pay} in columns (1) and (2) and of",
        "\\eqnref{eq:harvest} in columns (3) to (6). The amounts in the paper use columns (1) and",
        "(4). Column (6) covers 2013/14 and 2015/16, the rounds with questions on the soil. In",
        "brackets, 95\\% confidence intervals, clustered by village."), "\\footnotesize")

OTHER <- list(
  "Pay of hired workers" = list("wages", c(
    "region" = "Same region", "village, crop" = "Same village and crop",
    "village and season" = "Same village and season", "cash crops" = "Cash crops",
    "food crops" = "Food crops", "2010 to 2013" = "2010/11 to 2013/14",
    "2015 to 2019" = "2015/16 to 2019/20",
    "only men or only children" = "Only men or only children hired",
    "all records" = "Highest and lowest 1\\% of the pay included",
    "elasticity estimated" = "Pay need not rise in proportion to days")),
  "Contribution to the harvest" = list("harvest", c(
    "region" = "Same region", "cash crops" = "Cash crops", "food crops" = "Food crops",
    "no hired workers" = "No hired workers, same household",
    "one crop only" = "Plots with one crop",
    "2013 and 2015" = "2013/14 and 2015/16, same household",
    "by age, older" = "Children aged 12--17, same household",
    "by age, younger" = "Children aged 5--11, same household")))
# The equation with two age groups gives two rows.
for (g in c("older", "younger")) {
  x <- copy(value[spec == "by age"])[, spec := paste("by age,", g)]
  value <- rbind(value, x[parameter == paste0("phi_", g), parameter := "phi_c"])
}
value_alt <- unlist(lapply(names(OTHER), function(h) {
  src <- OTHER[[h]][[1]]
  c(if (h != names(OTHER)[1]) list(RULE), list(h),
    lapply(names(OTHER[[h]][[2]]), function(s) {
      child <- get_v(src, s, "phi_c")
      woman <- get_v(src, s, "phi_w")
      all   <- get_v(src, s, "gamma")
      c(OTHER[[h]][[2]][[s]], num(child$b), interval(child$lo, child$hi),
        if (nrow(woman)) c(num(woman$b), interval(woman$lo, woman$hi)) else c("", ""),
        if (nrow(all)) num(all$b) else "1", count(child$n))
    }))
}), recursive = FALSE)
write_table("value_alt", "Relative value of a day of work, other samples", "lrrrrrr",
  paste("& \\multicolumn{2}{c}{Child ($\\phi_c$)} & \\multicolumn{2}{c}{Woman ($\\phi_w$)}",
        "& $\\gamma$ & Observations \\\\"),
  value_alt,
  paste("As \\tabref{tab:value}; comparison within villages if not stated otherwise. In brackets,",
        "95\\% confidence intervals, clustered by village. For hired workers, $\\gamma$ is set to 1",
        "in all rows but one."), "\\footnotesize")

levels_ <- read_result("wage_levels")
day_wages <- read_result("day_wages")
ROUND_NAMES <- c("2010" = "2010/11", "2011" = "2011/12", "2013" = "2013/14",
                 "2015" = "2015/16", "2018" = "2018/19", "2019" = "2019/20")
write_table("wages", "Pay of hired workers for one day (UGX)", "lrrrrrrrr",
  c(paste("& \\multicolumn{4}{c}{One man-day, by region}",
          "& \\multicolumn{3}{c}{Median, only this group hired} & Records \\\\"),
    "\\cmidrule(lr){2-5}\\cmidrule(lr){6-8}",
    "& Central & Eastern & Northern & Western & Men & Women & Children & \\\\"),
  lapply(names(ROUND_NAMES), function(r) {
    x <- levels_[round == r]
    by_region <- vapply(1:4, function(k) count(day_wages[round == r & region == k, day_wage]), "")
    c(ROUND_NAMES[[r]], by_region,
      count(x$only_men), count(x$only_women), count(x$only_children), count(x$records))
  }),
  paste("National Panel Survey. One man-day is the pay divided by the number of days, with days",
        "of women and children weighted by column (1) of \\tabref{tab:value}. In 2018/19 only",
        "the first season."),
  "\\footnotesize")

for (s in c("village", "household")) {
  k <- substr(s, 1, 3)
  for (src in c("wages", "harvest")) {
    x <- get_v(src, s, "phi_c")
    key <- paste0(if (src == "wages") "pay_" else "crop_", if (s == "village") "vil" else "hh")
    number(key, percent(x$b)); number(paste0(key, "_lo"), percent(x$lo))
    number(paste0(key, "_hi"), percent(x$hi))
  }
}
wage_alt <- value[source == "wages" & parameter == "phi_c" &
                  !spec %in% c("village", "household"), b]
number("pay_min", percent(min(wage_alt))); number("pay_max", percent(max(wage_alt)))
number("gamma_harvest", num(get_v("harvest", "household", "gamma")$b))
number("double_harvest", count(100 * (2^get_v("harvest", "household", "gamma")$b - 1)))
number("crop_alone", percent(get_v("harvest", "no hired workers", "phi_c")$b))
number("crop_inputs", percent(get_v("harvest", "inputs", "phi_c")$b))
number("crop_land", percent(get_v("harvest", "land quality", "phi_c")$b))
number("crop_early", percent(get_v("harvest", "2013 and 2015", "phi_c")$b))
number("crop_older", percent(get_v("harvest", "by age", "phi_older")$b))
number("crop_younger", percent(get_v("harvest", "by age", "phi_younger")$b))
number("gamma_land", num(get_v("harvest", "land quality", "gamma")$b))
number("woman_crop", percent(get_v("harvest", "household", "phi_w")$b))
number("n_hired", count(get_v("wages", "village", "phi_c")$n))
number("n_hired_child", count(get_v("wages", "village", "phi_c")$with_children))
number("woman_pay", percent(get_v("wages", "village", "phi_w")$b))
levels_19 <- levels_[round == 2019]
number("men_2019", count(levels_19$only_men))
number("children_2019", count(levels_19$only_children))
number("man_day_2019", count(median(day_wages[round == 2019, day_wage])))
number("man_day_usd", num(median(day_wages[round == 2019, day_wage]) * CPI[["2024"]] /
                            mean(CPI[c("2019", "2020")]) / UGX_PER_USD))

# ------------------------------------------------------------------------------
# 5. Children and hired labour
# ------------------------------------------------------------------------------

demand <- read_result("labour_demand")
means  <- read_result("labour_means")
OUTCOMES <- c("log_days", "adult_days", "child_days", "any_hired", "hired_days", "harvest")
# Men and travel time appear in two regressions; the first one is shown.
get_l <- function(e, y0, t) demand[effect == e & y == y0 & term == t][1]
labour_rows <- function(label, e, t) two_rows(label, lapply(OUTCOMES, function(y0) get_l(e, y0, t)))
labour_n <- function(e) c("Households and years",
                          vapply(OUTCOMES, function(y0) count(get_l(e, y0, "kids")$n), ""))
LABOUR_HEAD <- c("& All days & Adult family & Days of & Hires & Hired & Harvest \\\\",
                 "& (log) & days & children & workers & days & value \\\\",
                 "& (1) & (2) & (3) & (4) & (5) & (6) \\\\")
ESTIMATOR <- list(c("Mean of the outcome", "", count(means$adult_days), count(means$child_days),
                    num(means$hires), count(means$hired_days), ""),
                  c("Estimator", "OLS", "Poisson", "Poisson", "OLS", "Poisson", "Poisson"))
write_table("labour", "Number of children and labour on the farm", "lcccccc", LABOUR_HEAD,
  c(list("A. The same household in different years"),
    labour_rows("Children aged 5--17", "household", "kids"),
    labour_rows("\\quad aged 5--11", "household", "kids_5_11"),
    labour_rows("\\quad aged 12--17", "household", "kids_12_17"),
    list(labour_n("household"), RULE, "B. Households of the same village and year"),
    labour_rows("Children aged 5--17", "village", "kids"),
    labour_rows("\\quad aged 5--11", "village", "kids_5_11"),
    labour_rows("\\quad aged 12--17", "village", "kids_12_17"),
    list(labour_n("village"), RULE), ESTIMATOR),
  paste("Regressions of \\eqnref{eq:labour}. All control for area, adults by sex and age, children",
        "under 5, and age, sex and schooling of the head; panel A also for region-by-year effects.",
        "Standard errors clustered by village.", SIGNIFICANCE), "\\footnotesize")
write_table("labour_alt", "Number of children and labour, comparison within regions", "lcccccc",
  LABOUR_HEAD,
  c(labour_rows("Children aged 5--17", "region", "kids"),
    labour_rows("\\quad aged 5--11", "region", "kids_5_11"),
    labour_rows("\\quad aged 12--17", "region", "kids_12_17"),
    labour_rows("Men", "region", "men"),
    labour_rows("Travel time to a city (log)", "region", "travel"),
    list(labour_n("region"), RULE), ESTIMATOR),
  paste("As \\tabref{tab:labour}, with region-by-year effects and the maps as controls.",
        "Standard errors clustered by village.", SIGNIFICANCE), "\\footnotesize")

poisson_pc <- function(x) count(abs(100 * (exp(x$b) - 1)))
x <- function(y0, t = "kids_12_17") get_l("household", y0, t)
number("teens_total", poisson_pc(x("log_days")))
number("teens_child_days", count((exp(x("child_days")$b) - 1) * means$child_days))
number("teens_child_pc", poisson_pc(x("child_days")))
number("teens_hire_pp", percent(abs(x("any_hired")$b), 1))
number("teens_hired_pc", poisson_pc(x("hired_days")))
number("teens_harvest", num(100 * (exp(x("harvest")$b) - 1), 1))
number("teens_harvest_vil", num(100 * (exp(get_l("village", "harvest", "kids_12_17")$b) - 1), 1))
number("hired_mean", count(means$hired_days))
number("teens_hired_days", num((1 - exp(x("hired_days")$b)) * means$hired_days, 1))
number("kids_total", poisson_pc(x("log_days", "kids")))
number("labour_families", count(means$households))
composition <- demand[effect == "household" & y == "log_days", max(p_family)]
number("composition_p", if (composition < 0.001) "<0.001" else paste0("=", num(composition, 3)))

# ------------------------------------------------------------------------------
# 6. Farm work and the school calendar
# ------------------------------------------------------------------------------

unhs       <- read_result("calendar")
unhs_means <- read_result("calendar_means")
waves      <- read_result("panel_calendar")
wave_means <- read_result("panel_calendar_means")
dhs_cal    <- read_result("dhs_calendar")
dhs_means  <- read_result("dhs_calendar_means")

NONE  <- data.table(b = 0, se = 0, p = 0)[0]                 # empty cell
get_u <- function(s, t) unhs[spec == s & term == t]
get_w <- function(s, t, outcome = "farm") waves[spec == s & term == t & y == outcome]
get_d <- function(s, outcome) dhs_cal[spec == s & y == outcome]
term_mean <- function(g) num(unhs_means[group == g & period == "term", farm])
wave_mean <- function(c0, v) wave_means[child == c0 & period == "term"][[v]]

write_table("calendar", "Work of children in school terms and holidays", "lcccc",
  c("& Children & Adults & Children & In school $-$ \\\\",
    "& & & $-$ adults & out of school \\\\",
    "& (1) & (2) & (3) & (4) \\\\"),
  c(list("A. National Household Survey 2019/20: farm work, last 7 days"),
    two_rows("Schools closed (pandemic)", list(
      get_u("children", "closure"), get_u("adults", "closure"),
      get_u("child minus adult", "child:closure"),
      get_u("in school minus out of school", "closure:in_school"))),
    two_rows("Holiday", list(
      get_u("children", "holiday"), get_u("adults", "holiday"),
      get_u("child minus adult", "child:holiday"),
      get_u("in school minus out of school", "in_school:holiday"))),
    list(c("Mean in term", term_mean("child"), term_mean("adult"), "", ""),
         c("Observations", count(get_u("children", "holiday")$n),
           count(get_u("adults", "holiday")$n),
           count(get_u("child minus adult", "child:holiday")$n),
           count(get_u("in school minus out of school", "in_school:holiday")$n)),
         RULE,
         "B. National Panel Survey 2010--2020: the same person in term and holiday"),
    two_rows("Holiday: farm work, last 7 days", list(
      get_w("same child", "holiday"), get_w("same adult", "holiday"),
      get_w("same person, child minus adult", "holiday:child"),
      get_w("in school minus out of school", "attend:holiday"))),
    two_rows("Holiday: hours of farm work", list(
      get_w("same child", "holiday", "farm_hours"), get_w("same adult", "holiday", "farm_hours"),
      get_w("same person, child minus adult", "holiday:child", "farm_hours"),
      get_w("in school minus out of school", "attend:holiday", "farm_hours")), 2),
    list(c("Mean in term: farm work", num(wave_mean(1, "farm")), num(wave_mean(0, "farm")),
           "", ""),
         c("Mean in term: hours", num(wave_mean(1, "hours")), num(wave_mean(0, "hours")), "", ""),
         c("Observations, farm work", count(get_w("same child", "holiday")$n),
           count(get_w("same adult", "holiday")$n),
           count(get_w("same person, child minus adult", "holiday:child")$n),
           count(get_w("in school minus out of school", "attend:holiday")$n)),
         RULE,
         "C. Demographic and Health Survey 2000--01: hours of family work, last 7 days"),
    two_rows("Holiday", list(get_d("age 10 to 17", "family_hours"), NONE, NONE,
                             get_d("in school minus out of school", "family_hours")), 2),
    list(c("Mean in term", num(dhs_means[period == "term", family_hours]), "", "", ""),
         c("Observations", count(get_d("age 10 to 17", "family_hours")$n), "", "",
           count(get_d("in school minus out of school", "family_hours")$n)))),
  paste("Rural areas; school terms are the reference. Children are aged 6--17 in columns (1) and",
        "(3) of panel A and 10--17 elsewhere, adults 25--55. Fixed effects: district (A1, A2),",
        "person (B1--B3), region (C1), household (all other columns).",
        "Standard errors clustered by village.", SIGNIFICANCE), "\\footnotesize")

CHECKS <- c("same months" = "September and November of both years",
            "district by child" = "District-by-child effects",
            "before 15 October" = "Before 15 October 2020",
            "survey weights" = "Survey weights",
            "age 6 to 9" = "Children aged 6--9",
            "age 10 to 13" = "Children aged 10--13",
            "age 14 to 17" = "Children aged 14--17",
            "boys" = "Boys", "girls" = "Girls",
            "Central" = "Central region", "Eastern" = "Eastern region",
            "Northern" = "Northern region", "Western" = "Western region")
planned <- get_u("planned holiday", "child:planned")
write_table("calendar_alt", "Farm work of children relative to adults, other samples", "lrrrrr",
  c("& \\multicolumn{2}{c}{Schools closed} & \\multicolumn{2}{c}{Holiday} & \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Estimate & (s.e.) & Estimate & (s.e.) & Observations \\\\"),
  c(lapply(names(CHECKS), function(s) {
      closure <- get_u(s, "child:closure")
      holiday <- get_u(s, "child:holiday")
      c(CHECKS[[s]], estimate(closure), std_error(closure), estimate(holiday),
        std_error(holiday), count(closure$n))
    }),
    list(c("Planned holiday weeks in the closure", "", "", estimate(planned),
           std_error(planned), count(planned$n)))),
  paste("National Household Survey, as column (3) of \\tabref{tab:calendar}. The last row compares",
        "weeks of the closure that had been planned as holidays with weeks planned as term.",
        "Standard errors clustered by enumeration area.", SIGNIFICANCE), "\\footnotesize")

balance <- read_result("calendar_balance")
LABELS  <- c(age = "Age of the head", female = "Female head",
             school_years = "Schooling of the head", hsize = "Household size",
             log_consumption = "Log consumption")
write_table("balance", "Households interviewed before and during the school closure", "lrrr",
  "& Before & Difference & (s.e.) \\\\",
  lapply(balance$variable, function(v) {
    x <- balance[variable == v]
    c(LABELS[[v]], num(x$before), estimate(x, 2), std_error(x, 2))
  }),
  paste("Rural households of the National Household Survey. Differences within districts,",
        "standard errors clustered by enumeration area.", SIGNIFICANCE))

panel_line <- function(label, s, t, hours = TRUE) {
  work <- get_w(s, t)
  time <- if (hours) get_w(s, t, "farm_hours")
  c(label, estimate(work), std_error(work),
    if (hours) c(estimate(time), std_error(time)) else c("", ""))
}
rounds <- c("2010" = "2010/11", "2011" = "2011/12", "2013" = "2013/14",
            "2015" = "2015/16", "2018" = "2018/19", "2019" = "2019/20")
write_table("panel_calendar", "Farm work in the holiday, National Panel Survey", "lrrrr",
  c("& \\multicolumn{2}{c}{Farm work, last 7 days} & \\multicolumn{2}{c}{Hours of farm work} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Estimate & (s.e.) & Estimate & (s.e.) \\\\"),
  c(list(panel_line("All rounds", "child minus adult", "child:holiday"),
         panel_line("Households without cash crops", "cash crop growers", "child:holiday"),
         panel_line("\\quad difference, growers", "cash crop growers",
                    "child:holiday:cash_grower"),
         RULE),
    lapply(names(rounds), function(r) {
      panel_line(rounds[[r]], paste("round", r), "child:holiday", hours = FALSE)
    })),
  paste("Change from term to holiday, children aged 10--17 minus adults aged 25--55 of the same",
        "household. Difference, growers: growers of cash crops compared with other households.",
        "In 2018/19 the question was asked only from age 16. Standard errors clustered by village.",
        SIGNIFICANCE))

for (g in c("child", "adult")) {
  for (w in c("term", "holiday", "closure")) {
    number(paste(g, w, sep = "_"), percent(unhs_means[group == g & period == w, farm]))
  }
}
number("closure_gap", percent(get_u("child minus adult", "child:closure")$b, 1))
number("holiday_gap", percent(get_u("child minus adult", "child:holiday")$b, 1))
number("same_months", percent(get_u("same months", "child:closure")$b, 1))
number("closure_school", percent(get_u("in school minus out of school", "closure:in_school")$b, 1))
number("closure_1013", percent(get_u("age 10 to 13", "child:closure")$b, 1))
number("closure_1417", percent(get_u("age 14 to 17", "child:closure")$b, 1))
number("panel_child_h", num(get_w("same child", "holiday", "farm_hours")$b, 1))
number("panel_adult_h", num(abs(get_w("same adult", "holiday", "farm_hours")$b), 1))
number("panel_child_pp", percent(get_w("same child", "holiday")$b, 1))
number("panel_gap_pp", percent(get_w("same person, child minus adult", "holiday:child")$b, 1))
number("panel_gap_h",
       num(get_w("same person, child minus adult", "holiday:child", "farm_hours")$b, 1))
number("panel_term_h", num(wave_mean(1, "hours"), 1))
number("panel_hh_pp", percent(get_w("child minus adult", "child:holiday")$b, 1))
by_round <- waves[grepl("^round", spec), b]
number("round_min", percent(min(by_round), 0))
number("round_max", percent(max(by_round), 0))
number("dhs_h", num(get_d("age 10 to 17", "family_hours")$b, 1))
number("dhs_term_h", num(dhs_means[period == "term", family_hours], 1))
number("dhs_chores_h", num(get_d("age 10 to 17", "chore_hours")$b, 1))

# ------------------------------------------------------------------------------
# 7. Schooling: children against their siblings
# ------------------------------------------------------------------------------

unhs_school <- read_result("unhs_school")
siblings    <- read_result("panel_siblings")
year_days   <- read_result("panel_year_days")
get_us <- function(s, outcome) unhs_school[sample == s & y == outcome]
get_ps <- function(s, outcome) siblings[spec == s & y == outcome]
get_y  <- function(s, outcome, t = "days_100") year_days[spec == s & y == outcome & term == t]

both <- function(get, s) list(get(s, "school_years"), get(s, "attend"))
school_n <- function(get, s) {
  c("Observations", count(get(s, "school_years")$n), count(get(s, "attend")$n))
}
write_table("children", "Farm work and schooling: comparison of siblings", "lcc",
  c("& School years & In \\\\", "& completed & school \\\\", "& (1) & (2) \\\\"),
  c(list("A. National Household Survey 2019/20, before the closure"),
    two_rows("Farm work in the last 7 days", both(get_us, "rural")),
    list(school_n(get_us, "rural")),
    two_rows("Farm work in a term week", both(get_us, "rural, term weeks")),
    list(school_n(get_us, "rural, term weeks"), RULE, "B. National Panel Survey 2010--2020"),
    two_rows("Farm work in the last 7 days", both(get_ps, "all weeks")),
    list(school_n(get_ps, "all weeks")),
    two_rows("Farm work in a term week", both(get_ps, "term weeks")),
    list(school_n(get_ps, "term weeks"),
         c("Mean of the outcome", num(get_ps("all weeks", "school_years")$mean),
           num(get_ps("all weeks", "attend")$mean)))),
  paste("Rural children aged 6--17. Each estimate comes from its own regression with effects for",
        "the household, age and sex; panel A also controls for birth order and for being a child of",
        "the head. Standard errors clustered by village.", SIGNIFICANCE))
number("unhs_term_years", num(abs(get_us("rural, term weeks", "school_years")$b)))
number("unhs_term_attend", percent(abs(get_us("rural, term weeks", "attend")$b), 1))
number("pan_term_years", num(abs(get_ps("term weeks", "school_years")$b)))
number("pan_term_attend", percent(abs(get_ps("term weeks", "attend")$b), 1))
number("pan_years", num(abs(get_ps("all weeks", "school_years")$b)))
number("years_mean", num(get_ps("all weeks", "school_years")$mean, 1))

# ------------------------------------------------------------------------------
# 8. Progress through school in the panel survey
# ------------------------------------------------------------------------------

progress <- read_result("panel_progress")
followed <- read_result("panel_followed")
get_p <- function(s, comparison, work = "farm", outcome = "gain") {
  t <- if (s == "term minus holiday") paste0(work, ":term") else work
  progress[spec == s & effect == comparison & term == t & y == outcome]
}
write_table("progress", "Farm work and progress through school until the next survey round",
  "lcccc",
  c("& \\multicolumn{2}{c}{School years gained} & \\multicolumn{2}{c}{In school next round} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Village & Siblings & Village & Siblings \\\\", "& (1) & (2) & (3) & (4) \\\\"),
  unlist(lapply(c("farm", "work_10h"), function(w) {
    cells <- function(s) list(get_p(s, "village", w), get_p(s, "siblings", w),
                              get_p(s, "village", w, "next_attend"),
                              get_p(s, "siblings", w, "next_attend"))
    c(list(if (w == "farm") "A. Farm work in the last 7 days" else
             "B. Ten hours of farm work in the last 7 days"),
      two_rows("Work in a term week", cells("term week")),
      two_rows("\\quad aged 10 and above", cells("term week, age 10 and above")),
      two_rows("Work in a holiday week", cells("holiday week")),
      two_rows("Term week $-$ holiday week",
               list(get_p("term minus holiday", "village", w), NONE,
                    get_p("term minus holiday", "village", w, "next_attend"), NONE)),
      if (w == "farm") list(RULE) else
        list(RULE,
             c("Mean of the outcome", sapply(cells("term week"), function(x) num(x$mean))),
             c("Observations, term week (panel A)",
               count(get_p("term week", "village")$n), count(get_p("term week", "siblings")$n),
               count(get_p("term week", "village", "farm", "next_attend")$n),
               count(get_p("term week", "siblings", "farm", "next_attend")$n))))
  }), recursive = FALSE),
  paste("Rural pupils aged 6--17 of the National Panel Survey, estimates of",
        "\\eqnref{eq:progress}. The difference between term and holiday comes from one regression",
        "with both kinds of weeks. The next round follows after",
        num(get_p("term week", "village")$mean_gap, 1),
        "years on average. Standard errors clustered by village.", SIGNIFICANCE),
  "\\footnotesize")

# Days of work over the whole year.
day_rows <- function(label, t) {
  two_rows(label, list(get_y("progress, village", "gain", t),
                       get_y("progress, siblings", "gain", t),
                       get_y("progress, village", "next_attend", t),
                       get_y("progress, siblings", "next_attend", t)))
}
write_table("days", "Days of farm work in a year and progress through school", "lcccc",
  c("& \\multicolumn{2}{c}{School years gained} & \\multicolumn{2}{c}{In school next round} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Village & Siblings & Village & Siblings \\\\", "& (1) & (2) & (3) & (4) \\\\"),
  c(day_rows("100 days of farm work", "days_100"), list(RULE),
    day_rows("100 days on cash crops", "cash_100"),
    day_rows("100 days on food crops", "food_100"),
    list(RULE,
         c("Mean of the outcome", num(get_y("progress, village", "gain")$mean),
           num(get_y("progress, siblings", "gain")$mean),
           num(get_y("progress, village", "next_attend")$mean),
           num(get_y("progress, siblings", "next_attend")$mean)),
         c("Observations", count(get_y("progress, village", "gain")$n),
           count(get_y("progress, siblings", "gain")$n),
           count(get_y("progress, village", "next_attend")$n),
           count(get_y("progress, siblings", "next_attend")$n)))),
  paste("Rural pupils aged 6--17 of farm households, National Panel Survey 2013/14 and 2015/16,",
        "estimates of \\eqnref{eq:progress} with the days of work on all plots in two seasons.",
        "Standard errors clustered by village.", SIGNIFICANCE), "\\footnotesize")
number("days_gain", num(abs(get_y("progress, village", "gain")$b)))
number("days_next", percent(abs(get_y("progress, village", "next_attend")$b), 1))
x <- get_y("progress, village", "gain")
number("days_gap", num(x$mean_gap, 1))
# School years lost with the average number of days in each year from age 7 to 17.
number("days_life", num(abs(x$b) * ages[age_group == "all", days] / 100 * 11 / x$mean_gap))
number("days_next_sib", percent(abs(get_y("progress, siblings", "next_attend")$b), 1))

late <- function(s) get_ps(paste("eight years later,", s), "late_years")
pair <- function(label, x) {
  list(c(label, estimate(x), count(x$n)), c("", std_error(x), ""))
}
write_table("later", "Children of the panel survey in later rounds", "lcc",
  "& Estimate & Observations \\\\",
  c(list("A. School years in 2018--2020, farm work in 2010--2012"),
    pair("Farm work, last 7 days: village", late("village")),
    pair("\\quad siblings", late("siblings")),
    list(RULE, "B. Pupil is seen again in the next round"),
    pair("Farm work in a term week", followed[period == "term"]),
    pair("Farm work in a holiday week", followed[period == "holiday"])),
  paste("Panel A: children aged 8--15 in the first two rounds, with effects for age and sex, the",
        "round and the school years completed then. Panel B: pupils aged 6--17, linear",
        "probability model. Standard errors clustered by village.", SIGNIFICANCE))

x <- get_p("term week", "village")
number("gain_farm", num(abs(x$b), 3))
number("gain_se", num(x$se, 3))
number("gain_mean", num(x$mean))
number("gain_gap", num(x$mean_gap, 1))
number("gain_pc", count(100 * abs(x$b) / x$mean))
number("gain_n", count(x$n))
number("gain_sib", num(abs(get_p("term week", "siblings")$b), 3))
number("gain_sib_se", num(get_p("term week", "siblings")$se, 3))
number("gain_diff", num(abs(get_p("term minus holiday", "village")$b)))
number("gain_diff_p", num(get_p("term minus holiday", "village")$p))
number("next_farm", percent(abs(get_p("term week", "village", "farm", "next_attend")$b), 1))
number("late_years", num(abs(get_ps("eight years later, village", "late_years")$b)))
number("late_n", count(get_ps("eight years later, village", "late_years")$n))
number("late_sib", num(abs(get_ps("eight years later, siblings", "late_years")$b)))
number("late_sib_se", num(get_ps("eight years later, siblings", "late_years")$se))
number("followed", percent(followed[period == "term", share]))
number("followed_b", percent(followed[period == "term", b], 1))

# ------------------------------------------------------------------------------
# 9. Schooling in areas with cash crops
# ------------------------------------------------------------------------------

areas      <- read_result("crop_areas")
area_means <- read_result("crop_areas_means")
get_a <- function(s, t = "cash_share") {
  list(areas[spec == s & y == "attend" & term == t],
       areas[spec == s & y == "school_years" & term == t])
}
write_table("areas", "Cash crops and schooling in rural Uganda", "lcc",
  c("& In school & School years \\\\", "& (1) & (2) \\\\"),
  c(list("A. Share of households within 25 km that grow cash crops (0 to 1)"),
    two_rows("Region and survey effects", get_a("no controls")),
    two_rows("Environment added", get_a("environment")),
    two_rows("Environment and household added", get_a("environment and household")),
    list(RULE, "B. The same, by age, with all controls"),
    two_rows("Children aged 6--9", get_a("age 6 to 9")),
    two_rows("Children aged 10--17", get_a("age 10 to 17")),
    list(RULE, "C. Panel survey: growers of cash crops and other farmers of the same place"),
    two_rows("Household grows a cash crop", get_a("panel survey, growers", "cash_grower")),
    list(RULE,
         c("Mean of the outcome, panels A and B", num(get_a("no controls")[[1]]$mean),
           num(get_a("no controls")[[2]]$mean)),
         c("Children, panel A with all controls",
           count(get_a("environment and household")[[1]]$n),
           count(get_a("environment and household")[[2]]$n)))),
  paste("Panels A and B: rural children aged 6--17 of five Demographic and Health Surveys,",
        "estimates of \\eqnref{eq:areas}. Standard errors clustered by village.", SIGNIFICANCE))

SURVEYS <- c("UG_2000-01_DHS" = "Survey of 2000--01", "UG_2006_DHS" = "Survey of 2006",
             "UG_2011_AIS" = "AIDS Indicator Survey 2011", "UG_2011_DHS" = "Survey of 2011",
             "UG_2016_DHS" = "Survey of 2016",
             "without the north" = "All surveys, without the north")
area_row <- function(label, s, t = "cash_share") {
  x <- get_a(s, t)
  list(c(label, estimate(x[[1]]), estimate(x[[2]]), count(x[[1]]$n), count(x[[1]]$villages)),
       c("", std_error(x[[1]]), std_error(x[[2]]), "", ""))
}
write_table("areas_alt", "Cash crops and schooling, other samples", "lccrr",
  "& In school & School years & Children & Villages \\\\",
  c(unlist(lapply(names(SURVEYS), function(s) area_row(SURVEYS[[s]], s)), recursive = FALSE),
    list(RULE, "All surveys, two shares in one regression"),
    area_row("Coffee", "coffee and other cash crops", "coffee_share"),
    area_row("Other cash crops (sum of shares)", "coffee and other cash crops",
             "other_cash_share")),
  paste("As the third row of \\tabref{tab:areas}. Standard errors clustered by village.",
        SIGNIFICANCE), "\\footnotesize")

check <- read_result("crop_map_check")[order(-correlation)]
write_table("cropmap", "Crops in the panel survey and in the crop map", "lrrr",
  c("& Households that & Crop in value of & Correlation \\\\",
    "& grow it (\\%) & all crops, map (\\%) & \\\\"),
  lapply(seq_len(nrow(check)), function(i) {
    x <- check[i]
    c(x$crop, percent(x$growers), percent(x$map), num(x$correlation))
  }),
  sprintf(paste("Averages and correlations over %s grid cells of 0.1 degrees with at least ten",
                "interviewed households within 25 km. Crop map: MapSPAM 2017."),
          count(check$cells[1])),
  "\\footnotesize")

number("area_attend_low", percent(area_means[growers == "under 25%", attend]))
number("area_attend_high", percent(area_means[growers == "over 50%", attend]))
number("area_attend", percent(get_a("environment and household")[[1]]$b, 1))
number("area_years", num(get_a("environment and household")[[2]]$b))
number("area_years_teen", num(get_a("age 10 to 17")[[2]]$b))
number("grower_attend", percent(get_a("panel survey, growers", "cash_grower")[[1]]$b, 1))
number("grower_years", num(get_a("panel survey, growers", "cash_grower")[[2]]$b))
number("map_coffee", num(check[crop == "Coffee", correlation]))
number("map_banana", num(check[crop == "Banana", correlation]))

# ------------------------------------------------------------------------------
# 10. Cost for the household and for the child
# ------------------------------------------------------------------------------

cost   <- read_result("intervals")
spread <- read_result("cost_households")
rounds <- read_result("cost_rounds")
cost_row <- function(label, m) {
  x <- cost[measure == m]
  c(label, percent(x$est, 1), sprintf("[%s, %s]", percent(x$lo, 1), percent(x$hi, 1)),
    vapply(YEARS_WITH_DAYS, function(r) percent(rounds[round == r][[m]], 1), ""))
}
blank <- rep("", 4)
write_table("cost", "Value of the farm work of all children", "lccccc",
  c("& All years & 95\\% interval & 2013/14 & 2015/16 & 2019/20 \\\\"),
  list("A. Share of the harvest value (\\%)",
    cost_row("Lost harvest, nobody replaces the children", "lost_harvest"),
    cost_row("Smallest loss if the household may hire men", "best_loss"),
    cost_row("Wage benchmark, pay of a hired child", "cost_child"),
    cost_row("\\quad cash crops", "cash_cost"),
    cost_row("\\quad food crops", "food_cost"),
    cost_row("Wage benchmark, pay of a man", "cost_adult"),
    RULE, "B. Share of days (\\%)",
    cost_row("Days of children in all family days", "child_share"),
    cost_row("Days on cash crops in all days of children", "cash_days"),
    RULE, "C. Households whose children work: wage benchmark, pay of a hired child (\\% of harvest)",
    c("Median household", percent(spread$p50, 1), blank),
    c("75th percentile", percent(spread$p75, 1), blank),
    c("90th percentile", percent(spread$p90, 1), blank)),
  sprintf(paste("National Panel Survey, %s households and years, survey weights. All values at the",
                "prices and wages of the survey. Wage benchmark: every day of a child at the pay of a",
                "hired child or of a man. Panel C: %s",
                "households whose children work and that have a harvest. Intervals from 999",
                "bootstrap samples of villages that repeat every step from the estimates of",
                "\\eqnref{eq:pay} and \\eqnref{eq:harvest} on."),
          count(read_result("transfer_choice")$farm_households), count(spread$households)),
  "\\footnotesize")
for (m in setdiff(names(rounds), c("round", "need_lost", "need_hire", "need_best"))) {
  x <- cost[measure == m]
  digits <- if (m %in% c("lost_harvest", "best_loss", "cash_cost", "food_cost")) 1 else 0
  number(m, percent(x$est, digits)); number(paste0(m, "_lo"), percent(x$lo, digits))
  number(paste0(m, "_hi"), percent(x$hi, digits))
}
profile <- read_result("cost_profile")
number("top_harvest", count(profile[highest == TRUE, harvest_days]))
number("top_days", count(profile[highest == TRUE, child_days]))
number("rest_harvest", count(profile[highest == FALSE, harvest_days]))
number("rest_days", count(profile[highest == FALSE, child_days]))
number("cost_p50", percent(spread$p50)); number("cost_p75", percent(spread$p75))
number("cost_p90", percent(spread$p90))
number("with_child", percent(spread$of_all))
number("last_below", percent(spread$last_day_below))
number("last_above", percent(1 - spread$last_day_below))
number("last_ratio", percent(spread$last_day_ratio))
# ------------------------------------------------------------------------------
# 11. Transfers and subsidies
# ------------------------------------------------------------------------------

need   <- read_result("transfer_need")
choice <- read_result("transfer_choice")
groups <- read_result("transfer_groups")
rules  <- read_result("transfer_rules")
fixed  <- read_result("transfer_amounts")
hire   <- read_result("wage_subsidy")
tests  <- read_result("transfer_sensitivity")
usd    <- function(x) num(x, 0)
all_farms  <- fread(file.path(CLEAN, "transfer_households.csv"))
farms_days <- all_farms[child_days > 0, weighted.mean(child_days, w)]
lost <- need[amount == "lost"]; replace <- need[amount == "hire"]; best <- need[amount == "best"]
bound <- function(m) cost[measure == m, sprintf("[%s, %s]", usd(lo), usd(hi))]
group_rows <- function(g, labels) {
  lapply(names(labels), function(l) {
    x <- groups[group == g & level == l]
    c(paste0("\\quad ", labels[[l]]), percent(x$with_child), count(x$child_days), usd(x$lost),
      usd(x$best), usd(x$hire), percent(x$of_consumption_lost, 1),
      percent(x$of_consumption_hire, 1))
  })
}
spread_row <- function(label, p) {
  c(label, "", "", usd(lost[[p]]), usd(best[[p]]), usd(replace[[p]]), "", "")
}
write_table("transfer", "Farm income that a household loses without the work of its children",
  "lccccccc",
  c(paste("& Children & Days of & \\multicolumn{3}{c}{USD per year}",
          "& \\multicolumn{2}{c}{\\% of consumption} \\\\"),
    "\\cmidrule(lr){4-6}\\cmidrule(lr){7-8}",
    "& work (\\%) & children & Lost & Men & Wage & Lost & Wage \\\\",
    "& & & harvest & hired & benchmark & harvest & benchmark \\\\",
    "& (1) & (2) & (3) & (4) & (5) & (6) & (7) \\\\"),
  c(list("A. All households whose children work",
         c("Mean", percent(spread$of_all), count(farms_days), usd(lost$mean), usd(best$mean),
           usd(replace$mean), percent(lost$of_consumption, 1),
           percent(replace$of_consumption, 1)),
         c("", "", "", bound("need_lost"), bound("need_best"), bound("need_hire"), "", ""),
         spread_row("25th percentile", "p25"), spread_row("Median", "p50"),
         spread_row("75th percentile", "p75"), spread_row("90th percentile", "p90"),
         RULE, "B. By consumption per adult"),
    group_rows("fifth", c("1" = "Poorest fifth", "2" = "Second fifth", "3" = "Third fifth",
                          "4" = "Fourth fifth", "5" = "Richest fifth")),
    list(RULE, "C. By number of children aged 12--17"),
    group_rows("older", c("0" = "0", "1" = "1", "2" = "2", "3 or more" = "3 or more")),
    list(RULE, "D. By crops"),
    group_rows("crops", c("food crops only" = "No cash crop",
                          "with cash crops" = "Cash crops"))),
  paste("National Panel Survey 2013/14, 2015/16 and 2019/20, survey weights, prices of 2024.",
        "Column (3): nobody replaces the children. Column (4): the household hires men as long as",
        "the last day adds at least its wage to the harvest, in any amount and with all other inputs",
        "unchanged. Column (5): every day of a child at",
        "the pay of a hired child. In brackets, 95\\% intervals from 999 bootstrap samples of villages.",
        "Columns (1) and (2): share of farm households whose children work, and days of children",
        "in these households."), "\\footnotesize")

RULE_NAMES <- c("Higher price for cash crops"    = "Higher price for cash crops",
                "Higher price for all crops"     = "Higher price for all crops",
                "Same amount for each household" = "Per household with children",
                "Same amount for each child"     = "Per child aged 5--17",
                "Amount by age of the child"     = "Per child, by age",
                "By age, poorest 40%"            = "Per child, by age, poorest 40\\%")
rule_rows <- function(a) {
  lapply(names(RULE_NAMES), function(r) {
    x   <- rules[need == a & rule == r]
    pay <- if (r %like% "price") paste0("+", percent(x$unit), "\\%")
           else if (r %like% "age") sprintf("USD %s / %s", usd(x$unit_usd), usd(x$unit_younger_usd))
           else paste("USD", usd(x$unit_usd))
    limits <- function(m) {
      cost[measure == sprintf("%s.%s: %s", a, r, m), sprintf("[%s, %s]", percent(lo), percent(hi))]
    }
    c(RULE_NAMES[[r]], pay, percent(x$households), percent(x$covered), limits("covered"),
      percent(x$met), limits("met"))
  })
}
budget_of <- function(a) percent(rules[need == a, of_harvest][1], 1)
write_table("rules", "Payment rules with the same total cost", "lcccccc",
  c("& Payment & Households & \\multicolumn{2}{c}{Days of children} & \\multicolumn{2}{c}{Losses} \\\\",
    "& per year & covered (\\%) & \\multicolumn{2}{c}{covered (\\%)} & \\multicolumn{2}{c}{made up for (\\%)} \\\\",
    "& (1) & (2) & \\multicolumn{2}{c}{(3)} & \\multicolumn{2}{c}{(4)} \\\\"),
  c(list(sprintf("A. Lost harvest: total cost %s\\%% of the harvest", budget_of("lost"))),
    rule_rows("lost"),
    list(RULE, sprintf("B. Smallest loss, men hired: total cost %s\\%% of the harvest", budget_of("best"))),
    rule_rows("best"),
    list(RULE, sprintf("C. Wage benchmark: total cost %s\\%% of the harvest", budget_of("hire"))),
    rule_rows("hire")),
  paste("The total cost equals the sum of the losses of all households in columns (3) to (5) of",
        "\\tabref{tab:transfer}. Panel B: the household hires men in any amount as long",
        "as this pays off, and all other inputs stay the same. Payments in prices of 2024.",
        "A household is covered if it receives at least its loss. Column (3) weights covered",
        "households by the days of their children. Column (4) is the share of all losses that the",
        "payments make up for; the rest of the money goes to other households or exceeds the loss.",
        "Higher prices are paid on the part of the harvest that is sold. Rules by age pay the first",
        "amount for a child aged 12--17 and the second for a child aged 5--11. In brackets, 95\\%",
        "intervals from 999 bootstrap samples of villages."), "\\footnotesize")

write_table("amounts", "Fixed payments for each child, and subsidies on the wage", "lcccccc",
  c(paste("A. Payment per child & \\multicolumn{2}{c}{Lost harvest}",
          "& \\multicolumn{2}{c}{Wage benchmark} & \\multicolumn{2}{c}{Cost, USD million} \\\\"),
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
    "and year & Days & Losses & Days & Losses & All & Poorest 40\\% \\\\"),
  c(lapply(seq_len(nrow(fixed)), function(i) {
      x <- fixed[i]
      c(paste("USD", x$usd), percent(x$lost_covered), percent(x$lost_met),
        percent(x$hire_covered), percent(x$hire_met), count(x$cost_million),
        count(x$cost_poor_million))
    }),
    list(RULE,
         c("B. Subsidy on", "Households", "Work", "\\multicolumn{2}{c}{Cost, \\% of harvest}", "", ""),
         c("the wage", "that hire", "replaced", "New workers", "Others", "", "")),
    lapply(seq_len(nrow(hire)), function(i) {
      x <- hire[i]
      c(paste0(percent(x$subsidy), "\\%"), percent(x$households), percent(x$replaced),
        percent(x$new_cost, 1), percent(x$old_cost, 1), "", "")
    })),
  paste("Panel A: share of the days of children covered and of the losses made up for, as in",
        "\\tabref{tab:rules}; cost for farm households in 2019/20 in prices of 2024. Panel B: a",
        "household whose children stop hires men as long as the wage that it still pays is not",
        "higher than the value that the last day adds to the harvest. Work replaced: share of what",
        "the children added to the work on the farm. The subsidy is also paid for workers whom",
        "farms hire today (column 4). The wage is taken as given."), "\\footnotesize")

TESTS <- c("main" = "Main results",
           "pay, low" = "Pay of a child, lower end",
           "pay, high" = "Pay of a child, upper end",
           "half a day" = "Children of the family work half days",
           "child, low" = "Child in the harvest, lower end",
           "child, high" = "Child in the harvest, upper end",
           "gamma, low" = "Return to labour, lower end",
           "gamma, high" = "Return to labour, upper end",
           "village" = "Harvest compared within villages",
           "inputs" = "Inputs added",
           "land quality" = "Inputs and land quality added",
           "no hired workers" = "Households without hired workers")
write_table("sensitivity", "Losses and payments under other assumptions", "lccccccc",
  c(paste("& Pay & \\multicolumn{2}{c}{Harvest} & \\multicolumn{2}{c}{USD per year}",
          "& \\multicolumn{2}{c}{Days covered (\\%)} \\\\"),
    "\\cmidrule(lr){2-2}\\cmidrule(lr){3-4}\\cmidrule(lr){5-6}\\cmidrule(lr){7-8}",
    "& $\\phi_c$ & $\\phi_c$ & $\\gamma$ & Lost & Wage & Price of & Per child, \\\\",
    "& & & & harvest & benchmark & cash crops & by age \\\\"),
  lapply(names(TESTS), function(t) {
    x <- tests[scenario == t]
    c(TESTS[[t]], num(x$pay), num(x$phi_c), num(x$gamma), usd(x$lost), usd(x$hire),
      percent(x$price_covered), percent(x$age_covered))
  }),
  paste("Mean losses of households whose children work, as in \\tabref{tab:transfer}. The last two",
        "columns repeat panel A of \\tabref{tab:rules} with the total cost of each row. Lower and",
        "upper end: ends of the 95\\% confidence interval."),
  "\\footnotesize")

write_table("studies", "Earlier studies and this paper",
  paste0(LEFT(3.0), LEFT(3.2), LEFT(5.6), LEFT(3.0)),
  "Study & Setting & Result & Refers to \\\\",
  list(
    c("\\citet{luckstead2019}", "Ghana, cocoa farms",
      paste("Cocoa price 2.8\\% higher for the end of the worst forms of child labour, 11.8\\%",
            "if regular work ends as well"), "One price for all farms"),
    c("\\citet{meneghello2025}", "Nepal, children aged 10--14",
      paste("Children contribute 13\\% of the value of farm production. Without this, poverty in",
            "families with working children would rise from 53\\% to 68\\%"),
      "Average value of an hour, taken out of the income of each household"),
    c("\\citet{andre2021}", "Tanzania, children aged 10--15",
      paste("A day of a child adds USD~0.89 to the harvest; USD~1.92 a month makes up for the",
            "work that children in school do less"), "Average child"),
    c("This paper", "Uganda, all crops, children aged 5--17",
      sprintf(paste("Lost harvest USD~%s a year on average (90th percentile USD~%s); wage benchmark",
                    "USD~%s (USD~%s)"), usd(lost$mean), usd(lost$p90),
              usd(replace$mean), usd(replace$p90)),
      "Loss of each household; six ways to pay at the same cost")),
  paste("Amounts of the earlier studies in the prices of these studies. The figures for Nepal come",
        "from the working paper version \\citep{meneghello2022}."),
  "\\footnotesize", columns = 4)

number("need_lost", usd(lost$mean)); number("need_hire", usd(replace$mean))
number("need_best", usd(best$mean))
for (m in c("lost", "hire", "best")) {
  x <- cost[measure == paste0("need_", m)]
  number(paste0("need_", m, "_lo"), usd(x$lo)); number(paste0("need_", m, "_hi"), usd(x$hi))
  y <- need[amount == m]
  for (p in c("p50", "p75", "p90")) number(paste0("need_", m, "_", p), usd(y[[p]]))
  number(paste0("need_", m, "_cons"), percent(y$of_consumption, 1))
}
number("lost_per_day", num(lost$mean / farms_days)); number("hire_per_day", num(replace$mean / farms_days))
number("user_days", count(farms_days))
number("would_hire", percent(choice$would_hire)); number("replaced", percent(choice$replaced))
number("saved", percent(choice$saved)); number("hire_cheaper", percent(choice$hire_cheaper))
number("no_cash", percent(choice$no_cash_crop)); number("no_cash_sale", percent(choice$no_cash_sale))
number("no_sale", percent(choice$no_sale))
number("tests_lost_min", usd(min(tests$lost))); number("tests_lost_max", usd(max(tests$lost)))
number("tests_hire_min", usd(min(tests$hire))); number("tests_hire_max", usd(max(tests$hire)))
number("tests_price_min", percent(min(tests$price_covered)))
number("tests_price_max", percent(max(tests$price_covered)))
number("tests_age_min", percent(min(tests$age_covered)))
number("tests_age_max", percent(max(tests$age_covered)))
number("tests_land", usd(tests[scenario == "land quality", lost]))
number("tests_half", usd(tests[scenario == "half a day", hire]))
at_group <- function(g, l, v) groups[group == g & level == l][[v]]
number("poor_child", percent(at_group("fifth", "1", "with_child")))
number("rich_child", percent(at_group("fifth", "5", "with_child")))
for (v in c("lost", "hire")) {
  number(paste0("poor_", v), usd(at_group("fifth", "1", v)))
  number(paste0("rich_", v), usd(at_group("fifth", "5", v)))
  number(paste0("one_", v), usd(at_group("older", "1", v)))
  number(paste0("three_", v), usd(at_group("older", "3 or more", v)))
  number(paste0("poor_", v, "_cons"), percent(at_group("fifth", "1", paste0("of_consumption_", v)), 1))
  number(paste0("rich_", v, "_cons"), percent(at_group("fifth", "5", paste0("of_consumption_", v)), 1))
}
number("no_teen_child", percent(at_group("older", "0", "with_child")))
number("three_child", percent(at_group("older", "3 or more", "with_child")))

rule_number <- function(key, r) {
  for (a in c("lost", "hire", "best")) {
    x   <- rules[need == a & rule == r]
    end <- c(lost = "", hire = "_up", best = "_men")[[a]]
    number(paste0(key, "_days", end), percent(x$covered))
    number(paste0(key, "_hh", end), percent(x$households))
    number(paste0(key, "_met", end), percent(x$met))
    number(paste0(key, "_rest", end), percent(1 - x$met))
    number(paste0(key, "_usd", end), usd(x$unit_usd))
    number(paste0(key, "_price", end), percent(x$unit))
    number(paste0(key, "_young", end), usd(x$unit_younger_usd))
  }
}
rule_number("r_cash", "Higher price for cash crops")
rule_number("r_all", "Higher price for all crops")
rule_number("r_home", "Same amount for each household")
rule_number("r_child", "Same amount for each child")
rule_number("r_age", "Amount by age of the child")
rule_number("r_poor", "By age, poorest 40%")
gap_number <- function(key, m) {
  x <- cost[measure == m]
  number(key, percent(x$est)); number(paste0(key, "_lo"), percent(x$lo))
  number(paste0(key, "_hi"), percent(x$hi))
}
gap_number("gap_age", "lost.age minus child.covered")
gap_number("gap_price", "lost.child minus cash price.covered")
gap_number("gap_price_met", "lost.child minus cash price.met")
gap_number("gap_crops_met", "lost.child minus crop price.met")
gap_number("gap_men", "best.child minus cash price.covered")
gap_number("gap_men_met", "best.child minus cash price.met")
ten <- read_result("transfer_price10")
number("price10_days", percent(ten$lost.covered)); number("price10_met", percent(ten$lost.met))
number("price10_up", percent(ten$hire.covered)); number("price10_cost", percent(ten$of_harvest, 1))
for (v in c(10, 20, 40)) {
  x <- fixed[usd == v]
  number(sprintf("fix%d_lost", v), percent(x$lost_covered))
  number(sprintf("fix%d_met", v), percent(x$lost_met))
  number(sprintf("fix%d_hire", v), percent(x$hire_covered))
  number(sprintf("fix%d_hire_met", v), percent(x$hire_met))
  number(sprintf("fix%d_cost", v), count(x$cost_million))
}
fit <- read_result("transfer_fit")
number("fit_lost", percent(fit$lost)); number("fit_hire", percent(fit$hire))
number("teen_days", percent(all_farms[, sum(w * teen_days) / sum(w * child_days)]))
number("subsidy_none", percent(hire[subsidy == 0, replaced]))
number("half_hire", percent(hire[subsidy == 0.5, households]))
number("half_days", percent(hire[subsidy == 0.5, replaced]))
number("half_new", percent(hire[subsidy == 0.5, new_cost], 1))
number("half_old", percent(hire[subsidy == 0.5, old_cost], 1))
number("half_old_share", percent(hire[subsidy == 0.5, old_cost / (old_cost + new_cost)]))
number("ninety_days", percent(hire[subsidy == 0.9, replaced]))
country <- read_result("transfer_national")
number("country_lost", count(country$lost_million)); number("country_hire", count(country$hire_million))
number("country_children", num(country$children / 1e6, 1))
part <- read_result("term_share")
number("term_part", percent(part$share)); number("school_weeks", 38)
number("hours_term", num(part$hours_term, 1)); number("hours_holiday", num(part$hours_holiday, 1))
number("grant_usd", usd(12 * 25000 / UGX_PER_USD))        # Senior Citizens Grant, UGX 25,000 a month
number("grant_budget", usd(120e9 / UGX_PER_USD / 1e6))    # its budget, UGX 120 billion a year
year    <- read_result("child_year")
delay   <- read_result("breakeven")
returns <- read_result("returns")
SAMPLES <- c("all", "rural", "rural, not farming for wages")
delay_rows <- lapply(seq_len(nrow(delay)), function(i) {
  x <- delay[i]
  c(paste0(percent(x$rate), "\\%"), num(x$delay), num(x$delay_adult), num(x$delay_harvest))
})
write_table("breakeven", "Return to schooling and break-even delay in school", "lrrr",
  "& Uganda & Rural & Rural, no farm work \\\\",
  c(list("A. Return to a school year",
         c("Log hourly wage", vapply(SAMPLES, function(s) num(returns[sample == s, b], 3), "")),
         c("", vapply(SAMPLES, function(s) sprintf("(%s)", num(returns[sample == s, se], 3)), "")),
         c("Workers aged 18--60", vapply(SAMPLES, function(s) count(returns[sample == s, n]), "")),
         RULE, "B. Break-even delay in school years",
         c("Discount rate", "Pay of a child", "Pay of a man", "Lost harvest")),
    delay_rows),
  paste("Panel A controls for experience, its square, sex, district and urban residence; standard",
        "errors clustered by enumeration area. Panel B follows \\eqnref{eq:lag} and uses the rural",
        "return."))
number("year_ugx", count(round(year$value, -3)))
number("year_usd", count(year$value_usd))
number("day_usd", num(year$value_usd / year$days))
number("day_harvest_usd", num(year$value_harvest_usd / year$days))
number("year_harvest_usd", count(year$value_harvest_usd))
number("return", percent(year$return, 1))
number("school_cost_usd", count(year$school_cost / UGX_PER_USD))
at <- function(r) delay[abs(rate - r) < 1e-9]
number("delay5", num(at(0.05)$delay)); number("delay10", num(at(0.10)$delay))
number("delay3", num(at(0.03)$delay))
number("delay5_harvest", num(at(0.05)$delay_harvest))
number("delay10_harvest", num(at(0.10)$delay_harvest))
line <- read_result("breakeven_curve")
sibling_gap <- abs(get_ps("term weeks", "school_years")$b)
number("rate_cross", percent(max(line[delay_harvest <= sibling_gap, rate]), 1))

# ------------------------------------------------------------------------------
# 12. Maps and data corrections
# ------------------------------------------------------------------------------

avg <- function(v, digits) num(mean(farms[[v]], na.rm = TRUE), digits)
write_table("spatial", "Maps joined to the surveys", "llrr",
  "Variable & Source & Resolution & Mean \\\\",
  list(
    c("Households that grow cash crops within 25 km (share)", "National Panel Survey", "25 km",
      num(mean(dhs_children$cash_share))),
    c("Travel time to a city of 50,000 (minutes)", "\\citet{weiss2018}", "1 km",
      avg("travel_time_city_min", 0)),
    c("Elevation (m)", "\\citet{yamazaki2017}", "90 m", avg("elevation_m", 0)),
    c("Slope (degrees)", "\\citet{yamazaki2017}", "90 m", avg("slope_deg", 1)),
    c("Soil organic carbon (g/kg)", "\\citet{hengl2021}", "30 m",
      avg("soil_organic_carbon_g_kg", 1)),
    c("Soil pH", "\\citet{hengl2021}", "30 m", avg("soil_ph", 1)),
    c("Rain per year (mm)", "\\citet{funk2015}", "5 km", avg("rain_mean", 0)),
    c("Population per km\\textsuperscript{2}", "WorldPop", "100 m", avg("pop_km2", 0))),
  "Means of the DHS villages in the first row and of the farm households in the other rows.",
  "\\footnotesize")

FILES <- c("Panel survey, persons" = "cleaning_log_panel.csv",
           "Panel survey, farms" = "cleaning_log_farm.csv",
           "Household survey" = "cleaning_log_unhs.csv", "DHS" = "cleaning_log_dhs.csv")
tidy  <- function(x) {
  x <- sub("^(UNHS|Panel:|Panel, farm work:|Panel, |DHS:|DHS 2000-01:) *", "", x)
  x <- gsub("%", "\\\\%", x)
  paste0(toupper(substr(x, 1, 1)), substring(x, 2))
}
log_rows <- unlist(lapply(names(FILES), function(f) {
  d <- fread(file.path(CLEAN, FILES[[f]]))[records > 0]
  c(list(f), lapply(seq_len(nrow(d)), function(i) {
    c(tidy(d$variable[i]), count(d$records[i]), count(d$of[i]), tidy(d$rule[i]))
  }))
}), recursive = FALSE)
write_table("cleaning", "Data corrections", paste0(LEFT(5.2), "rr", LEFT(6.8)),
  "Variable & Records & Of & Rule \\\\", log_rows,
  "The original files were left unchanged.", "\\scriptsize", columns = 4)

# ------------------------------------------------------------------------------
# 13. Numbers quoted in the text
# ------------------------------------------------------------------------------

writeLines(c("% written by code/10_tables.R",
             sprintf("\\resdef{%s}{%s}", names(NUMBERS), unlist(NUMBERS))),
           file.path(TABLES, "numbers.tex"))
cat("Tables:", length(list.files(TEX)), " numbers:", length(NUMBERS), "\n")
print(data.table(name = names(NUMBERS), value = unlist(NUMBERS)), nrows = 300)
