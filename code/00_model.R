# ==============================================================================
# 00_model.R
# Functions that scripts 01, 02, 08 and 09 share: the equations for pay and harvest,
# the value of children's work on each plot and the comparison of payments.
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Samples for the two equations
# ------------------------------------------------------------------------------

read_homes <- function() {
  x <- fread(file.path(CLEAN, "panel_households.csv"))
  x[region == 0, region := 1]                            # Kampala counts as Central
  x[, .(hh, place, village, region, weight)]
}

# Hired workers: one row per crop, plot and season with hired work.
read_hired <- function(homes, trim = 0.01) {
  x <- merge(fread(file.path(CLEAN, "hired_days.csv")), homes, by = "hh")
  setnames(x, "pay", "pay_total")
  x[, `:=`(child = children, days = men + women + children, y = log(pay_total),
           time = paste(round, season))]
  x[, rate := pay_total / days]                          # pay for one day
  x[, rank := frank(rate) / .N, by = round]              # lowest and highest 1% left out
  x <- x[rank > trim & rank < 1 - trim]
  x[, `:=`(place_time = paste(place, time), hh_time = paste(hh, time),
           crop_time = paste(crop, time))]
  x[]
}

# Plots with a harvest in the rounds with days of work.
read_plots <- function(homes) {
  x <- merge(fread(file.path(CLEAN, "plots.csv")), homes, by = "hh")[has_days == TRUE]
  x[, `:=`(child_days  = days_child_5_11 + days_child_12_17,
           family_days = days_men + days_women + days_child_5_11 + days_child_12_17,
           time = paste(round, season), crop_time = paste(crop, round, season),
           place_time = paste(place, round), hh_time = paste(hh, season))]
  # Every round gets the same weight.
  x[weight > 0, w := weight / sum(weight[!duplicated(hh)]), by = round]
  x[, `:=`(men = days_men + hired_men, women = days_women + hired_women,
           child = child_days + hired_children, child_older = days_child_12_17,
           child_younger = days_child_5_11,
           y = fifelse(value > 0, log(pmax(value, 1e-9)), NA_real_), log_acres = log(acres))]
  x[]
}

# ------------------------------------------------------------------------------
# 2. Nonlinear least squares with fixed effects
# ------------------------------------------------------------------------------

# y = gamma * log(men + phi_w * women + phi_c * children) + controls + fixed effects
#
#   effects    names of the fixed effects
#   controls   names of further variables
#   gamma      a number keeps gamma at this value; NULL estimates it
#   groups     columns with days of work, compared with the days of men
#   errors     FALSE leaves out the standard errors (used in the bootstrap)
#
# Gauss-Newton steps with damping (Levenberg-Marquardt). The fixed effects are removed
# from the outcome and from the derivatives in every step. Standard errors are clustered
# by village.
fit_relative_value <- function(d, effects, controls = NULL, gamma = NULL,
                               groups = c(phi_w = "women", phi_c = "child"),
                               errors = TRUE, start = NULL) {
  d       <- na.omit(d[, unique(c("y", "men", groups, "village", effects, controls)),
                       with = FALSE])
  factors <- as.data.frame(d[, ..effects])
  days    <- as.matrix(d[, ..groups])
  y       <- as.numeric(demean(d$y, factors))
  fixed   <- if (length(controls)) as.matrix(demean(as.matrix(d[, ..controls]), factors))
  shares  <- 1 + seq_along(groups)                        # positions of phi in "p"

  evaluate <- function(p) {
    labour <- d$men + as.numeric(days %*% p[shares])
    z      <- demean(cbind(log(labour), days / labour), factors)
    fitted <- p[1] * z[, 1]
    if (length(controls)) fitted <- fitted + as.numeric(fixed %*% p[-c(1, shares)])
    resid  <- y - fitted
    list(slopes = cbind(z[, 1], p[1] * z[, -1], fixed), resid = resid, ssr = sum(resid^2))
  }

  names_p <- c("gamma", names(groups), controls)
  p       <- c(if (is.null(gamma)) 0.5 else gamma, rep(0.6, length(groups)),
               rep(0.3, length(controls)))
  if (!is.null(start)) p <- start
  unused  <- c(if (!is.null(gamma)) 1, shares[colSums(days) == 0])
  used    <- setdiff(seq_along(p), unused)
  current <- evaluate(p)
  damping <- 1e-3
  for (step in 1:200) {
    slopes <- current$slopes[, used, drop = FALSE]
    cross  <- crossprod(slopes)
    trial  <- p
    trial[used] <- p[used] + as.numeric(solve(cross + damping * diag(diag(cross) + 1e-10,
                                                                     length(used)),
                                              crossprod(slopes, current$resid)))
    trial[shares] <- pmax(trial[shares], 0.001)           # relative values are positive
    new <- evaluate(trial)
    if (new$ssr < current$ssr) {
      change  <- max(abs(trial - p))
      p       <- trial
      current <- new
      damping <- damping / 5
      if (change < 1e-6) break
    } else {
      damping <- damping * 8
      if (damping > 1e12) break
    }
  }
  if (!errors) return(setNames(p, names_p))

  slopes   <- current$slopes[, used, drop = FALSE]
  bread    <- solve(crossprod(slopes))
  scores   <- rowsum(slopes * current$resid, d$village)
  clusters <- nrow(scores)
  variance <- bread %*% crossprod(scores) %*% bread * clusters / (clusters - 1)
  children <- grepl("child", groups)
  data.table(parameter = names_p[used], b = p[used], se = sqrt(diag(variance)), n = nrow(d),
             with_children = sum(rowSums(days[, children, drop = FALSE]) > 0),
             villages = clusters)
}

# ------------------------------------------------------------------------------
# 3. Wage of a man for one day, by region and round
# ------------------------------------------------------------------------------

# "pay" holds the relative pay of women and children: c(phi_w = ..., phi_c = ...).
man_wages <- function(hired, pay) {
  hired[!is.na(region),
        .(day_wage = median(pay_total / (men + pay[["phi_w"]] * women + pay[["phi_c"]] * child)),
          records = .N), keyby = .(round, region)]
}

# One daily wage of a man in 2019/20, in US dollars and prices of 2024.
usd_per_day <- function(wages) {
  inflation <- CPI[["2024"]] / mean(CPI[c("2019", "2020")])
  wages[round == 2019, median(day_wage)] * inflation / UGX_PER_USD
}

# ------------------------------------------------------------------------------
# 4. Value of children's work on each plot and in each household
# ------------------------------------------------------------------------------

# "harvest_value" holds c(gamma = ..., phi_w = ..., phi_c = ...) from the harvest
# equation. All values are divided by the median wage of the round, which makes the
# rounds comparable without a price index.
#   lost_harvest  harvest that is lost if children stop and nobody replaces them
#   cost_child    pay of a hired child for every day of a child
#   cost_adult    pay of a man for every day of a child
#   best_loss     smallest loss if the household may hire men and does so as long as the
#                 last day adds at least its wage to the harvest
#   replaced      part of the children's work that is then replaced (in days of a man)
value_plots <- function(plots, wages, pay, harvest_value, subsidy = 0) {
  national <- wages[, .(national_wage = median(day_wage)), by = round]
  row      <- match(paste(plots$round, plots$region), paste(wages$round, wages$region))
  middle   <- national$national_wage[match(plots$round, national$round)]
  wage     <- wages$day_wage[row] / middle
  wage[is.na(wage)] <- 1
  gamma    <- harvest_value[["gamma"]]
  phi_w    <- harvest_value[["phi_w"]]
  phi_c    <- harvest_value[["phi_c"]]
  x <- copy(plots)[, `:=`(wage = wage, harvest = value / middle, sales = sold / middle,
                           sales_cash = sold_cash / middle)]
  x[, `:=`(cost_child  = child_days * pay[["phi_c"]] * wage,
           cost_adult  = child_days * wage,
           hired_equal = hired_men + phi_w * hired_women + phi_c * hired_children)]
  x[, labour  := days_men + phi_w * days_women + phi_c * child_days + hired_equal]
  x[, without := pmax(0, labour - phi_c * child_days)]
  x[, lost_harvest := harvest * (1 - (without / labour)^gamma)]
  best <- best_response(x$harvest, x$labour, x$without, (1 - subsidy) * wage, gamma)
  x[, `:=`(best_loss = best$loss, replaced = best$hired)]
  x[labour == 0, `:=`(lost_harvest = 0, best_loss = 0, replaced = 0)]
  x[]
}

# The household never uses more work than it did with the children.
best_response <- function(harvest, labour, without, wage, gamma) {
  wanted <- labour * (gamma * harvest / (labour * wage))^(1 / (1 - gamma))
  hired  <- pmin(pmax(wanted - without, 0), labour - without)
  after  <- without + hired
  list(hired = hired, loss = harvest * (1 - (after / labour)^gamma) + wage * hired)
}

household_costs <- function(x) {
  x[, `:=`(is_cash = type %in% "cash", is_food = type %in% "food")]
  x[, .(child_days   = sum(child_days),   teen_days    = sum(days_child_12_17),
        family_days  = sum(family_days),  hired_equal  = sum(hired_equal),
        labour       = sum(labour),       harvest      = sum(harvest),
        cost_child   = sum(cost_child),   cost_adult   = sum(cost_adult),
        lost_harvest = sum(lost_harvest), best_loss    = sum(best_loss),
        replaced     = sum(replaced),     all_sales    = sum(sales),
        cash_harvest = sum(is_cash * harvest),    food_harvest = sum(is_food * harvest),
        cash_sales   = sum(sales_cash),           cash_days    = sum(is_cash * child_days),
        cash_cost    = sum(is_cash * cost_child), food_cost    = sum(is_food * cost_child),
        wage = wage[1], w = w[1]), by = .(hh, round, village)]
}

# Totals for all farm households. Shares are parts of the harvest value or of the days,
# amounts are daily wages of a man for each household whose children work.
cost_totals <- function(d) {
  d[, c(child_share  = sum(w * child_days) / sum(w * family_days),
        cash_days    = sum(w * cash_days) / sum(w * child_days),
        cost_child   = sum(w * cost_child) / sum(w * harvest),
        cost_adult   = sum(w * cost_adult) / sum(w * harvest),
        lost_harvest = sum(w * lost_harvest) / sum(w * harvest),
        best_loss    = sum(w * best_loss) / sum(w * harvest),
        cash_cost    = sum(w * cash_cost) / sum(w * cash_harvest),
        food_cost    = sum(w * food_cost) / sum(w * food_harvest),
        need_lost    = sum(w * lost_harvest) / sum(w * (child_days > 0)),
        need_hire    = sum(w * cost_child) / sum(w * (child_days > 0)),
        need_best    = sum(w * best_loss) / sum(w * (child_days > 0)))]
}

# ------------------------------------------------------------------------------
# 5. Comparison of payments
# ------------------------------------------------------------------------------

# Every rule pays in proportion to something that an office can observe. "farms" has one
# row per household and round. Older children receive more in the rules by age: the ratio
# is the ratio of the days that children of the two age groups work.
age_ratio <- function(farms, w = farms$w) {
  younger <- sum(w * (farms$child_days - farms$teen_days)) / sum(w * farms$kids_5_11)
  older   <- sum(w * farms$teen_days) / sum(w * farms$kids_12_17)
  younger / older
}

payment_rules <- function(farms, w = farms$w) {
  by_age <- farms$kids_12_17 + age_ratio(farms, w) * farms$kids_5_11
  poor   <- !is.na(farms$fifth) & farms$fifth <= 2
  list("Higher price for cash crops"    = farms$cash_sales,
       "Higher price for all crops"     = farms$all_sales,
       "Same amount for each household" = as.numeric(farms$kids > 0),
       "Same amount for each child"     = farms$kids,
       "Amount by age of the child"     = by_age,
       "By age, poorest 40%"            = by_age * poor)
}

# Payment of every household if the rule costs "budget" in total.
pay_rule <- function(basis, budget, w) budget * basis / sum(w * basis)

# What a payment achieves for the households whose children work.
#   households  share of these households that receive at least their loss
#   covered     share of the days of children in households that receive at least it
#   met         share of all losses that the payment makes up for
judge <- function(pay, need, w, days) {
  enough <- pay >= need
  c(households = sum(w * (days > 0) * enough) / sum(w * (days > 0)),
    covered    = sum(w * days * enough) / sum(w * days),
    met        = sum(w * pmin(pay, need)) / sum(w * need))
}

# Value below which the share p of the weight lies.
w_quantile <- function(x, w, p) {
  o <- order(x)
  x[o][which(cumsum(w[o]) / sum(w) >= p)[1]]
}
