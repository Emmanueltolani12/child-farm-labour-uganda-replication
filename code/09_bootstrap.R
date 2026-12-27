# ==============================================================================
# 09_bootstrap.R
# Confidence intervals for the losses, the amounts and the payment rules.
#   Each draw takes villages with replacement and repeats every step: the equations for
#   pay and harvest, the wages by region, the value of the work on each plot, the losses
#   of each household and the comparison of the payments.
#   Output: intervals          value on the full sample and 95% interval
# ==============================================================================

source("code/00_settings.R")
source("code/00_model.R")
library(parallel)

DRAWS <- 999
CORES <- max(1, min(6, detectCores() - 4))

# ------------------------------------------------------------------------------
# 1. Data
# ------------------------------------------------------------------------------

homes <- read_homes()
hired <- read_hired(homes)[, .(village, place, time, round, region, y, men, women, child, pay_total)]
plots <- read_plots(homes)
farms <- fread(file.path(CLEAN, "transfer_households.csv"))[
  , .(hh, weight, kids, kids_5_11, kids_12_17, fifth, year_consumption, national_wage)]
value <- read_result("relative_value")
start_of <- function(src, s, n) value[source == src & spec == s, c(if (src == "wages") 1, b)][1:n]
START_PAY     <- start_of("wages", "village", 3)
START_HARVEST <- start_of("harvest", "household", 4)

# ------------------------------------------------------------------------------
# 2. All results for one sample of villages
# ------------------------------------------------------------------------------

# "times" says how often each village is in the sample.
all_results <- function(times) {
  often    <- function(village) times[match(village, as.integer(names(times)))]
  copies   <- function(d) d[rep(seq_len(nrow(d)), often(d$village))]
  sample_h <- copies(hired)
  sample_p <- copies(plots[value > 0 & !is.na(acres)])

  pay     <- fit_relative_value(sample_h[!is.na(place)], c("time", "place"), gamma = 1,
                                errors = FALSE, start = START_PAY)
  harvest <- fit_relative_value(sample_p, c("crop_time", "hh_time"), "log_acres",
                                errors = FALSE, start = START_HARVEST)
  wages   <- man_wages(sample_h, pay)
  day     <- usd_per_day(wages)

  h <- household_costs(value_plots(plots[!is.na(w)], wages, pay, harvest))
  h <- merge(h, farms, by = "hh")
  h[, w := w * often(village)]
  h <- h[w > 0]
  totals <- cost_totals(h)
  needs  <- totals[c("need_lost", "need_hire", "need_best")] * day
  last   <- h[round == 2019, c(lost = sum(weight * often(village) * lost_harvest),
                               hire = sum(weight * often(village) * cost_child)) * day / 1e6]

  basis <- payment_rules(h)
  losses <- c(lost = "lost_harvest", hire = "cost_child", best = "best_loss")
  rules <- unlist(lapply(losses, function(loss) {
    budget <- sum(h$w * h[[loss]])
    x <- sapply(basis, function(b) judge(pay_rule(b, budget, h$w), h[[loss]], h$w, h$child_days))
    gap <- function(a, b) x[c("covered", "met"), a] - x[c("covered", "met"), b]
    c(setNames(as.vector(x), paste(rep(colnames(x), each = 3), rownames(x), sep = ": ")),
      "age minus child" = gap("Amount by age of the child", "Same amount for each child"),
      "child minus cash price" = gap("Same amount for each child", "Higher price for cash crops"),
      "child minus crop price" = gap("Same amount for each child", "Higher price for all crops"))
  }))
  c(pay_child = pay[["phi_c"]], harvest_child = harvest[["phi_c"]], gamma = harvest[["gamma"]],
    totals[c("child_share", "cash_days", "cost_child", "cost_adult", "lost_harvest", "best_loss",
             "cash_cost", "food_cost")], needs, setNames(last, c("million_lost", "million_hire")),
    day = day, rules)
}

# ------------------------------------------------------------------------------
# 3. Bootstrap
# ------------------------------------------------------------------------------

villages <- sort(unique(c(plots$village, hired$village)))
once     <- setNames(rep(1, length(villages)), villages)
estimate <- all_results(once)

# The full sample must give the results of script 08.
need <- read_result("transfer_need")
stopifnot(abs(estimate[["need_lost"]] / need[amount == "lost", mean] - 1) < 1e-4,
          abs(estimate[["need_hire"]] / need[amount == "hire", mean] - 1) < 1e-4)

set.seed(3)
samples <- lapply(seq_len(DRAWS), function(i) {
  table(factor(sample(villages, replace = TRUE), levels = villages))
})
samples <- lapply(samples, function(x) setNames(as.numeric(x), names(x)))

cluster <- makeCluster(CORES)
clusterEvalQ(cluster, {
  source("code/00_settings.R")
  source("code/00_model.R")
  setDTthreads(1)
  setFixest_nthreads(1)
}) |> invisible()
clusterExport(cluster, c("hired", "plots", "farms", "START_PAY", "START_HARVEST", "all_results"))
clusterEvalQ(cluster, { setalloccol(hired); setalloccol(plots); setalloccol(farms); NULL }) |>
  invisible()
draws <- parLapplyLB(cluster, samples, function(x) all_results(x), chunk.size = 5)
stopCluster(cluster)

draws <- do.call(rbind, draws)
save_result("intervals", data.table(
  measure = colnames(draws), est = estimate,
  lo = apply(draws, 2, quantile, 0.025), hi = apply(draws, 2, quantile, 0.975),
  se = apply(draws, 2, sd), draws = colSums(!is.na(draws))))
print(read_result("intervals")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)],
      nrows = 100)
