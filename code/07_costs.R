# ==============================================================================
# 07_costs.R
# The value of a year of a child's farm work and the number of school years at which
# the work costs more than it is worth.
#   Output: child_year, breakeven, breakeven_curve
# ==============================================================================

source("code/00_settings.R")

# ------------------------------------------------------------------------------
# 1. Value of a year of work of one child, in prices of 2024
# ------------------------------------------------------------------------------

phi       <- read_result("relative_value")[source == "wages" & spec == "village" &
                                             parameter == "phi_c", b]
wages     <- read_result("day_wages")[round == 2019]
days      <- read_result("child_work_age")[who == "all" & age_group == "all", days]
returns   <- read_result("returns")[sample == "rural"]
schooling <- read_result("school_cost")$median
totals    <- read_result("cost_total")
to_harvest <- totals[measure == "lost_harvest", est] / totals[measure == "cost_child", est]

inflation <- CPI[["2024"]] / mean(CPI[c("2019", "2020")])
day_wage  <- wages[, median(day_wage)] * inflation
earnings  <- returns$wage * inflation * 2000             # 2,000 hours of work a year

year <- data.table(
  days        = days,
  day_wage    = day_wage,
  value       = days * phi * day_wage,                   # at the pay of a child
  value_adult = days * day_wage,                         # an adult for every day
  value_harvest = days * phi * day_wage * to_harvest,    # what the work adds to the harvest
  earnings    = earnings,
  return      = returns$b,
  school_cost = schooling * inflation)
year[, `:=`(value_usd = value / UGX_PER_USD, value_adult_usd = value_adult / UGX_PER_USD,
            value_harvest_usd = value_harvest / UGX_PER_USD,
            share_school_cost = value / school_cost)]
save_result("child_year", year)
print(t(year))

# ------------------------------------------------------------------------------
# 2. Break-even delay in school
# ------------------------------------------------------------------------------

# Gain: the value of farm work every year from age 7 to 17 (years 0 to 10).
# Loss: lower earnings from age 18 to 60 (years 11 to 53) for each school year lost.
# The break-even delay is the number of school years at which both are equal.
breakeven_delay <- function(rate, value, loss_per_year) {
  gain <- value * sum((1 + rate)^-(0:10))
  loss <- loss_per_year * sum((1 + rate)^-(11:53))
  gain / loss
}
delay <- function(rates, value, loss) {
  vapply(rates, breakeven_delay, 0, value = value, loss_per_year = loss)
}
loss <- year$return * year$earnings

rates <- c(0.03, 0.05, 0.08, 0.10, 0.12, 0.15)
save_result("breakeven", data.table(
  rate        = rates,
  delay       = delay(rates, year$value, loss),
  delay_adult = delay(rates, year$value_adult, loss),
  delay_harvest = delay(rates, year$value_harvest, loss),
  delay_half  = delay(rates, year$value, loss / 2))) |> print()

rates <- seq(0.02, 0.15, 0.005)
save_result("breakeven_curve", data.table(rate = rates,
  delay       = delay(rates, year$value, loss),
  delay_harvest = delay(rates, year$value_harvest, loss)))
