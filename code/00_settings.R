# ==============================================================================
# 00_settings.R
# Paths, packages and helper functions. Every other script starts by reading
# this file, so it does not have to be run on its own.
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)   # data handling
  library(fixest)       # regressions with fixed effects
})

options(width = 170, warn = 1)
setDTthreads(4)

# ------------------------------------------------------------------------------
# 1. Folders
# ------------------------------------------------------------------------------

if (!dir.exists("code")) stop("Please run the scripts from the main folder of the package.")

ROOT    <- normalizePath(".", "/")
CLEAN   <- file.path(ROOT, "data/clean")       # cleaned survey data
SPATIAL <- file.path(ROOT, "data/spatial")     # map layers
TABLES  <- file.path(ROOT, "output/tables")    # results
FIGURES <- file.path(ROOT, "output/figures")   # figures

# ------------------------------------------------------------------------------
# 2. Prices (World Bank, World Development Indicators)
# ------------------------------------------------------------------------------

UGX_PER_USD <- 3757.26                                        # exchange rate, 2024
CPI         <- c(`2019` = 176.05, `2020` = 181.88, `2024` = 216.91)   # 2010 = 100

# ------------------------------------------------------------------------------
# 3. Tables of results
# ------------------------------------------------------------------------------

read_result <- function(name) fread(file.path(TABLES, paste0(name, ".csv")))

save_result <- function(name, x) {
  fwrite(x, file.path(TABLES, paste0(name, ".csv")))
  invisible(x)
}

# ------------------------------------------------------------------------------
# 4. Small helpers
# ------------------------------------------------------------------------------

cap_at <- function(x, p = 0.99) pmin(x, quantile(x, p, na.rm = TRUE))

# Distance in km between two points given in degrees (flat-earth formula, exact
# enough for distances below 100 km near the equator).
distance_km <- function(lat1, lon1, lat2, lon2) {
  north <- (lat1 - lat2) * 110.57
  east  <- (lon1 - lon2) * 111.32 * cos(lat1 * pi / 180)
  sqrt(north^2 + east^2)
}

# Coefficients, standard errors and p-values of a regression as a table.
coefs <- function(model, pattern = ".") {
  ct   <- coeftable(model)
  keep <- grepl(pattern, rownames(ct))
  data.table(term = rownames(ct)[keep],
             b    = ct[keep, 1],
             se   = ct[keep, 2],
             p    = ct[keep, 4],
             n    = nobs(model))
}

# Averages the cells of a map within a radius (km) around each point.
#   points: table with lat and lon       cells: table with lat, lon and variables
mean_around <- function(points, cells, variables, radius) {
  box    <- radius / 100                       # search window in degrees
  cells  <- cells[order(lat)]
  result <- matrix(NA_real_, nrow(points), length(variables),
                   dimnames = list(NULL, variables))
  values <- as.matrix(cells[, ..variables])
  for (i in which(!is.na(points$lat))) {
    first <- findInterval(points$lat[i] - box, cells$lat) + 1
    last  <- findInterval(points$lat[i] + box, cells$lat)
    if (last < first) next
    row  <- first:last
    near <- row[distance_km(points$lat[i], points$lon[i],
                            cells$lat[row], cells$lon[row]) <= radius]
    if (length(near)) {
      result[i, ] <- colMeans(values[near, , drop = FALSE], na.rm = TRUE)
    }
  }
  as.data.table(result)
}

# ------------------------------------------------------------------------------
# 5. Crops
# ------------------------------------------------------------------------------

# Cash crops are grown mainly for sale (see the share of the harvest that is sold in
# the table of crops).
CROPS <- rbind(
  data.table(type = "cash",
             crop = c("Coffee", "Cotton", "Sugarcane", "Tobacco", "Tea, cocoa, vanilla",
                      "Sesame, sunflower, soya", "Rice")),
  data.table(type = "food",
             crop = c("Maize", "Beans and peas", "Cassava", "Banana", "Sweet potatoes",
                      "Irish potatoes", "Millet and sorghum", "Groundnuts")),
  data.table(type = "other", crop = "Vegetables, fruit, other"))
