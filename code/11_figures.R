# ==============================================================================
# 11_figures.R
# Figures of the paper, saved as PDF and as PNG (400 dpi). Maps show averages of
# all households or villages within 25 km and never the position of a single one.
# ==============================================================================

source("code/00_settings.R")
suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(sf)
})

# ------------------------------------------------------------------------------
# 1. Common style
# ------------------------------------------------------------------------------

NAVY   <- "#1F4E79"
TEAL   <- "#1B8A7A"
PURPLE <- "#5B4A9C"
GREY   <- "#6B7785"
LINE   <- "#AEB8C2"

style <- theme_minimal(base_size = 10, base_family = "sans") +
  theme(panel.background  = element_rect(fill = "#F5F7FA", colour = NA),
        panel.border      = element_rect(fill = NA, colour = LINE, linewidth = 0.45),
        panel.grid.major  = element_line(colour = "white", linewidth = 0.5),
        panel.grid.minor  = element_blank(),
        axis.ticks        = element_line(colour = LINE, linewidth = 0.3),
        axis.title        = element_text(size = 9.5),
        axis.text         = element_text(size = 9, colour = "grey20"),
        strip.background  = element_rect(fill = "#E2E9F1", colour = LINE, linewidth = 0.45),
        strip.text        = element_text(face = "bold", size = 9.5, margin = margin(4, 4, 4, 4)),
        legend.position   = "bottom",
        legend.title      = element_blank(),
        legend.key.width  = unit(1.4, "lines"),
        legend.key.height = unit(0.95, "lines"),
        legend.box.spacing = unit(3, "pt"),
        legend.margin     = margin(0, 0, 0, 0),
        legend.text       = element_text(size = 9),
        plot.margin       = margin(4, 8, 4, 4))

two_line_legend <- guide_legend(nrow = 2)

save_figure <- function(plot, name, width, height) {
  ggsave(file.path(FIGURES, paste0(name, ".pdf")), plot, width = width, height = height,
         device = cairo_pdf)
  ggsave(file.path(FIGURES, paste0(name, ".png")), plot, width = width, height = height,
         dpi = 400, bg = "white")
}

# ------------------------------------------------------------------------------
# 2. Figure 1: who works, by age and by crop
# ------------------------------------------------------------------------------

work <- read_result("child_work_age")[who != "all" & age_group != "all"]
work[, `:=`(age_group = factor(sub("-", "–", age_group), sub("-", "–", unique(age_group))),
            who = fifelse(who == "boys", "Boys", "Girls"),
            panel = "A. Children who work on the farm")]

left <- ggplot(work, aes(age_group, 100 * worked, colour = who, shape = who, group = who)) +
  geom_line(aes(linetype = who), linewidth = 0.6) +
  geom_errorbar(aes(ymin = 100 * pmax(0, worked - 1.96 * se),
                    ymax = 100 * (worked + 1.96 * se)), width = 0.12, linewidth = 0.4) +
  geom_point(size = 2.2) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c(Boys = NAVY, Girls = TEAL)) +
  scale_y_continuous(limits = c(0, 85), breaks = seq(0, 80, 20), expand = c(0, 0)) +
  labs(x = "Age", y = "Share of children (%)") +
  style

crops <- read_result("crop_table")[level == "crop"]
crops[, group := c(cash = "Cash crops", food = "Food crops", other = "Other")[type]]
crops <- crops[order(-type, child_share)]
crops <- rbind(crops[type == "other"], crops[type == "food"], crops[type == "cash"])
crops[, crop := factor(crop, crop)]
bars <- melt(crops[, .(crop, group, Children = child_share, Women = women_share,
                       Men = 1 - child_share - women_share)], id.vars = c("crop", "group"))
bars[, `:=`(variable = factor(variable, c("Men", "Women", "Children")),
            panel = "B. Family days on each crop")]

right <- ggplot(bars, aes(100 * value, crop, fill = variable)) +
  geom_col(width = 0.72) +
  geom_text(data = bars[variable == "Children"],
            aes(x = 100 * value / 2, label = round(100 * value)), colour = "white", size = 2.8) +
  geom_hline(yintercept = c(1.5, 9.5), colour = "grey35", linewidth = 0.35, linetype = "22") +
  facet_wrap(~panel) +
  scale_fill_manual(values = c(Children = NAVY, Women = "#7FB3AA", Men = "#C9D2DC"),
                    breaks = c("Children", "Women", "Men")) +
  scale_x_continuous(expand = c(0, 0), limits = c(0, 100.01), breaks = seq(0, 100, 25)) +
  labs(x = "Share of days (%)", y = NULL) +
  style + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 8.5))

save_figure(left + right + plot_layout(widths = c(1.05, 1)), "fig1_who_works", 7.6, 4.1)

# ------------------------------------------------------------------------------
# 3. Figure 2: amount per household and payment rules
# ------------------------------------------------------------------------------

GRANT <- 12 * 25000 / UGX_PER_USD                        # Senior Citizens Grant, one year
spread <- melt(read_result("transfer_spread")[, .(position,
                 `Wage benchmark` = hire, `Lost harvest` = lost)], id.vars = "position")
spread[, panel := "A. Loss per household and year"]
amount_plot <- ggplot(spread, aes(100 * position, value, colour = variable, linetype = variable)) +
  geom_hline(yintercept = GRANT, colour = GREY, linewidth = 0.5, linetype = "12") +
  annotate("text", x = 7, y = GRANT + 9, label = "Senior Citizens Grant", hjust = 0, size = 3,
           colour = "grey20") +
  geom_line(linewidth = 0.9) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c(NAVY, TEAL)) +
  scale_linetype_manual(values = c("solid", "42")) +
  scale_x_continuous(expand = c(0, 0), limits = c(5, 90), breaks = c(10, 25, 50, 75, 90)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 250), breaks = seq(0, 250, 50)) +
  labs(x = "Percentile of households whose children work", y = "USD (prices of 2024)") +
  style + theme(plot.margin = margin(4, 12, 4, 4)) +
  guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))

SHOWN <- c("Amount by age of the child"     = "Per child, by age",
           "Same amount for each child"     = "Per child",
           "Same amount for each household" = "Per household",
           "Higher price for cash crops"    = "Price of cash crops",
           "Higher price for all crops"     = "Price of all crops")
curve <- read_result("transfer_curve")[rule %in% names(SHOWN)]
curve[, `:=`(rule = factor(SHOWN[rule], SHOWN), panel = "B. Share of the lost harvest made up for")]
rule_plot <- ggplot(curve, aes(100 * budget, 100 * met, colour = rule, linetype = rule)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c(NAVY, "#4F8FC4", GREY, TEAL, PURPLE)) +
  scale_linetype_manual(values = c("solid", "42", "12", "solid", "42")) +
  scale_x_continuous(expand = c(0, 0), limits = c(0, 10), breaks = seq(0, 10, 2.5)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(x = "Total cost (% of the harvest)", y = "Losses made up for (%)") +
  style + theme(plot.margin = margin(4, 10, 4, 4)) +
  guides(colour = guide_legend(nrow = 3), linetype = guide_legend(nrow = 3))

save_figure(amount_plot + rule_plot, "fig2_transfers", 7.6, 3.9)

# ------------------------------------------------------------------------------
# 4. Figure 3: school calendar
# ------------------------------------------------------------------------------

# Panel A: farm work by month of interview, months with at least 20 areas.
months <- read_result("calendar_months")[areas >= 20]
months[, time := (year - 2019) * 12 + month]
months[, who := fifelse(group == "child", "Children 6–17", "Adults 25–55")]
steps  <- sort(unique(months$time))
months[, x := match(time, steps) + (time >= 19) * 0.6]       # gap: no fieldwork April to June
months[, panel := "A. Farm work, last 7 days (2019/20)"]
gap    <- max(months[time < 19, x])
ticks  <- unique(months[, .(x, label = paste0(month.abb[month], "\n", year))])
shades <- data.table(xmin = c(2.5, gap + 0.8), xmax = c(4.5, max(months$x) + 0.45),
                     label = c("Holiday", "Closed"))

month_plot <- ggplot(months, aes(x, 100 * farm, colour = who, shape = who)) +
  geom_rect(data = shades, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 68),
            inherit.aes = FALSE, fill = c("#DCE6F0", "#C9D8E8"), alpha = 0.8) +
  geom_text(data = rbind(shades[, .(x = (xmin + xmax) / 2, label)],
                         data.table(x = c(1.5, (4.5 + gap + 0.8) / 2), label = "Term")),
            aes(x, 64.5, label = label), inherit.aes = FALSE, size = 3, colour = "grey20") +
  geom_line(aes(group = paste(who, x > gap)), linewidth = 0.6) +
  geom_errorbar(aes(ymin = 100 * (farm - 1.96 * se), ymax = 100 * (farm + 1.96 * se)),
                width = 0.12, linewidth = 0.4) +
  geom_point(size = 2) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c("Children 6–17" = NAVY, "Adults 25–55" = GREY),
                      breaks = c("Children 6–17", "Adults 25–55")) +
  scale_shape_manual(values = c("Children 6–17" = 16, "Adults 25–55" = 17),
                     breaks = c("Children 6–17", "Adults 25–55")) +
  scale_x_continuous(breaks = ticks$x, labels = sub("\n20", "\n", ticks$label),
                     expand = c(0, 0), limits = c(0.55, max(months$x) + 0.45)) +
  scale_y_continuous(limits = c(0, 68), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  labs(x = NULL, y = "Share of persons (%)") +
  style + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8))

# Panel B: holiday minus term, children relative to adults of the same household.
ROUNDS <- c("round 2010" = "2010/11", "round 2011" = "2011/12", "round 2013" = "2013/14",
            "round 2015" = "2015/16", "round 2018" = "2018/19", "round 2019" = "2019/20")
effects <- read_result("panel_calendar")[spec %in% names(ROUNDS)]
effects <- effects[, .(label = ROUNDS[spec], survey = "Panel survey", b, se)]
national <- read_result("calendar")[spec == "child minus adult" & term == "child:holiday"]
effects <- rbind(effects, national[, .(label = "2019/20 ", survey = "Household survey", b, se)])
effects[, `:=`(label = factor(label, rev(label)),
               panel = "B. Holiday effect, children – adults")]

effect_plot <- ggplot(effects, aes(100 * b, label, colour = survey, shape = survey)) +
  geom_vline(xintercept = 0, colour = GREY, linewidth = 0.4) +
  geom_errorbar(aes(xmin = 100 * (b - 1.96 * se), xmax = 100 * (b + 1.96 * se)),
                orientation = "y", width = 0.18, linewidth = 0.5) +
  geom_point(size = 2.4) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c("Panel survey" = TEAL, "Household survey" = NAVY)) +
  scale_shape_manual(values = c("Panel survey" = 16, "Household survey" = 15)) +
  scale_x_continuous(limits = c(-10, 40), breaks = seq(-10, 40, 10), expand = c(0, 0)) +
  labs(x = "Percentage points", y = NULL) +
  style

save_figure(month_plot + effect_plot + plot_layout(widths = c(1.35, 1)), "fig3_calendar", 7.6, 3.5)

# ------------------------------------------------------------------------------
# 5. Figure A2: delay in school at which the work costs more than it is worth
# ------------------------------------------------------------------------------

three_line_legend <- guide_legend(nrow = 3)
lines <- melt(read_result("breakeven_curve")[, .(rate,
                `Break-even delay, pay of a child` = delay,
                `Break-even delay, harvest lost` = delay_harvest)], id.vars = "rate")
lines[, panel := "Break-even delay in school"]
gap <- read_result("panel_siblings")[spec == "term weeks" & y == "school_years"]
gap <- gap[, .(b = -b, lo = -b - 1.96 * se, hi = -b + 1.96 * se, who = "Gap between siblings")]

delay_plot <- ggplot(lines) +
  geom_rect(data = gap, aes(xmin = 2, xmax = 15, ymin = lo, ymax = hi), fill = PURPLE,
            alpha = 0.14) +
  geom_hline(data = gap, aes(yintercept = b, colour = who, linetype = who), linewidth = 0.6) +
  geom_line(aes(100 * rate, value, colour = variable, linetype = variable), linewidth = 0.9) +
  facet_wrap(~panel) +
  scale_colour_manual(values = c("Break-even delay, pay of a child" = NAVY,
                                 "Break-even delay, harvest lost" = TEAL,
                                 "Gap between siblings" = PURPLE)) +
  scale_linetype_manual(values = c("Break-even delay, pay of a child" = "solid",
                                   "Break-even delay, harvest lost" = "42",
                                   "Gap between siblings" = "12")) +
  scale_x_continuous(expand = c(0, 0), limits = c(2, 15), breaks = seq(3, 15, 3)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 3.5), breaks = seq(0, 3, 1)) +
  labs(x = "Discount rate (%)", y = "School years") +
  style + guides(colour = three_line_legend, linetype = three_line_legend)

save_figure(delay_plot, "figA2_delay", 4.2, 3.8)

# ------------------------------------------------------------------------------
# 6. Figure A1: cash crops and schooling across Uganda
# ------------------------------------------------------------------------------

suppressWarnings(
  regions <- st_make_valid(st_read(file.path(SPATIAL, "uganda_regions.geojson"), quiet = TRUE)))
regions <- st_transform(regions, 4326)

inside <- function(x) {
  points <- st_as_sf(x, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  x[lengths(st_intersects(points, regions)) > 0]
}
growing <- fread(file.path(SPATIAL, "crop_growing.csv"))
setnames(growing, c("Any cash crop"), "cash_share")
survey_map <- inside(growing)

# Attendance of rural children: average of all villages within 25 km of a grid cell.
school_map <- inside(fread(file.path(SPATIAL, "school_attendance.csv")))

map_style <- theme_minimal(base_size = 10) +
  theme(panel.border = element_rect(fill = NA, colour = LINE),
        panel.background = element_rect(fill = "#EEF2F6", colour = NA),
        panel.grid = element_blank(),
        strip.background = element_rect(fill = "#E2E9F1", colour = LINE, linewidth = 0.45),
        strip.text = element_text(face = "bold", size = 9.5, margin = margin(4, 4, 4, 4)),
        legend.position = "bottom", legend.box.spacing = unit(32, "pt"),
        legend.key.width = unit(1.6, "lines"),
        legend.key.height = unit(0.5, "lines"),
        legend.title = element_text(size = 9, margin = margin(r = 12)),
        axis.text = element_text(size = 8), plot.margin = margin(3, 5, 3, 3))

# Cells beyond the ends of the colour scale take the colour of the end, and the label
# of the end says so ("80+", "<40").
draw_map <- function(cells, value, title, legend, bottom, top) {
  steps <- seq(100 * bottom, 100 * top, 20)
  names <- as.character(steps)
  if (cells[, max(get(value))] > top)    names[length(names)] <- paste0(names[length(names)], "+")
  if (cells[, min(get(value))] < bottom) names[1] <- paste0("<", names[1])
  cells <- copy(cells)[, `:=`(shown = pmin(pmax(get(value), bottom), top), panel = title)]
  ggplot() +
    geom_tile(data = cells, aes(lon, lat, fill = 100 * shown, colour = 100 * shown),
              linewidth = 0.1) +
    geom_sf(data = regions, fill = NA, colour = "grey35", linewidth = 0.35) +
    facet_wrap(~panel) +
    scale_fill_viridis_c(option = "mako", direction = -1, begin = 0.25, end = 1, name = legend,
                         limits = c(100 * bottom, 100 * top), breaks = steps, labels = names) +
    scale_colour_viridis_c(option = "mako", direction = -1, begin = 0.25, end = 1,
                           limits = c(100 * bottom, 100 * top), guide = "none") +
    coord_sf(xlim = c(29.5, 35.1), ylim = c(-1.55, 4.3), expand = FALSE, clip = "off") +
    scale_x_continuous(breaks = c(30, 32, 34)) +
    scale_y_continuous(breaks = c(0, 2, 4)) +
    labs(x = NULL, y = NULL) + map_style
}

crop_plot   <- draw_map(survey_map, "cash_share", "A. Households that grow cash crops",
                        "% of households", 0, 0.8)
school_plot <- draw_map(school_map, "attend", "B. Rural children in school",
                        "% of children aged 6–17", 0.4, 1)

# One scale bar (200 km) and one north arrow below the first map.
KM200 <- 200 / 111.32
scale_and_north <- list(
  annotate("segment", x = 29.7, xend = 29.7 + KM200, y = -2.08, yend = -2.08, linewidth = 1),
  annotate("text", x = c(29.7, 29.7 + KM200), y = -2.33, label = c("0", "200 km"), size = 2.7),
  annotate("segment", x = 34.7, xend = 34.7, y = -2.4, yend = -1.95, linewidth = 0.6,
           arrow = arrow(length = unit(5, "pt"), type = "closed")),
  annotate("text", x = 34.45, y = -2.2, label = "N", size = 3.2, fontface = "bold"))

save_figure(crop_plot + scale_and_north + school_plot, "figA1_maps", 7.4, 4.9)
cat("Figures:", paste(list.files(FIGURES, "pdf$"), collapse = ", "), "\n")
