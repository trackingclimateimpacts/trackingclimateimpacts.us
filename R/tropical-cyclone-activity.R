# Figures for indicators/weather-and-extreme-events/tropical-cyclone-activity.qmd.

REPO <- "tropical-cyclone-activity"

# ---- Figure 1: North Atlantic hurricane counts --------------------------------

# Role order: unadjusted is the raw count everything else is read against;
# adjusted is the corrected series EPA's own Key Points draws attention to;
# reaching_us is a peer count (same unit, smaller subset) shown alongside them.
FIG1_KEYS <- c("unadjusted", "adjusted", "reaching_us")

FIG1_LABELS <- c(
  unadjusted  = "Unadjusted",
  adjusted    = "Adjusted for missing early storms",
  reaching_us = "Reaching the United States"
)

fig_1 <- function(d) {
  wide <- stats::setNames(fig_1_table(d), c("year", unname(FIG1_LABELS[FIG1_KEYS])))
  echarts_legend_chart(
    wide, series_colours(FIG1_LABELS[FIG1_KEYS]),
    y_title = "Number of hurricanes (5-year smoothed average)",
    value_format = "v.toFixed(1) + ' hurricanes'",
    x_min = 1880, x_max = max(d$year), y_min = 0
  )
}

fig_1_table <- function(d) {
  w <- tidyr::pivot_wider(
    d[c("year", "series", "value")],
    names_from = "series", values_from = "value"
  )
  w <- w[c("year", FIG1_KEYS)]
  names(w) <- c("Year", unname(FIG1_LABELS[FIG1_KEYS]))
  as.data.frame(w, check.names = FALSE)
}

# ---- Figure 2: Accumulated Cyclone Energy Index --------------------------------

# 100 is EPA's own published baseline, not a value chosen for chart tidiness:
# the ACE Index is defined "on a scale where 100 equals the median value ...
# over a base period from 1951 to 2020" (see narrative.qmd, About the
# Indicator).
ACE_MEDIAN_BASELINE <- 100

FIG2_LABELS <- c(ace = "ACE Index", median = "1951-2020 median")

# The median is drawn as its own dashed series so it appears in the legend and
# the hover box alongside each year's value.
fig_2 <- function(d) {
  wide <- stats::setNames(
    data.frame(d$year, d$value, ACE_MEDIAN_BASELINE),
    c("year", unname(FIG2_LABELS))
  )
  echarts_legend_chart(
    wide,
    stats::setNames(c(INDICATOR_PALETTE[["focus"]], CHART_GREY[["rule"]]), unname(FIG2_LABELS)),
    y_title = "ACE Index (% of 1951-2020 median)",
    value_format = "Math.round(v) + '%'",
    x_min = 1950, x_max = max(d$year), x_interval = 10,
    styles = stats::setNames(list(NULL, list(symbol = "none", type = "dashed")), unname(FIG2_LABELS))
  )
}

fig_2_table <- function(d) {
  data.frame(
    Year = d$year,
    "ACE Index (% of 1951-2020 median)" = d$value,
    check.names = FALSE
  )
}

# ---- Figure 3: sea surface temperature and Power Dissipation Index ------------

# Two series measured in different units shown for comparison, not two peer
# series in the same unit: small multiples (one panel per series, its own free
# y scale) rather than a dual-axis chart, which would need an arbitrary affine
# rescaling between °F and the PDI's own units to overlay them on one axis.
FIG3_KEYS <- c("sst", "pdi")

FIG3_PANEL_LABELS <- c(
  sst = "Smoothed sea surface temperature (°F)",
  pdi = "Smoothed Power Dissipation Index"
)

fig_3 <- function(d) {
  d$series_label <- unname(FIG3_PANEL_LABELS[d$series])
  colours <- label_colours(d, "series", "series_label", FIG3_KEYS)

  series <- lapply(seq_along(FIG3_KEYS), function(i) {
    rows <- d[d$series == FIG3_KEYS[i], ]
    rows <- rows[order(rows$year), ]
    list(
      name = names(colours)[i], x = rows$year, y = rows$value, panel = i,
      colour = colours[[i]], digits = 2,
      suffix = if (FIG3_KEYS[i] == "sst") paste0(intToUtf8(0x00B0), "F") else ""
    )
  })

  # The legend carries the full names; the full sea surface title is taller
  # than its panel and runs into the one below.
  echarts_panel_chart(series, c(paste0("Sea surface temp. (", intToUtf8(0x00B0), "F)"),
                                "Power Dissipation Index"))
}

fig_3_table <- function(d) {
  w <- tidyr::pivot_wider(
    d[c("year", "series", "value")],
    names_from = "series", values_from = "value"
  )
  data.frame(
    Year = w$year,
    "Sea surface temperature (°F)" = w$sst,
    "Power Dissipation Index" = w$pdi,
    check.names = FALSE
  )
}
