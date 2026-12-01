# Figures for indicators/weather-and-extreme-events/drought.qmd.

REPO <- "drought"

fmt <- function(x, digits = 2) sprintf(paste0("%.", digits, "f"), x)

# ---- Figure 1: Palmer Drought Severity Index ---------------------------------

# Role order: the annual series is the one everything else is read against, the
# nine-year weighted average is the line EPA asks the reader to follow.
FIG1_KEYS <- c("annual", "nine_year")

# EPA draws the nine-year average as the thicker line, so width carries the
# distinction between the two series and colour only names them.
FIG1_STYLES <- list(annual    = list(symbol = "none", width = 1.2),
                    nine_year = list(symbol = "none", width = 3.5))

fig_1 <- function(d) {
  colours <- label_colours(d, "series", "series_label", FIG1_KEYS)
  colours <- colours[label_order(d, "series", "series_label", FIG1_KEYS)]
  keys    <- d$series[match(names(colours), d$series_label)]

  echarts_legend_chart(
    tidyr::pivot_wider(d, id_cols = year, names_from = series_label, values_from = value),
    colours, y_title = "Palmer Drought Severity Index",
    value_format = "v.toFixed(2)",
    x_min = 1890, x_max = max(d$year),
    styles = stats::setNames(FIG1_STYLES[keys], names(colours))
  )
}

fig_1_table <- function(d) {
  w <- tidyr::pivot_wider(
    d[c("year", "series_label", "value")],
    names_from = "series_label", values_from = "value"
  )
  w[-1] <- lapply(w[-1], fmt, digits = 3)
  names(w)[1] <- "Year"
  as.data.frame(w, check.names = FALSE)
}

# ---- Figure 2: five-year SPEI ------------------------------------------------

fig_2 <- function(d) {
  echarts_legend_chart(
    data.frame(year = d$year, `Five-year SPEI` = d$value, check.names = FALSE),
    c(`Five-year SPEI` = INDICATOR_PALETTE[["base"]]),
    y_title = "Five-year SPEI",
    value_format = "v.toFixed(2)",
    x_min = 1900, x_max = max(d$year),
    styles = list(`Five-year SPEI` = list(symbol = "none", width = 2.5))
  )
}

fig_2_table <- function(d) {
  data.frame(
    Year                   = d$year,
    `Five-year SPEI value` = fmt(d$value, 3),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# ---- Figure 3: change in five-year SPEI, by climate division -----------------

# EPA draws this as a choropleth of the 344 NOAA climate divisions. No
# climate-division geometry ships with any package this site depends on, and the
# site holds no data of its own, so the divisions are drawn as points on a value
# axis and grouped by state instead. Every division stays visible and nothing is
# averaged away.

# EPA's caption tells the reader that blue marks increased moisture and brown
# marks decreased moisture, so the two roles here are picked for hue rather than
# for their usual base/focus meaning: `base` is the palette's blue and `focus`
# its warmest slot.
FIG3_KEYS   <- c("wetter", "drier")
FIG3_LABELS <- c(wetter = "Increased moisture", drier = "Decreased moisture")

fig_3_plot <- function(d) {
  d$direction <- ifelse(d$value >= 0, "wetter", "drier")
  d$state     <- state.name[match(d$state, state.abb)]

  # States read wettest at the top down to driest at the bottom, so the western
  # block EPA's Key Points describe gathers at one end of the axis instead of
  # scattering through an alphabetical list.
  d$state <- factor(d$state, levels = names(sort(tapply(d$value, d$state, stats::median))))

  d$tooltip <- sprintf("%s, %s\n%s change in five-year SPEI",
                       d$division, d$state, fmt(d$value, 3))

  ggplot(d, aes(x = value, y = state)) +
    geom_vline(xintercept = 0, colour = CHART_GREY[["rule"]], linewidth = 0.4) +
    geom_point_interactive(
      aes(fill = direction, data_id = climate_division, tooltip = tooltip),
      shape = 21, size = 2.1, stroke = 0.35,
      colour = CHART_GREY[["surface"]], alpha = 0.9
    ) +
    scale_fill_manual(values = series_colours(FIG3_KEYS),
                      breaks = FIG3_KEYS, labels = FIG3_LABELS) +
    labs(x = "Change in five-year SPEI, 1900 to 2023", y = NULL) +
    theme_indicator() +
    theme(panel.grid.major.x = element_line(colour = CHART_GREY[["grid"]], linewidth = 0.4)) +
    legend_top()
}

fig_3 <- function(d) girafe_indicator(fig_3_plot(d), height = 8.6)

# Driest division first, which is the order the chart reads top to bottom.
fig_3_table <- function(d) {
  d <- d[order(d$value), ]
  data.frame(
    `Climate division`               = d$division,
    State                            = d$state,
    `Change in five-year SPEI value` = fmt(d$value, 3),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# ---- Figure 4: U.S. land area under drought ----------------------------------

FIG4_KEYS <- c("D0", "D1", "D2", "D3", "D4")

# Five ordered severity classes. INDICATOR_PALETTE is categorical, so giving
# each class its own role would draw an ordinal scale as five unrelated things;
# the fill scale interpolates across three named roles instead, which keeps
# every colour coming from common.R and still re-themes with it. Luminance falls
# monotonically from D0 to D4, so severity reads as darkness.
fig_4_colours <- function() {
  stats::setNames(
    grDevices::colorRampPalette(c(
      INDICATOR_PALETTE[["extra"]], INDICATOR_PALETTE[["focus"]], INDICATOR_PALETTE[["other"]]
    ))(length(FIG4_KEYS)),
    FIG4_KEYS
  )
}

fig_4 <- function(d) {
  labels  <- d$category_label[match(FIG4_KEYS, d$category)]
  colours <- stats::setNames(unname(fig_4_colours()), labels)

  # D0 is first, so it sits at the bottom of the stack.
  echarts_legend_chart(
    tidyr::pivot_wider(d[order(d$date), ], id_cols = date,
                       names_from = category_label, values_from = value),
    colours, y_title = "Percent of U.S. land area",
    value_format = "v.toFixed(2) + '%'",
    x = "date", x_type = "time", x_min = min(d$date), x_max = max(d$date), y_min = 0,
    styles = stats::setNames(
      rep(list(list(symbol = "none", width = 0, stacked_area = TRUE)), length(labels)), labels
    )
  )
}

fig_4_table <- function(d) {
  w <- tidyr::pivot_wider(
    d[c("date", "category_label", "value")],
    names_from = "category_label", values_from = "value"
  )
  w <- w[order(w$date), ]
  w[-1] <- lapply(w[-1], fmt, digits = 2)
  names(w)[1] <- "Date"
  as.data.frame(w, check.names = FALSE)
}
