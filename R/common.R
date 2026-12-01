# Helpers shared by every page. Each indicator .qmd sources this first, then
# its own R/<slug>.R.

suppressPackageStartupMessages({
  library(ggplot2)
  library(ggiraph)
})

# ---- Reading data from the indicator repositories ----------------------------

#' Build the raw.githubusercontent.com URL for a file in an indicator
#' repository's data/ directory.
indicator_url <- function(repo, file) {
  sprintf(
    "https://raw.githubusercontent.com/trackingclimateimpacts/%s/main/data/%s",
    repo, file
  )
}

#' Read one of an indicator repository's generated datasets.
#'
#' Values are stored as text upstream so the source file's precision survives
#' byte for byte. This is where they become numeric, once, for plotting. Rows
#' carrying a suppression flag get NA, which is what makes a chart draw a gap
#' instead of a zero.
read_indicator <- function(repo, file) {
  d <- readr::read_csv(
    indicator_url(repo, file),
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), progress = FALSE
  )
  d$value <- suppressWarnings(as.numeric(d$value))
  if ("year" %in% names(d)) d$year <- as.integer(d$year)
  if ("date" %in% names(d)) d$date <- as.Date(d$date)
  d
}

#' Read an indicator repository's data dictionary.
read_meta <- function(repo) {
  yaml::read_yaml(indicator_url(repo, "meta.yml"))
}

#' Pull one dataset's entry out of an already-read meta.yml, by filename.
meta_for <- function(meta, file) {
  hit <- Filter(function(d) identical(d$file, file), meta$datasets)
  if (length(hit) != 1L) stop("No meta.yml entry for ", file, call. = FALSE)
  hit[[1]]
}

#' The bold title and source line printed above a figure, from meta.yml.
#' `ref` is the reference number(s) EPA attaches to the data source, if any; it
#' is rendered as the same anchor-linked marker the page prose uses. `number`
#' replaces the figure number in meta.yml's title, for a page that orders its
#' figures differently from EPA's.
figure_caption <- function(meta, file, ref = NULL, number = NULL) {
  m <- meta_for(meta, file)
  if (!is.null(number)) {
    m$figure_title <- sub("^Figure [0-9]+[.]", sprintf("Figure %d.", number), m$figure_title)
  }
  marker <- if (is.null(ref)) "" else
    sprintf("^%s^", paste(sprintf("[%d](#ref-%d)", ref, ref), collapse = ","))
  knitr::asis_output(sprintf(
    "**%s**\n\nData source: %s%s <br> Web update: %s\n",
    m$figure_title, m$data_source, marker, m$web_update
  ))
}

#' The link to an indicator's technical documentation PDF, from meta.yml.
technical_documentation_link <- function(meta) {
  knitr::asis_output(sprintf(
    "- [Download related technical information (PDF)](%s)\n",
    meta$indicator$technical_documentation
  ))
}

# ---- Chart colours -----------------------------------------------------------

# The categorical palette: ltc's `expevo`, lifted out of its published order
# into the role order named below. Of the 31 palettes ltc ships, expevo is the
# one that carries a blue, an orange, a teal and a plum at once with no
# near-white slot, so it is the only one that fills all four roles a chart here
# needs. The two spare slots are what a fifth or sixth series would draw in.
INDICATOR_PALETTE <- stats::setNames(
  ltc::ltc("expevo")[c(5, 1, 3, 4, 2, 6)],
  c(
    "base",     # the series everything else is read against
    "focus",    # the series most worth the reader's attention
    "compare",  # a peer series read alongside the baseline
    "other",    # a category that is not a peer of the others
    "extra",    # a fifth series, when a chart has one
    "neutral"   # a series deliberately pushed into the background
  )
)

# A palette that lost slots would index to NA and draw in ggplot's
# missing-value grey without complaint.
stopifnot(
  "ltc's expevo palette no longer has six slots" =
    length(INDICATOR_PALETTE) == 6L && !anyNA(INDICATOR_PALETTE)
)

# Everything that is not a data series: gridlines, axis furniture, annotations.
CHART_GREY <- c(
  ink        = "#1e1e1e",  # facet strip text, tooltip background
  text       = "#464646",  # axis titles, tick labels, the x axis line
  annotation = "#6b6b66",  # in-panel notes
  rule       = "#9a9a94",  # reference and breakpoint lines
  grid       = "#dcdcd7",  # major gridlines
  surface    = "#ffffff"   # marker rings, drawn over the page background
)

#' Assign a figure's series keys to palette slots, in the order given.
#'
#' Errors on more keys than slots rather than recycling: an unmapped series
#' would otherwise draw in ggplot's missing-value grey with no warning.
series_colours <- function(keys) {
  if (length(keys) > length(INDICATOR_PALETTE)) {
    stop(
      "INDICATOR_PALETTE has ", length(INDICATOR_PALETTE), " slots but ",
      length(keys), " series keys were given.",
      call. = FALSE
    )
  }
  stats::setNames(unname(INDICATOR_PALETTE[seq_along(keys)]), keys)
}

#' The same mapping, re-keyed to the label column a legend displays.
#'
#' `keys` fixes which slot each series draws in; `label_order()` fixes the order
#' the legend reads in. They are the same vector on every page but Lyme, whose
#' four case-definition eras are deliberately not coloured chronologically.
label_colours <- function(d, key_col, label_col, keys) {
  stats::setNames(
    unname(series_colours(keys)),
    d[[label_col]][match(keys, d[[key_col]])]
  )
}

label_order <- function(d, key_col, label_col, order) {
  d[[label_col]][match(order, d[[key_col]])]
}

# ---- Chart styling -----------------------------------------------------------

# Font family is left as the theme default: SVG text metrics are resolved at
# build time, so pinning a family that is not installed everywhere makes the
# same chart render differently on a different machine.
theme_indicator <- function(base_size = 13) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = CHART_GREY[["grid"]], linewidth = 0.4),
      axis.title         = element_text(colour = CHART_GREY[["text"]], size = rel(0.9)),
      axis.text          = element_text(colour = CHART_GREY[["text"]]),
      axis.line.x        = element_line(colour = CHART_GREY[["text"]], linewidth = 0.4),
      plot.title         = element_blank(),   # the caption block carries the title
      plot.margin        = margin(4, 4, 4, 4),
      strip.text         = element_text(colour = CHART_GREY[["ink"]], face = "bold",
                                        hjust = 0, size = rel(0.95)),
      legend.position    = "none"             # each figure sets its own legend
    )
}

legend_top <- function() {
  theme(
    legend.position      = "top",
    legend.title         = element_blank(),
    legend.justification = "left",
    legend.margin        = margin(0, 0, 6, 0),
    legend.text          = element_text(size = rel(0.85)),
    legend.key.width     = unit(1.4, "lines")
  )
}

# ---- Interactive output ------------------------------------------------------

GIRAFE_OPTS <- list(
  opts_hover(css = "stroke-width:3.5;"),
  opts_hover_inv(css = "opacity:0.3;"),
  opts_tooltip(css = paste0(
    "background:", CHART_GREY[["ink"]], ";color:#fff;padding:6px 10px;",
    "border-radius:4px;font-family:sans-serif;font-size:12px;max-width:320px;"
  )),
  opts_toolbar(position = "topright", saveaspng = TRUE, fixed = TRUE, pngname = "climate-indicator"),
  opts_sizing(rescale = TRUE, width = 1)
)

#' Wrap a ggplot as a girafe htmlwidget: build-time SVG, hover tooltips, no CDN
#' dependency.
girafe_indicator <- function(p, height = 4.2) {
  ggiraph::girafe(
    ggobj = p, width_svg = 8, height_svg = height,
    options = GIRAFE_OPTS
  )
}

#' A multi-line chart whose legend is the series selector.
#'
#' Clicking a legend entry (marker and name together) hides or shows that line,
#' which is how a reader strips a busy figure down to the series they want to
#' compare; every series starts visible. This is an echarts4r chart rather than
#' a ggiraph one because ggiraph's legend keys are 1-6px glyphs whose labels
#' cannot be linked to the plotted lines.
#'
#' `wide` has a `year` column plus one column per series, named by the label the
#' legend shows; with `x_type = "time"` it has a Date column named by `x`
#' instead, and `x_min`/`x_max` are dates. `colours` is a named vector, labels
#' to colours, in legend order. `styles` overrides the default marker, width
#' and dash for a label:
#' `list("Label" = list(symbol = "none", width = 3.5, type = "dashed"))`, and
#' `stacked_area = TRUE` draws that series as a filled band stacked on the
#' series before it. `value_format` is a JavaScript function body for the
#' tooltip, taking `v`.
echarts_legend_chart <- function(wide, colours, y_title, value_format,
                                 x_min, x_max, x_interval = 20, y_min = NULL,
                                 styles = list(), x = "year", x_type = "value") {
  # echarts4r turns every value into a string when the x column is a Date,
  # which breaks the tooltip's number formatting; UTC epoch milliseconds keep
  # them numeric and are what an ECharts time axis reads natively.
  to_ms <- function(d) as.numeric(as.POSIXct(as.Date(d), tz = "UTC")) * 1000
  if (x_type == "time") wide[[x]] <- to_ms(wide[[x]])
  e <- echarts4r::e_charts_(wide, x, width = "100%", height = "440px")
  for (label in names(colours)) {
    st <- utils::modifyList(
      list(symbol = "circle", width = 2, type = "solid", stacked_area = FALSE),
      as.list(styles[[label]])
    )
    # Built only when wanted: an absent `stack` must not reach the JSON at all,
    # since any value there, even an empty one, stacks the series.
    area <- if (isTRUE(st$stacked_area)) {
      list(stack = "total", areaStyle = list(color = colours[[label]], opacity = 1))
    }
    e <- do.call(echarts4r::e_line_, c(list(
      e, label, name = label,
      symbol = st$symbol, symbolSize = 5,
      lineStyle = list(color = colours[[label]], width = st$width, type = st$type),
      itemStyle = list(color = colours[[label]])
    ), area))
  }

  axis_text <- list(color = CHART_GREY[["text"]], fontSize = 13)
  x_axis <- if (x_type == "time") {
    list(
      type = "time", min = to_ms(x_min), max = to_ms(x_max),
      axisLabel = c(axis_text, list(formatter = "{yyyy}")),
      # UTC getters, matching the UTC timestamps above in every viewer's zone.
      axisPointer = list(label = list(formatter = htmlwidgets::JS(paste0(
        "function (p) { var d = new Date(p.value); return d.getUTCFullYear() + '-' + ",
        "String(d.getUTCMonth() + 1).padStart(2, '0') + '-' + String(d.getUTCDate()).padStart(2, '0'); }"
      ))))
    )
  } else {
    list(
      type = "value", min = x_min, max = x_max, interval = x_interval,
      # A plain function: ECharts' number formatting would print 1,900.
      axisLabel = c(axis_text, list(formatter = htmlwidgets::JS("function (v) { return String(v); }"))),
      # The tooltip's year heading would otherwise read 1,936.00.
      axisPointer = list(label = list(formatter = htmlwidgets::JS("function (p) { return String(Math.round(p.value)); }")))
    )
  }
  e <- do.call(echarts4r::e_x_axis, c(list(e), x_axis, list(
    splitLine = list(show = FALSE),
    axisLine = list(lineStyle = list(color = CHART_GREY[["text"]]))
  )))

  e |>
    echarts4r::e_y_axis(
      name = y_title, nameLocation = "middle", nameGap = 40,
      min = y_min, nameTextStyle = axis_text, axisLabel = axis_text,
      splitLine = list(lineStyle = list(color = CHART_GREY[["grid"]]))
    ) |>
    echarts4r::e_legend(
      top = 0, left = 0, itemWidth = 28, itemHeight = 12, itemGap = 18,
      textStyle = list(color = CHART_GREY[["ink"]], fontSize = 14)
    ) |>
    echarts4r::e_tooltip(
      trigger = "axis",
      backgroundColor = CHART_GREY[["ink"]], borderWidth = 0,
      textStyle = list(color = CHART_GREY[["surface"]], fontSize = 12),
      valueFormatter = htmlwidgets::JS(
        paste0("function (v) { return v == null ? '' : ", value_format, "; }")
      )
    ) |>
    echarts4r::e_grid(top = 80, left = 56, right = 24, bottom = 36) |>
    echarts4r::e_toolbox_feature("saveAsImage", title = "Download image", pixelRatio = 2)
}

#' Two stacked panels that share one x axis and one hover line, for series in
#' different units. Hovering either panel lists every series' value at that x,
#' and clicking a legend entry hides that line.
#'
#' `series` is a list with one entry per line: `name` (the legend label), `x`,
#' `y`, `panel` (1 for top, 2 for bottom), `colour`, and optionally
#' `dashed = TRUE` plus `digits` and `suffix` for its tooltip value. `y_titles`
#' names the two panels' y axes, top first. With `x_type = "time"`, `x` is a
#' Date vector, labelled by month and day. `band` is an optional
#' `c(from, to)` on the x axis, shaded across both panels.
echarts_panel_chart <- function(series, y_titles, x_type = "value", band = NULL,
                                height = "520px") {
  is_time <- x_type == "time"
  to_x <- function(v) if (is_time) as.numeric(as.POSIXct(as.Date(v), tz = "UTC")) * 1000 else v
  xs <- unlist(lapply(series, function(s) to_x(s$x)))

  lines <- lapply(series, function(s) {
    panel <- as.integer(s$panel - 1)
    list(
      type = "line", name = s$name, symbol = "none",
      xAxisIndex = panel, yAxisIndex = panel,
      data = unname(cbind(to_x(s$x), s$y)),
      lineStyle = list(color = s$colour, width = 2, type = if (isTRUE(s$dashed)) "dashed" else "solid"),
      itemStyle = list(color = s$colour)
    )
  })
  # The band sits on its own empty series per panel, left out of the legend,
  # so hiding a line never takes the shading with it.
  bands <- if (!is.null(band)) lapply(0:1, function(panel) list(
    type = "line", data = list(), xAxisIndex = panel, yAxisIndex = panel,
    markArea = list(
      silent = TRUE,
      itemStyle = list(color = INDICATOR_PALETTE[["base"]], opacity = 0.08),
      data = list(list(list(xAxis = to_x(band[[1]])), list(xAxis = to_x(band[[2]]))))
    )
  ))

  # Per-series decimals and suffix for the tooltip, keyed by legend label.
  value_fmt <- jsonlite::toJSON(stats::setNames(
    lapply(series, function(s) list(if (is.null(s$digits)) 1 else s$digits,
                                    if (is.null(s$suffix)) "" else s$suffix)),
    vapply(series, `[[`, "", "name")
  ), auto_unbox = TRUE)
  heading_js <- if (is_time) paste0(
    "var months = ['January','February','March','April','May','June','July',",
    "'August','September','October','November','December'];",
    " var d = new Date(ps[0].value[0]);",
    " var head = months[d.getUTCMonth()] + ' ' + d.getUTCDate() + ', ' + d.getUTCFullYear();"
  ) else "var head = String(Math.round(ps[0].value[0]));"
  tooltip_js <- paste0(
    "function (ps) { ", heading_js, " var f = ", value_fmt, ";",
    # Hovering the bottom panel would otherwise list its series first.
    " return head + ps.filter(function (p) { return f[p.seriesName]; })",
    ".sort(function (a, b) { return a.seriesIndex - b.seriesIndex; })",
    ".map(function (p) { var u = f[p.seriesName]; return '<br/>' + p.marker + p.seriesName +",
    " ': <b>' + p.value[1].toFixed(u[0]) + u[1] + '</b>'; }).join(''); }"
  )

  axis_text <- list(color = CHART_GREY[["text"]], fontSize = 13)
  x_axis <- function(panel) list(
    type = x_type, gridIndex = panel, min = min(xs), max = max(xs),
    splitLine = list(show = FALSE),
    axisLine = list(lineStyle = list(color = CHART_GREY[["text"]])),
    # Only the bottom panel labels the axis; the top one shares it.
    axisLabel = c(axis_text, list(
      show = panel == 1, hideOverlap = TRUE,
      formatter = if (is_time) "{MMM} {d}" else htmlwidgets::JS("function (v) { return String(v); }")
    ))
  )
  y_axis <- function(panel) list(
    type = "value", gridIndex = panel, scale = TRUE,
    name = y_titles[[panel + 1]], nameLocation = "middle", nameGap = 44,
    nameTextStyle = axis_text, axisLabel = axis_text,
    splitLine = list(lineStyle = list(color = CHART_GREY[["grid"]]))
  )

  opts <- list(
    legend = list(
      data = vapply(series, `[[`, "", "name"),
      top = 0, left = 0, itemWidth = 28, itemHeight = 12, itemGap = 18,
      textStyle = list(color = CHART_GREY[["ink"]], fontSize = 14)
    ),
    tooltip = list(
      trigger = "axis",
      backgroundColor = CHART_GREY[["ink"]], borderWidth = 0,
      textStyle = list(color = CHART_GREY[["surface"]], fontSize = 12),
      formatter = htmlwidgets::JS(tooltip_js)
    ),
    axisPointer = list(link = list(list(xAxisIndex = "all"))),
    grid = list(
      list(top = 80, left = 64, right = 24, height = 200),
      list(top = 320, left = 64, right = 24, bottom = 36)
    ),
    xAxis = list(x_axis(0L), x_axis(1L)),
    yAxis = list(y_axis(0L), y_axis(1L)),
    series = c(lines, bands),
    toolbox = list(right = 0, feature = list(saveAsImage = list(title = "Download image", pixelRatio = 2)))
  )

  echarts4r::e_charts(width = "100%", height = height) |> echarts4r::e_list(opts)
}

# ---- Misc --------------------------------------------------------------------

print_chunk <- function(url) {
  cat(readLines(url), sep = '\n')
}
