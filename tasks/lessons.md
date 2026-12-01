# Lessons

## Chart redesigns need a yes before they are built

- **Pattern:** The user said a chart was "too together" to hover. I replaced it
  with a different chart type and library (ggiraph line chart to echarts) and
  presented it as done. The user rejected it and asked for the previous version.
- **Rule:** A fix that changes how a chart looks (type, library, layout,
  legend) is a design decision. Show the options first, with a screenshot or
  ASCII preview of each, and build only the one the user picks. A fix that
  keeps the look and only repairs behaviour (e.g. wrong tooltip values) can go
  ahead directly.

## "Take it back to the last one" can mean more than one version

- **Pattern:** After several versions of a chart, the user said "take it back
  to the last one". I restored the version before the latest; they meant a
  different one and asked again.
- **Rule:** When a revert request could point at more than one earlier
  version, name the versions by what they look like ("the line chart with
  invisible hover points" vs. "the chart with the vertical line listing all
  four values") and confirm before reverting.
