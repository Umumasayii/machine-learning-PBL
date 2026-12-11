# =============================================================================
#  Helper functions: colours, layout pieces, charts and tables
#  (Shiny loads every file in the R/ folder automatically.)
#  The app only reads AGGREGATED tables (assets/*.csv): there is no
#  record-level survey data in the app.
# =============================================================================

# ---- Colours ------------------------------------------------------------------
pal <- list(
  navy = "#051650", teal = "#2C7A7B", teal_dark = "#1A5251",
  teal_light = "#7FC9C8", coral = "#B03A2E", gold = "#D9822B", grey = "#6B7280",
  blue = "#1F4E79"
)
pal_series <- c("#1F4E79", "#D9822B", "#2C7A7B", "#7A3E9D", "#6B7280",
                "#B03A2E", "#4E79A7", "#59A14F", "#9C755F", "#B07AA1",
                "#3B6E8F", "#C9A227", "#5B8C5A", "#8E5572", "#4D4D4D", "#A0522D")

chart_h <- 360          # height (pixels) of every chart

pct <- function(x, acc = 0.1) {
  if (length(x) == 0 || all(is.na(x))) return("n/a")
  ifelse(is.na(x), "n/a", scales::percent(as.numeric(x), accuracy = acc))
}
num <- function(x) ifelse(is.na(x), "-", format(round(x), big.mark = ",", scientific = FALSE))
f3  <- function(x) ifelse(is.na(x), "-", sprintf("%.3f", x))
pretty_name <- function(x) tools::toTitleCase(gsub("_", " ", x))


# =============================================================================
# 1. Layout pieces
# =============================================================================

page_banner <- function(title, subtitle) div(class = "page-banner", h2(title), p(subtitle))

page_intro <- function(...) div(class = "page-intro", h5("About this page"), ...)

kpi_hero <- function(icon, output_id, label) {
  div(class = "kpi-hero",
      div(class = "kpi-icon", bs_icon(icon)),
      div(class = "kpi-value", textOutput(output_id, inline = TRUE)),
      div(class = "kpi-label", label))
}

dash_box <- function(title, icon, ..., insight_id = NULL, teal = FALSE) {
  card(
    class = paste("dash-box", if (teal) "teal"),
    full_screen = TRUE,
    card_header(bs_icon(icon), title),
    card_body(...),
    if (!is.null(insight_id))
      card_footer(class = "insight", bs_icon("lightbulb-fill"), uiOutput(insight_id, inline = TRUE))
  )
}

# One item of the sidebar menu. A click sends the page id to the server.
menu_item <- function(id, label, icon, active = FALSE) {
  tags$a(class = paste("menu-item", if (active) "active"), href = "#", `data-page` = id,
         onclick = sprintf("goPage('%s'); return false;", id),
         bs_icon(icon), span(label))
}


# =============================================================================
# 2. Charts (plotly). Transparent backgrounds so they work in light and dark.
# =============================================================================

style_plot <- function(p, x_title = NULL, y_title = NULL, x_pct = FALSE, y_pct = FALSE, legend = TRUE) {
  axis <- function(title, is_pct) list(
    title = if (is.null(title)) "" else title, tickformat = if (is_pct) ".0%" else NULL,
    gridcolor = "rgba(128,128,128,0.18)", zeroline = FALSE, automargin = TRUE, color = "#7B8794")
  p %>%
    layout(xaxis = axis(x_title, x_pct), yaxis = axis(y_title, y_pct),
           margin = list(l = 10, r = 25, t = 10, b = 10),
           font = list(family = "Inter, Segoe UI, Arial", size = 13, color = "#7B8794"),
           legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.02, yanchor = "bottom"),
           showlegend = legend,
           hoverlabel = list(bgcolor = pal$navy, font = list(color = "#fff")),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>%
    chart_buttons()
}

chart_buttons <- function(p) {
  config(p, displaylogo = FALSE,
         modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines",
                                    "hoverClosestCartesian", "hoverCompareCartesian"),
         toImageButtonOptions = list(format = "png", scale = 2))
}

dashed_line <- function(x, axis = "x") {
  if (axis == "x") list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper",
                        line = list(dash = "dash", color = pal$grey, width = 1.5))
  else list(type = "line", y0 = x, y1 = x, x0 = 0, x1 = 1, xref = "paper",
            line = list(dash = "dash", color = pal$grey, width = 1.5))
}

empty_chart <- function(message = "Not enough records for this selection") {
  plot_ly(type = "scatter", mode = "markers") %>% layout(annotations = list(list(text = message, showarrow = FALSE, font = list(size = 15))),
                       xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                       paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% chart_buttons()
}

# Put the levels of a variable in their natural order (from the EDA level table)
order_levels <- function(d, var, level_order, sort = FALSE, value = "Rate") {
  if (sort) {
    d <- d[order(d[[value]]), ]
    d$Level <- factor(d$Level, levels = d$Level)
  } else {
    lv <- level_order$Level[level_order$Variable == var]
    d$Level <- factor(d$Level, levels = rev(lv[lv %in% d$Level]))
  }
  d
}

# Horizontal bars: unemployment rate per level (dashed line = overall for the filters)
rate_chart <- function(d, var, overall, level_order, sort = FALSE) {
  d <- d[!is.na(d$Rate), ]
  if (nrow(d) == 0) return(empty_chart())
  d <- order_levels(d, var, level_order, sort)
  d$colour <- ifelse(d$Rate > overall, pal$coral, pal$blue)
  plot_ly(d, x = ~Rate, y = ~Level, type = "bar", orientation = "h",
          marker = list(color = ~colour), text = ~pct(Rate), textposition = "outside",
          customdata = ~Records, cliponaxis = FALSE,
          hovertemplate = "<b>%{y}</b><br>Unemployed: %{x:.1%}<br>Records: %{customdata:,}<extra></extra>") %>%
    layout(shapes = list(dashed_line(overall)), xaxis = list(range = c(0, max(d$Rate, overall) * 1.3))) %>%
    style_plot(x_title = "Share unemployed (sample)", x_pct = TRUE, legend = FALSE)
}

# Horizontal bars: share of each answer inside one group (employed or unemployed)
share_chart <- function(d, var, level_order, colour = pal$teal, sort = FALSE, ordered = FALSE) {
  d <- d[!is.na(d$Share), ]
  if (nrow(d) == 0) return(empty_chart())
  d <- order_levels(d, var, level_order, sort = sort || !ordered, value = "Share")
  plot_ly(d, x = ~Share, y = ~Level, type = "bar", orientation = "h",
          marker = list(color = colour), text = ~pct(Share), textposition = "outside",
          customdata = ~Records, cliponaxis = FALSE,
          hovertemplate = "<b>%{y}</b><br>Share: %{x:.1%}<br>Records: %{customdata:,}<extra></extra>") %>%
    layout(xaxis = list(range = c(0, max(d$Share) * 1.3))) %>%
    style_plot(x_title = "Share of records in the group", x_pct = TRUE, legend = FALSE)
}

# Grouped bars: unemployment rate of v1 split by v2 (from the two-way table)
pair_chart <- function(d, v1, v2, level_order, sort = FALSE) {
  d <- d[!is.na(d$Rate), ]
  if (nrow(d) == 0) return(empty_chart())
  if (sort) {
    avg <- tapply(d$Rate, d$Level_1, mean)
    d$Level_1 <- factor(d$Level_1, levels = names(sort(avg, decreasing = TRUE)))
  } else {
    lv <- level_order$Level[level_order$Variable == v1]
    d$Level_1 <- factor(d$Level_1, levels = lv[lv %in% d$Level_1])
  }
  lv2 <- level_order$Level[level_order$Variable == v2]
  d$Level_2 <- factor(d$Level_2, levels = lv2[lv2 %in% d$Level_2])
  plot_ly(d, x = ~Level_1, y = ~Rate, color = ~Level_2, type = "bar",
          colors = pal_series[seq_len(nlevels(d$Level_2))], customdata = ~Records,
          text = ~pct(Rate), textposition = "outside", cliponaxis = FALSE,
          hovertemplate = "<b>%{x}</b><br>%{fullData.name}: %{y:.1%}<br>Records: %{customdata:,}<extra></extra>") %>%
    layout(barmode = "group", yaxis = list(range = c(0, max(d$Rate) * 1.25))) %>%
    style_plot(y_title = "Share unemployed (sample)", y_pct = TRUE)
}


# =============================================================================
# 3. Tables
# =============================================================================

rate_cell <- function(rate, max_rate) {
  if (is.na(rate)) return(span(class = "muted", "suppressed"))
  div(class = "rate-cell", span(pct(rate)),
      div(class = "rate-track", div(class = "rate-bar", style = sprintf("width:%.0f%%", 100 * rate / max_rate))))
}

# Employed | Unemployed | Total | Share unemployed, with a total row
margin_table <- function(d, total_row, var, level_order) {
  lv <- level_order$Level[level_order$Variable == var]
  d <- d[order(match(d$Level, lv)), ]
  max_rate <- max(c(d$Rate, total_row$Rate), na.rm = TRUE)
  rows <- lapply(seq_len(nrow(d)), function(i) tags$tr(
    tags$td(d$Level[i]),
    tags$td(class = "num", num(d$Records[i] - d$Unemployed[i])),
    tags$td(class = "num", num(d$Unemployed[i])),
    tags$td(class = "num margin", num(d$Records[i])),
    tags$td(class = "num", rate_cell(d$Rate[i], max_rate))))
  tagList(
    div(class = "table-wrap", tags$table(class = "sum-table",
      tags$thead(tags$tr(tags$th("Group"), tags$th(class = "num", "Employed"), tags$th(class = "num", "Unemployed"),
                         tags$th(class = "num", "Total"), tags$th(class = "num", "Share unemployed"))),
      tags$tbody(rows),
      tags$tfoot(tags$tr(tags$td("All records"), tags$td(class = "num", num(total_row$Records - total_row$Unemployed)),
                         tags$td(class = "num", num(total_row$Unemployed)), tags$td(class = "num", num(total_row$Records)),
                         tags$td(class = "num", rate_cell(total_row$Rate, max_rate)))))),
    div(class = "table-note", "Sample counts (person-records). Groups under 30 records are suppressed."))
}

# A data frame as a clean HTML table; `highlight` marks one row
simple_table <- function(d, highlight = NULL, num_cols = NULL) {
  if (is.null(num_cols)) num_cols <- names(d)[-1]
  tags$div(class = "table-wrap", tags$table(class = "sum-table",
    tags$thead(tags$tr(lapply(names(d), function(n) tags$th(class = if (n %in% num_cols) "num", n)))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) {
      tags$tr(class = if (!is.null(highlight) && isTRUE(highlight[i])) "best-row",
              lapply(names(d), function(n) tags$td(class = if (n %in% num_cols) "num", as.character(d[[n]][i]))))
    }))))
}

# Insight sentence: highest and lowest group
insight_rate <- function(d, label, overall) {
  d <- d[!is.na(d$Rate), ]
  if (nrow(d) < 2) return(HTML("Not enough records for this selection."))
  hi <- d[which.max(d$Rate), ]; lo <- d[which.min(d$Rate), ]
  HTML(sprintf("Among %s groups, <b>%s</b> has the highest share unemployed (<b>%s</b>) and <b>%s</b> the lowest (<b>%s</b>). All records: <b>%s</b>.",
               label, hi$Level, pct(hi$Rate), lo$Level, pct(lo$Rate), pct(overall)))
}

insight_share <- function(d, who) {
  d <- d[!is.na(d$Share), ]
  if (nrow(d) == 0) return(HTML("No data for this selection."))
  top <- d[which.max(d$Share), ]
  HTML(sprintf("The largest group is <b>%s</b>, <b>%s</b> of %s.", top$Level, pct(top$Share), who))
}
