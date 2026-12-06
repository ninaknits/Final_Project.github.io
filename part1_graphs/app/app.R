# Q1 app: changing patterns of ICE detention, Oct 2022 - Jul 2026
# One month slider controls all four charts.
# Run from the project root:  shiny::runApp("app")
# Needs the five q1_*.rds files made by code/q1_prep.Rmd.

library(shiny)
library(bslib)
library(plotly)
library(dplyr)

# ---- Data -------------------------------------------------------------------
# Locally the app reads ../data_processed/.
# Before deploying to shinyapps.io, copy the five q1_*.rds files into app/data/
# (only the app folder is uploaded, and the app looks in app/data/ first).
data_dir <- if (file.exists("data/q1_national_month.rds")) "data" else "../data_processed"

facility_month    <- readRDS(file.path(data_dir, "q1_facility_month.rds"))
national_month    <- readRDS(file.path(data_dir, "q1_national_month.rds")) |> arrange(month)
composition_month <- readRDS(file.path(data_dir, "q1_composition_month.rds"))
country_month     <- readRDS(file.path(data_dir, "q1_country_month.rds"))
state_party_month <- readRDS(file.path(data_dir, "q1_state_party_month.rds"))

months       <- national_month$month          # 46 months, Oct 2022 - Jul 2026
month_labels <- national_month$month_label    # English labels, e.g. "Jul 2026"
policy_date  <- "2025-01-20"                    # text, so plotly places it on the date axis correctly

# ---- Helpers and colors -----------------------------------------------------
comma <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

col_dem   <- "#c6d8f0"   # state fill, Democratic (light blue)
col_rep   <- "#f4c7c3"   # state fill, Republican (light red)
col_point <- "#333333"   # facility circles: neutral, readable on both fills
col_line  <- "#1f6f78"   # line charts
col_now   <- "#e07b39"   # selected month

bar_cols <- c("Male" = "#2a7f88", "Female" = "#a8d5d8",
              "No conviction" = "#ddd5ec", "Nonviolent conviction" = "#9d8ac7",
              "Violent conviction" = "#5b3f95")
bar_text_col <- c("Male" = "white", "Female" = "#222222",
                  "No conviction" = "#222222", "Nonviolent conviction" = "#222222",
                  "Violent conviction" = "white")
bar_short <- c("Male" = "Male", "Female" = "Female",
               "No conviction" = "No conviction",
               "Nonviolent conviction" = "Nonviolent<br>conviction",
               "Violent conviction" = "Violent<br>conviction")

pie_cols <- setNames(
  c("#4e79a7", "#f28e2b", "#e15759", "#76b7b2", "#59a14f",
    "#edc948", "#b07aa1", "#ff9da7", "#9c755f", "#5f9ed1", "#c9c9c9"),
  levels(country_month$country)                 # top 10 countries + "Other" (gray)
)

# ---- Chart 1: map -----------------------------------------------------------
make_map <- function(m) {
  pts <- facility_month |>
    filter(month == m) |>
    arrange(desc(adp)) |>                       # big circles first, small ones drawn on top
    mutate(hover = paste0("<b>", name, "</b><br>", city, ", ", state,
                          "<br>Avg. daily population: ", comma(adp),
                          "<br>vs. ", prev_label, ": ", trend))

  states <- state_party_month |>
    filter(month == m) |>
    mutate(z = as.numeric(party == "D"))

  plot_geo() |>
    add_trace(type = "choropleth", data = states,
              locations = ~state, locationmode = "USA-states",
              z = ~z, zmin = 0, zmax = 1,
              colorscale = list(c(0, col_rep), c(1, col_dem)),
              showscale = FALSE, hoverinfo = "skip",
              marker = list(line = list(color = "white", width = 1))) |>
    add_trace(type = "scattergeo", mode = "markers", data = pts,
              lat = ~latitude, lon = ~longitude,
              text = ~hover, hoverinfo = "text",
              marker = list(size = ~marker_size, sizemode = "diameter",
                            color = col_point, opacity = 0.5,
                            line = list(color = "white", width = 0.6))) |>
    layout(geo = list(scope = "usa", projection = list(type = "albers usa"),
                      showland = TRUE, landcolor = "#f3f3f3", bgcolor = "rgba(0,0,0,0)"),
           showlegend = FALSE,
           margin = list(t = 0, r = 0, b = 0, l = 0)) |>
    config(displayModeBar = FALSE)
}

# ---- Chart 2: two line charts (book-ins, mean age) --------------------------
make_lines <- function(m) {
  now <- national_month |> filter(month == m)
  policy_line <- list(color = "#999999", dash = "dash", width = 1)
  age_range   <- range(national_month$mean_age)

  p1 <- plot_ly(national_month, x = ~month, y = ~book_ins,
                type = "scatter", mode = "lines+markers",
                line = list(color = col_line, width = 2),
                marker = list(color = col_line, size = 4),
                hovertemplate = "%{x|%b %Y}<br>%{y:,} people booked in<extra></extra>") |>
    add_segments(x = as.Date(policy_date), xend = as.Date(policy_date),          # dashed line at Jan 20, 2025
                 y = 0, yend = max(national_month$book_ins) * 1.05,
                 line = policy_line, hoverinfo = "skip", inherit = FALSE) |>
    add_trace(data = now, x = ~month, y = ~book_ins, inherit = FALSE,
              type = "scatter", mode = "markers", hoverinfo = "skip",
              marker = list(color = col_now, size = 12, line = list(color = "white", width = 1.5)))

  p2 <- plot_ly(national_month, x = ~month, y = ~mean_age,
                type = "scatter", mode = "lines+markers",
                line = list(color = col_line, width = 2),
                marker = list(color = col_line, size = 4),
                hovertemplate = "%{x|%b %Y}<br>Mean age %{y:.1f}<extra></extra>") |>
    add_segments(x = as.Date(policy_date), xend = as.Date(policy_date),
                 y = age_range[1] - 0.3, yend = age_range[2] + 0.3,
                 line = policy_line, hoverinfo = "skip", inherit = FALSE) |>
    add_trace(data = now, x = ~month, y = ~mean_age, inherit = FALSE,
              type = "scatter", mode = "markers", hoverinfo = "skip",
              marker = list(color = col_now, size = 12, line = list(color = "white", width = 1.5)))

  subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE,
          heights = c(0.55, 0.45), margin = 0.07) |>
    layout(
      showlegend = FALSE,
      xaxis  = list(title = "", tickformat = "%b %Y", dtick = "M6"),
      yaxis  = list(title = "People booked in", rangemode = "tozero", tickformat = ","),
      yaxis2 = list(title = "Mean age (years)"),
      annotations = list(list(x = policy_date, y = 1, xref = "x", yref = "paper",
                              text = " Jan 20, 2025", showarrow = FALSE,
                              xanchor = "left", yanchor = "bottom",
                              font = list(size = 11, color = "#666666"))),
      margin = list(t = 30, r = 10, b = 40, l = 60)
    ) |>
    config(displayModeBar = FALSE)
}

# ---- Chart 3: 100% stacked bars (sex, criminal record) ----------------------
make_bars <- function(m) {
  d <- composition_month |>
    filter(month == m) |>
    mutate(x = if_else(variable == "Sex", 0, 1)) |>
    arrange(x, category) |>
    group_by(x) |>
    mutate(ymid = cumsum(pct) - pct / 2) |>      # middle of each segment, for outside labels
    ungroup() |>
    mutate(
      n_lines = if_else(grepl("<br>", bar_short[as.character(category)]), 3, 2),
      inside  = pct >= if_else(n_lines == 3, 14, 9.5),     # enough room for the label inside?
      label   = paste0(bar_short[as.character(category)], "<br>",
                       round(pct), "% (", comma(n), ")")
    )

  p <- plot_ly()
  for (cat in levels(d$category)) {
    r <- d |> filter(category == cat)
    if (nrow(r) == 0) next
    p <- p |>
      add_trace(type = "bar", x = r$x, y = r$pct, width = 0.6, name = cat,
                marker = list(color = bar_cols[[cat]], line = list(color = "white", width = 1)),
                text = if_else(r$inside, r$label, ""),
                textposition = "inside", insidetextanchor = "middle", textangle = 0,
                textfont = list(color = bar_text_col[[cat]], size = 11),
                hoverinfo = "none")
  }

  # Segments too thin for an inside label get a label to the right of the bar
  small <- d |> filter(!inside)
  side_labels <- lapply(seq_len(nrow(small)), function(i) {
    list(x = small$x[i] + 0.33, y = small$ymid[i], xref = "x", yref = "y",
         text = paste0(small$category[i], ": ", sprintf("%.1f", small$pct[i]),
                       "% (", comma(small$n[i]), ")"),
         showarrow = FALSE, xanchor = "left", font = list(size = 11, color = "#333333"))
  })

  p |>
    layout(barmode = "stack", showlegend = FALSE,
           xaxis = list(tickvals = c(0, 1), ticktext = c("Sex", "Criminal record"),
                        range = c(-0.45, 2.05), title = "", showgrid = FALSE, zeroline = FALSE),
           yaxis = list(range = c(0, 100), ticksuffix = "%", title = "", showgrid = FALSE),
           annotations = side_labels,
           margin = list(t = 10, r = 10, b = 30, l = 45)) |>
    config(displayModeBar = FALSE)
}

# ---- Chart 4: pie chart (citizenship) ---------------------------------------
make_pie <- function(m) {
  d <- country_month |>
    filter(month == m) |>
    arrange(country)                              # same slice order every month

  plot_ly(d, labels = ~as.character(country), values = ~n, type = "pie",
          sort = FALSE, direction = "clockwise", rotation = 0,
          textinfo = "label+percent", textposition = "outside",
          texttemplate = "%{label} %{percent:.0%}",
          marker = list(colors = unname(pie_cols[as.character(d$country)]),
                        line = list(color = "white", width = 1)),
          hovertemplate = "%{label}: %{value:,} people (%{percent:.1%})<extra></extra>",
          showlegend = FALSE) |>
    layout(margin = list(t = 40, r = 90, b = 40, l = 90)) |>
    config(displayModeBar = FALSE)
}

# ---- UI ---------------------------------------------------------------------
ui <- page_fluid(
  tags$head(tags$style(HTML("
    .month-slider .irs-single, .month-slider .irs-min, .month-slider .irs-max { display: none; }
    .month-now { font-size: 1.6rem; font-weight: 600; margin-top: 0.5rem; }
  "))),

  h3("Changing patterns of ICE detention, Oct 2022 – Jul 2026"),
  p(class = "text-muted",
    "Move the slider, or press ▶ to play through the months. All four charts change together."),

  div(class = "month-now", textOutput("month_text", inline = TRUE)),
  div(class = "month-slider",
      sliderInput("m", label = NULL, min = 1, max = length(months),
                  value = length(months), step = 1, ticks = FALSE, width = "100%",
                  animate = animationOptions(interval = 1500))),
  div(class = "d-flex justify-content-between text-muted small",
      span(first(month_labels)), span(last(month_labels))),
  uiOutput("headline"),

  layout_columns(
    col_widths = c(7, 5),
    card(full_screen = TRUE,
         card_header(textOutput("map_title", inline = TRUE)),
         plotlyOutput("map", height = "430px"),
         card_footer(class = "small text-muted", textOutput("map_note", inline = TRUE))),
    card(full_screen = TRUE,
         card_header("People booked into ICE detention and their mean age, by month"),
         plotlyOutput("lines", height = "430px"),
         card_footer(class = "small text-muted",
                     "Orange point = selected month. Dashed line = Jan 20, 2025."))
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE,
         card_header(textOutput("bar_title", inline = TRUE)),
         plotlyOutput("bars", height = "380px")),
    card(full_screen = TRUE,
         card_header(textOutput("pie_title", inline = TRUE)),
         plotlyOutput("pie", height = "380px"))
  ),

  p(class = "text-muted small",
    "Source: ICE detention records released through FOIA, processed by the Deportation Data Project. ",
    "People booked in are counted once per detention (stays); facility population uses all time spent in each facility (stints). ",
    "Facilities without coordinates (about 6% of records) are not shown on the map.")
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  sel_month <- reactive(months[input$m])
  sel_label <- reactive(month_labels[input$m])

  output$month_text <- renderText(sel_label())

  output$headline <- renderUI({
    nm <- national_month |> filter(month == sel_month())
    p(HTML(paste0("In <b>", nm$month_label, "</b>, ICE held about <b>", comma(nm$total_adp),
                  "</b> people on an average day, and <b>", comma(nm$book_ins),
                  "</b> people were booked into detention.")))
  })

  output$map_title <- renderText(paste0("Detention facilities, ", sel_label()))
  output$map_note  <- renderText({
    e <- state_party_month |> filter(month == sel_month()) |> pull(election_label) |> first()
    paste0("Circle size = people held on an average day; hover for details. State color = ",
           e, " (light blue = Democratic, light red = Republican).")
  })
  output$bar_title <- renderText(paste0("Sex and criminal record of people booked in, ", sel_label()))
  output$pie_title <- renderText({
    n_total <- country_month |> filter(month == sel_month()) |> pull(n) |> sum()
    paste0("Citizenship of people booked in, ", sel_label(), " (n = ", comma(n_total), ")")
  })

  output$map   <- renderPlotly(make_map(sel_month()))
  output$lines <- renderPlotly(make_lines(sel_month()))
  output$bars  <- renderPlotly(make_bars(sel_month()))
  output$pie   <- renderPlotly(make_pie(sel_month()))
}

shinyApp(ui, server)
