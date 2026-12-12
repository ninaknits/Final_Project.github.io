library(shiny)
library(bslib)
library(dplyr)
library(plotly)

# Results made by part2_regression/code/regression_prep.Rmd
results <- readRDS("regression_results.rds")
coefs   <- results$model_coefficients
perf    <- results$model_performance
calib   <- results$model_calibration

navy  <- "#13233a"
brass <- "#a8834a"

# Display labels, in plot order (top to bottom)
term_info <- tibble::tribble(
  ~term,                                   ~label,                      ~group,
  "trumppost_trump_admin",                 "Post-Trump administration", "Policy period",
  "age_10",                                "Age (per 10 years)",        "Age",
  "genderFemale",                          "Female",                    "Gender",
  "citizenship_groupCentral America",      "Central America",           "Citizenship",
  "citizenship_groupSouth America",        "South America",             "Citizenship",
  "citizenship_groupCaribbean and Other",  "Caribbean and other",       "Citizenship",
  "criminalityConvicted Criminal",         "Convicted criminal",        "Criminality",
  "criminalityPending Charges",            "Pending charges",           "Criminality"
)

# Names used in the written model formula
formula_names <- c(
  "trumppost_trump_admin"                = "Post",
  "age_10"                               = "(Age / 10)",
  "genderFemale"                         = "Female",
  "citizenship_groupCentral America"     = "CentralAmerica",
  "citizenship_groupSouth America"       = "SouthAmerica",
  "citizenship_groupCaribbean and Other" = "CaribbeanOther",
  "criminalityConvicted Criminal"        = "Convicted",
  "criminalityPending Charges"           = "Pending"
)

covariates <- c("age_10", "gender", "citizenship_group", "criminality")

fmt_or  <- function(or, lo, hi) sprintf("%.2f (95%% CI: %.2f to %.2f)", or, lo, hi)
signed  <- function(x) ifelse(x < 0, sprintf("- %.3f", abs(x)), sprintf("+ %.3f", x))
inv_logit <- function(z) exp(z) / (1 + exp(z))

crude <- coefs |> filter(model_id == "none", term == "trumppost_trump_admin")

# A checkbox, with a dropdown that appears when the box is checked
variable_input <- function(id, label, choices, selected) {
  tagList(
    checkboxInput(paste0("use_", id), label, value = TRUE),
    conditionalPanel(
      condition = sprintf("input.use_%s", id),
      div(style = "margin: -6px 0 10px 28px;",
          selectInput(id, NULL, choices = choices, selected = selected))
    )
  )
}

ui <- page_sidebar(
  title = "Prolonged ICE Detention: Logistic Regression",
  fillable = FALSE,   # let the page scroll instead of squeezing every card into one screen
  theme = bs_theme(version = 5, primary = navy, secondary = brass,
                   base_font = font_link("Source Sans 3",
                     href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600&display=swap"),
                   heading_font = font_link("Playfair Display",
                     href = "https://fonts.googleapis.com/css2?family=Playfair+Display:wght@600&display=swap")),
  tags$head(tags$style(HTML(
    "#formula, #calculation { white-space: pre-wrap; background: #f8f6f1; border: 1px solid #e4ddd0;
       padding: 12px; font-size: 13px; color: #13233a; }"))),
  sidebar = sidebar(
    width = 320,
    h5("Predictors (X)"),
    checkboxInput("policy", "Policy period (always included)", value = TRUE),
    p(class = "small text-muted", style = "margin: -6px 0 14px 28px;",
      "Results are shown for both periods."),
    p(class = "small", "Check a variable to add it to the model, then choose a value:"),
    variable_input("age", "Age", choices = 0:94, selected = 32),
    variable_input("gender", "Gender", choices = c("Male", "Female"), selected = "Male"),
    variable_input("citizenship", "Country of citizenship",
                   choices = c("Mexico", "Central America", "South America", "Caribbean and other"),
                   selected = "Mexico"),
    variable_input("criminality", "Criminality",
                   choices = c("Other immigration violator", "Convicted criminal", "Pending charges"),
                   selected = "Other immigration violator"),
    hr(),
    p(class = "small text-muted",
      "Reference groups: pre-Trump administration, male, Mexico, and other immigration violator. ",
      "Admissions from October 1, 2022 to December 10, 2025 (50% random sample of ICE detention stays)."),
    a(href = "https://ninaknits.github.io/Final_Project.github.io/regression.html", target = "_blank",
      "Back to the project website")
  ),
  card(
    card_header("Outcome (Y): prolonged detention, 90 days or longer. Predicted probability for the selected person"),
    layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      value_box(
        title = "Booked in before January 20, 2025",
        value = textOutput("p_pre"),
        theme = value_box_theme(bg = "#f4efe6", fg = navy), max_height = "130px"
      ),
      value_box(
        title = "Booked in on or after January 20, 2025",
        value = textOutput("p_post"),
        theme = value_box_theme(bg = navy, fg = "#ffffff"), max_height = "130px"
      )
    ),
    h6("Model formula"),
    verbatimTextOutput("formula"),
    h6("For the selected person"),
    verbatimTextOutput("calculation")
  ),
  card(
    layout_columns(
      col_widths = c(6, 6),
      value_box(
        title = "Odds ratio, post vs pre Trump administration",
        value = textOutput("policy_or"),
        p(textOutput("policy_ci", inline = TRUE)),
        p(class = "small", textOutput("crude_text", inline = TRUE)),
        theme = value_box_theme(bg = navy, fg = "#ffffff")
      ),
      value_box(
        title = "Prediction error on the testing data (RMSE)",
        value = textOutput("rmse"),
        p(textOutput("baseline", inline = TRUE)),
        p(class = "small", "Lower is better. The baseline predicts the same probability for everyone."),
        theme = value_box_theme(bg = "#f4efe6", fg = navy)
      )
    )
  ),
  card(
    card_header("Adjusted odds ratios with 95% confidence intervals"),
    plotlyOutput("forest", height = "430px"),
    p(class = "small text-muted",
      "Points to the right of the dashed line (odds ratio of 1) mean higher odds of prolonged detention ",
      "compared with the reference group. Log scale. Odds ratios describe associations, not causal effects.")
  ),
  card(
    card_header("Logistic curve: predicted probability and what actually happened"),
    plotlyOutput("scurve", height = "450px"),
    p(class = "small text-muted",
      "The line is the logistic function, P(Y = 1) = e^z / (1 + e^z), where z is the linear predictor (log odds). ",
      "The two large markers show the selected person before and after January 20, 2025. ",
      "Each gray point is one tenth of the testing data, grouped by z, plotted at the share of that group actually held ",
      "90 days or longer. Points close to the line mean the predictions match what happened.")
  )
)

server <- function(input, output, session) {

  # The policy period cannot be removed
  observeEvent(input$policy, {
    if (!isTRUE(input$policy)) updateCheckboxInput(session, "policy", value = TRUE)
  })

  selected_covariates <- reactive({
    covariates[c(input$use_age, input$use_gender, input$use_citizenship, input$use_criminality)]
  })

  current_id <- reactive({
    s <- selected_covariates()
    if (length(s) == 0) "none" else paste(s, collapse = "+")
  })

  model <- reactive(coefs |> filter(model_id == current_id()))

  current_coefs <- reactive({
    model() |>
      inner_join(term_info, by = "term") |>
      mutate(term = factor(term, levels = term_info$term)) |>
      arrange(term)
  })

  current_perf <- reactive(perf |> filter(model_id == current_id()))
  policy_row   <- reactive(current_coefs() |> filter(term == "trumppost_trump_admin"))

  # Values (x) of the selected person for each term in the model, before the policy date
  person_x <- reactive({
    x <- c(
      "age_10"                               = as.numeric(input$age) / 10,
      "genderFemale"                         = as.numeric(input$gender == "Female"),
      "citizenship_groupCentral America"     = as.numeric(input$citizenship == "Central America"),
      "citizenship_groupSouth America"       = as.numeric(input$citizenship == "South America"),
      "citizenship_groupCaribbean and Other" = as.numeric(input$citizenship == "Caribbean and other"),
      "criminalityConvicted Criminal"        = as.numeric(input$criminality == "Convicted criminal"),
      "criminalityPending Charges"           = as.numeric(input$criminality == "Pending charges")
    )
    b <- model()
    x[names(x) %in% b$term]
  })

  # Linear predictor z, before and after
  z_values <- reactive({
    b  <- model() |> mutate(beta = log(odds_ratio))
    b0 <- b$beta[b$term == "(Intercept)"]
    bp <- b$beta[b$term == "trumppost_trump_admin"]
    x  <- person_x()
    z_pre <- b0 + sum(b$beta[match(names(x), b$term)] * x)
    c(pre = z_pre, post = z_pre + bp)
  })

  output$p_pre  <- renderText(sprintf("%.1f%%", 100 * inv_logit(z_values()[["pre"]])))
  output$p_post <- renderText(sprintf("%.1f%%", 100 * inv_logit(z_values()[["post"]])))

  output$formula <- renderText({
    b <- model() |> mutate(beta = log(odds_ratio))
    terms <- b |> filter(term != "(Intercept)") |>
      mutate(order = match(term, names(formula_names))) |> arrange(order)
    paste0(
      "log odds of prolonged detention = ", sprintf("%.3f", b$beta[b$term == "(Intercept)"]), "\n",
      paste0("    ", signed(terms$beta), " \u00d7 ", formula_names[terms$term], collapse = "\n"),
      "\n\nEach group name equals 1 if it applies to the person and 0 otherwise.",
      "\nP(prolonged detention) = e^z / (1 + e^z), where z is the log odds above."
    )
  })

  output$calculation <- renderText({
    b  <- model() |> mutate(beta = log(odds_ratio))
    b0 <- b$beta[b$term == "(Intercept)"]
    bp <- b$beta[b$term == "trumppost_trump_admin"]
    x  <- person_x()
    used <- x[x != 0]
    parts <- if (length(used) == 0) character(0) else
      sprintf("%s \u00d7 %s", signed(b$beta[match(names(used), b$term)]),
              ifelse(names(used) == "age_10", sprintf("%.1f", used), "1"))

    describe <- c(
      if (input$use_age) paste("age", input$age),
      if (input$use_gender) tolower(input$gender),
      if (input$use_citizenship) input$citizenship,
      if (input$use_criminality) tolower(input$criminality)
    )
    z <- z_values()
    paste0(
      "Person: ", if (length(describe) == 0) "(no characteristics in the model)" else paste(describe, collapse = ", "), "\n\n",
      "Before: z = ", sprintf("%.3f", b0), " ", paste(parts, collapse = " "),
      " = ", sprintf("%.3f", z[["pre"]]),
      "\n        P = e^z / (1 + e^z) = ", sprintf("%.1f%%", 100 * inv_logit(z[["pre"]])), "\n\n",
      "After:  z = ", sprintf("%.3f", z[["pre"]]), " ", signed(bp), " \u00d7 1 (Post)",
      " = ", sprintf("%.3f", z[["post"]]),
      "\n        P = e^z / (1 + e^z) = ", sprintf("%.1f%%", 100 * inv_logit(z[["post"]]))
    )
  })

  output$policy_or  <- renderText(sprintf("%.2f", policy_row()$odds_ratio))
  output$policy_ci  <- renderText(sprintf("95%% CI: %.2f to %.2f",
                                          policy_row()$conf_low, policy_row()$conf_high))
  output$crude_text <- renderText(paste0("Without any covariates: ",
                                         fmt_or(crude$odds_ratio, crude$conf_low, crude$conf_high)))
  output$rmse       <- renderText(sprintf("%.4f", current_perf()$rmse))
  output$baseline   <- renderText(sprintf("Baseline RMSE: %.4f", current_perf()$baseline_rmse))

  output$forest <- renderPlotly({
    d <- current_coefs() |>
      mutate(
        y = rev(seq_len(n())),
        color = if_else(term == "trumppost_trump_admin", brass, navy),
        hover = paste0("<b>", label, "</b> (", group, ")<br>",
                       "OR ", fmt_or(odds_ratio, conf_low, conf_high), "<br>",
                       "p ", if_else(p.value < 0.001, "< 0.001", sprintf("= %.3f", p.value)))
      )

    plot_ly(d) |>
      add_segments(x = ~conf_low, xend = ~conf_high, y = ~y, yend = ~y,
                   line = list(color = ~I(color), width = 3),
                   hoverinfo = "skip", showlegend = FALSE) |>
      add_markers(x = ~odds_ratio, y = ~y, text = ~hover, hoverinfo = "text",
                  marker = list(color = ~I(color), size = 11,
                                line = list(color = "#ffffff", width = 1.5)),
                  showlegend = FALSE) |>
      layout(
        xaxis = list(type = "log", title = "Odds ratio (log scale)",
                     tickvals = c(0.5, 0.75, 1, 1.5, 2, 3, 5, 10),
                     range = log10(c(0.5, 12)), zeroline = FALSE),
        yaxis = list(tickvals = d$y, ticktext = d$label, title = "",
                     range = c(0.4, nrow(d) + 0.6), fixedrange = TRUE),
        shapes = list(list(type = "line", x0 = 1, x1 = 1, xref = "x",
                           y0 = 0, y1 = 1, yref = "paper",
                           line = list(dash = "dash", color = "#878787", width = 1.5))),
        margin = list(l = 10, r = 20, t = 10, b = 50),
        font = list(family = "Source Sans 3, sans-serif", size = 14, color = navy)
      ) |>
      config(displayModeBar = FALSE)
  })

  output$scurve <- renderPlotly({
    curve <- tibble(z = seq(-6, 6, by = 0.05), p = inv_logit(z))

    pts <- calib |>
      filter(model_id == current_id()) |>
      group_by(mean_z) |>   # groups with the same z (when few covariates) are combined
      summarize(observed = sum(observed_pct * n) / sum(n) / 100,
                predicted = first(predicted_pct) / 100, n = sum(n), .groups = "drop") |>
      mutate(hover = sprintf("Group of the testing data<br>z = %.2f<br>Predicted: %.1f%%<br>Observed: %.1f%%<br>%s people",
                             mean_z, 100 * predicted, 100 * observed, format(n, big.mark = ",")))

    z <- z_values()
    person <- tibble(
      period = c("Selected person, before", "Selected person, after"),
      z = c(z[["pre"]], z[["post"]]),
      p = inv_logit(z),
      color = c(navy, brass),
      symbol = c("circle", "diamond")
    ) |>
      mutate(hover = sprintf("%s<br>z = %.2f<br>P = %.1f%%", period, z, 100 * p))

    plot_ly() |>
      add_lines(data = curve, x = ~z, y = ~p, line = list(color = navy, width = 2.5),
                hoverinfo = "skip", name = "Logistic curve") |>
      add_markers(data = pts, x = ~mean_z, y = ~observed, text = ~hover, hoverinfo = "text",
                  marker = list(color = "#b3b3b3", size = 9, line = list(color = "#ffffff", width = 1)),
                  name = "Observed groups") |>
      add_markers(data = person[1, ], x = ~z, y = ~p, text = ~hover, hoverinfo = "text",
                  marker = list(color = navy, size = 16, symbol = "circle",
                                line = list(color = "#ffffff", width = 2)),
                  name = "Before") |>
      add_markers(data = person[2, ], x = ~z, y = ~p, text = ~hover, hoverinfo = "text",
                  marker = list(color = brass, size = 17, symbol = "diamond",
                                line = list(color = "#ffffff", width = 2)),
                  name = "After") |>
      layout(
        xaxis = list(title = "z = \u03b20 + \u03b21X1 + ... (log odds)", range = c(-6, 6), zeroline = FALSE,
                     dtick = 2),
        yaxis = list(title = "P(prolonged detention)", range = c(-0.02, 1.02), tickformat = ".0%"),
        shapes = list(list(type = "line", x0 = -6, x1 = 6, y0 = 1, y1 = 1,
                           line = list(dash = "dot", color = "#b3b3b3", width = 1))),
        legend = list(orientation = "h", x = 0, y = 1.1),
        margin = list(l = 10, r = 20, t = 40, b = 50),
        font = list(family = "Source Sans 3, sans-serif", size = 14, color = navy)
      ) |>
      config(displayModeBar = FALSE)
  })
}

shinyApp(ui, server)
