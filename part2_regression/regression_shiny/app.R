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
  "trumppost_trump_admin",                 "Post-Trump Administration", "Policy Period",
  "age_10",                                "Age (per 10 Years)",        "Age",
  "genderFemale",                          "Female",                    "Sex",
  "citizenship_groupCentral America",      "Central America",           "Country of Citizenship",
  "citizenship_groupSouth America",        "South America",             "Country of Citizenship",
  "citizenship_groupCaribbean and Other",  "Caribbean and Other",       "Country of Citizenship",
  "criminalityConvicted Criminal",         "Convicted Criminal",        "Criminality",
  "criminalityPending Charges",            "Pending Charges",           "Criminality"
)

# Names used in the written model formula (LaTeX)
formula_names <- c(
  "trumppost_trump_admin"                = "\\text{Post}",
  "age_10"                               = "\\tfrac{\\text{Age}}{10}",
  "genderFemale"                         = "\\text{Female}",
  "citizenship_groupCentral America"     = "\\text{Central America}",
  "citizenship_groupSouth America"       = "\\text{South America}",
  "citizenship_groupCaribbean and Other" = "\\text{Caribbean and Other}",
  "criminalityConvicted Criminal"        = "\\text{Convicted Criminal}",
  "criminalityPending Charges"           = "\\text{Pending Charges}"
)

covariates <- c("age_10", "gender", "citizenship_group", "criminality")

fmt_or    <- function(or, lo, hi) sprintf("%.2f (95%% CI: %.2f to %.2f)", or, lo, hi)
signed    <- function(x) ifelse(x < 0, sprintf("- %.3f", abs(x)), sprintf("+ %.3f", x))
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

note_style <- "font-size: 14px; color: #13233a; background: #f8f6f1; border-left: 3px solid #a8834a; padding: 10px 14px; margin-top: 8px;"

ui <- page_sidebar(
  title = "Prolonged ICE Detention: Logistic Regression",
  fillable = FALSE,   # let the page scroll instead of squeezing every card into one screen
  theme = bs_theme(version = 5, primary = navy, secondary = brass,
                   base_font = font_link("Source Sans 3",
                     href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600&display=swap"),
                   heading_font = font_link("Playfair Display",
                     href = "https://fonts.googleapis.com/css2?family=Playfair+Display:wght@600&display=swap")),
  withMathJax(),
  tags$head(tags$style(HTML(
    ".prob-box .value-box-area { padding-top: 10px !important; padding-bottom: 10px !important; }
     .formula-box { background: #f8f6f1; border: 1px solid #e4ddd0; padding: 8px 16px; overflow-x: auto; }"))),
  sidebar = sidebar(
    width = 330,
    h5("Predictors (X)"),
    checkboxInput("policy", "Policy Period (before vs. after start of Trump Administration)", value = TRUE),
    p(class = "small text-muted", style = "margin: -6px 0 14px 28px;",
      "Always included. Results are shown for both periods."),
    p(class = "small", "Check a variable to add it to the model, then choose a value:"),
    variable_input("age", "Age", choices = 1:94, selected = 32),
    variable_input("gender", "Sex", choices = c("Male", "Female"), selected = "Male"),
    variable_input("citizenship", "Country of Citizenship",
                   choices = c("Mexico", "Central America", "South America", "Caribbean and Other"),
                   selected = "Mexico"),
    variable_input("criminality", "Criminality",
                   choices = c("Other Immigration Violator", "Convicted Criminal", "Pending Charges"),
                   selected = "Other Immigration Violator"),
    hr(),
    p(class = "small text-muted",
      "Reference groups: pre-Trump administration, male, Mexico, and other immigration violator. ",
      "Admissions from October 1, 2022 to December 10, 2025 (50% random sample of ICE detention stays)."),
    a(href = "https://ninaknits.github.io/Final_Project.github.io/regression.html", target = "_blank",
      "Back to the project website")
  ),

  # 1. How to use this page
  accordion(
    open = TRUE,
    accordion_panel(
      "How to Use This Page?",
      p("With this app, you can explore which characteristics are associated with prolonged ICE detention."),
      p("Using the interactive panel on the left, you can modify different characteristics, including age, sex, ",
        "country of citizenship, and criminality. The predicted probabilities are shown for both periods of ",
        "admission (before and after January 20, 2025)."),
      p("As you change these values, ",
        strong("observe how the predicted probability of prolonged detention (90 days or more)"),
        " changes and where your specific observation falls along the logistic regression curve."),
      p("To help you interpret, in simple terms, ",
        strong("the farther to the right your selected observation falls along the curve, the higher the estimated ",
               "probability that someone with those characteristics will experience prolonged detention."),
        " The farther to the left, the lower the estimated probability."),
      p("We encourage you to play around with the different combinations of characteristics and to reflect on ",
        "who these variables represent:"),
      tags$ul(
        tags$li("Who are these people?"),
        tags$li("Do they resemble someone you know?"),
        tags$li("Whose stories are being erased?")
      )
    )
  ),

  # 2. Predicted probability for the selected person
  card(
    card_header("Outcome (Y): prolonged detention, 90 days or longer. Predicted probability for the selected person"),
    layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      value_box(
        title = "Booked in before January 20, 2025",
        value = textOutput("p_pre"),
        class = "prob-box", max_height = "105px",
        theme = value_box_theme(bg = "#f4efe6", fg = navy)
      ),
      value_box(
        title = "Booked in on or after January 20, 2025",
        value = textOutput("p_post"),
        class = "prob-box", max_height = "105px",
        theme = value_box_theme(bg = navy, fg = "#ffffff")
      )
    )
  ),

  # 3. Logistic curve
  card(
    card_header("Logistic curve: predicted probability and what actually happened"),
    plotlyOutput("scurve", height = "450px"),
    p(class = "small text-muted",
      "The line is the logistic function, P(Y = 1) = e^z / (1 + e^z), where z is the linear predictor (log odds). ",
      "The two large markers show the selected person before and after January 20, 2025. ",
      "Each gray point is one tenth of the testing data, grouped by z, plotted at the share of that group actually held ",
      "90 days or longer. Points close to the line mean the predictions match what happened."),
    div(style = note_style,
        em("METHODOLOGY NOTE FOR THE USER:"),
        " Keep in mind that these predictions are based on our fitted regression model and represent estimated ",
        "probabilities rather than definitive outcomes. Additionally, the associations displayed should ",
        strong("NOT"), " be interpreted as causal relationships.")
  ),

  # 4. Forest plot
  card(
    card_header("Adjusted odds ratios with 95% confidence intervals"),
    plotlyOutput("forest", height = "430px"),
    p(class = "small text-muted",
      "Points to the right of the dashed line (odds ratio of 1) mean higher odds of prolonged detention ",
      "compared with the reference group. Log scale.")
  ),

  # 5. Policy odds ratio and prediction error
  card(
    layout_columns(
      col_widths = c(6, 6), fill = FALSE,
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

  # 6. Model formula and calculation
  card(
    card_header("Model formula"),
    div(class = "formula-box", uiOutput("formula")),
    h6(style = "margin-top: 12px;", "For the selected person"),
    div(class = "formula-box", uiOutput("calculation"))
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

  model <- reactive(coefs |> filter(model_id == current_id()) |> mutate(beta = log(odds_ratio)))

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
      "citizenship_groupCaribbean and Other" = as.numeric(input$citizenship == "Caribbean and Other"),
      "criminalityConvicted Criminal"        = as.numeric(input$criminality == "Convicted Criminal"),
      "criminalityPending Charges"           = as.numeric(input$criminality == "Pending Charges")
    )
    x[names(x) %in% model()$term]
  })

  b0 <- reactive(model()$beta[model()$term == "(Intercept)"])
  bp <- reactive(model()$beta[model()$term == "trumppost_trump_admin"])

  # Linear predictor z, before and after
  z_values <- reactive({
    b <- model(); x <- person_x()
    z_pre <- b0() + sum(b$beta[match(names(x), b$term)] * x)
    c(pre = z_pre, post = z_pre + bp())
  })

  output$p_pre  <- renderText(sprintf("%.1f%%", 100 * inv_logit(z_values()[["pre"]])))
  output$p_post <- renderText(sprintf("%.1f%%", 100 * inv_logit(z_values()[["post"]])))

  output$formula <- renderUI({
    b <- model() |> filter(term != "(Intercept)") |>
      mutate(order = match(term, names(formula_names))) |> arrange(order)
    lines <- paste0("&", signed(b$beta), "\\,", formula_names[b$term])
    tex <- paste0(
      "$$\\begin{aligned}\\log\\frac{P}{1-P} = z = {} & ", sprintf("{%.3f}", b0()), " \\\\ ",
      paste(lines, collapse = " \\\\ "),
      "\\end{aligned}$$",
      "$$P(\\text{prolonged detention}) = \\frac{e^{z}}{1 + e^{z}}$$"
    )
    withMathJax(
      HTML(tex),
      p(class = "small text-muted", "Each group name equals 1 if it applies to the person and 0 otherwise.")
    )
  })

  output$calculation <- renderUI({
    b <- model(); x <- person_x(); used <- x[x != 0]
    parts <- if (length(used) == 0) "" else paste(
      sprintf("%s \\times %s", signed(b$beta[match(names(used), b$term)]),
              ifelse(names(used) == "age_10", sprintf("%.1f", used), "1")),
      collapse = " ")
    z <- z_values()
    describe <- c(
      if (input$use_age) paste("Age", input$age),
      if (input$use_gender) input$gender,
      if (input$use_citizenship) input$citizenship,
      if (input$use_criminality) input$criminality
    )
    tex <- paste0(
      "$$\\begin{aligned}",
      "z_{\\text{before}} &= ", sprintf("%.3f", b0()), " ", parts, " = ", sprintf("%.3f", z[["pre"]]), " \\\\ ",
      "P_{\\text{before}} &= \\frac{e^{", sprintf("%.3f", z[["pre"]]), "}}{1 + e^{", sprintf("%.3f", z[["pre"]]),
      "}} = ", sprintf("%.1f", 100 * inv_logit(z[["pre"]])), "\\% \\\\[10pt] ",
      "z_{\\text{after}} &= ", sprintf("%.3f", z[["pre"]]), " ", signed(bp()), " \\times 1 = ",
      sprintf("%.3f", z[["post"]]), " \\\\ ",
      "P_{\\text{after}} &= \\frac{e^{", sprintf("%.3f", z[["post"]]), "}}{1 + e^{", sprintf("%.3f", z[["post"]]),
      "}} = ", sprintf("%.1f", 100 * inv_logit(z[["post"]])), "\\%",
      "\\end{aligned}$$"
    )
    withMathJax(
      p(strong("Person: "),
        if (length(describe) == 0) "(no characteristics in the model)" else paste(describe, collapse = ", ")),
      HTML(tex)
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
      p = inv_logit(z)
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
        xaxis = list(title = "z = β0 + β1X1 + ... (log odds)", range = c(-6, 6), zeroline = FALSE,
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
