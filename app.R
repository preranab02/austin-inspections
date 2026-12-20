# Austin Food Establishment Inspection Scores (2025) - Shiny App
# Author: Prerana Banda
library(shiny)
library(bslib)
library(tidyverse)
library(lubridate)

# ------------------------------------------------------------------
# DATA PREP (same cleaning steps as Project 1)
# ------------------------------------------------------------------
raw <- read_csv("Food_Establishment_Inspection_Scores_20261217.csv", show_col_types = FALSE)

clean_df <- raw %>%
  rename(score = Score, zip_raw = `Zip Code`, date_raw = `Inspection Date`,
         category_raw = InspectionScoreCategory) %>%
  mutate(inspection_date = mdy(date_raw),
         year = year(inspection_date),
         month_num = month(inspection_date),
         month = month(inspection_date, label = TRUE),
         zip = str_sub(zip_raw, 1, 5)) %>%
  filter(year == 2025, !is.na(score), !is.na(zip))

clean_df$category <- case_when(
  str_detect(clean_df$category_raw, "Red")    ~ "Red (under 70)",
  str_detect(clean_df$category_raw, "Yellow") ~ "Yellow (70-89)",
  str_detect(clean_df$category_raw, "Green")  ~ "Green (90+)",
  TRUE ~ NA_character_)
clean_df$category <- factor(clean_df$category,
  levels = c("Red (under 70)", "Yellow (70-89)", "Green (90+)"))

clean_df$season <- case_when(
  clean_df$month_num %in% c(12, 1, 2) ~ "Winter",
  clean_df$month_num %in% 3:5         ~ "Spring",
  clean_df$month_num %in% 6:8         ~ "Summer",
  TRUE                                ~ "Fall")
clean_df$season <- factor(clean_df$season, levels = c("Winter", "Spring", "Summer", "Fall"))
clean_df$month <- factor(as.character(clean_df$month), levels = month.abb)

# keep the 15 ZIP codes with the most inspections
top_zips <- clean_df %>% count(zip, sort = TRUE) %>% slice_head(n = 15) %>% pull(zip)
df <- clean_df %>% filter(zip %in% top_zips) %>% mutate(zip = factor(zip, levels = sort(top_zips)))

# results saved by austin_model.R (NULL if the model has not been run yet)
res <- if (file.exists("model_results.rds")) readRDS("model_results.rds") else NULL

# ------------------------------------------------------------------
# LOOKUPS
# ------------------------------------------------------------------
var_choices <- c("Inspection score (numeric)" = "score",
                 "ZIP code (top 15)"          = "zip",
                 "Month"                      = "month",
                 "Season"                     = "season",
                 "Score category (Red/Yellow/Green)" = "category")
var_labels <- c(score = "Inspection score", zip = "ZIP code", month = "Month",
                season = "Season", category = "Score category")

# real inspection-color scheme
cat_colors <- c("Red (under 70)" = "#D73027", "Yellow (70-89)" = "#F2C500", "Green (90+)" = "#2E9E4F")

color_choices <- c("Orange" = "#E8710A", "Blue" = "#2B6CB0", "Purple" = "#6B46C1",
                   "Teal" = "#0F8B8D", "Gray" = "#4A5568")

# ------------------------------------------------------------------
# UI
# ------------------------------------------------------------------
ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  titlePanel("Austin Restaurant Health Inspection Scores (2025)"),
  tabsetPanel(
    tabPanel("Explore the data",
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("1. Choose variable(s)"),
      selectInput("var1", "First variable (required):",
                  choices = var_choices, selected = "score"),
      selectInput("var2", "Second variable (optional):",
                  choices = c("None - show one variable only" = "none", var_choices),
                  selected = "none"),
      helpText("One variable makes a single-variable graph. Two different variables make a",
               "multi-variable graph. Score + a category compares scores across groups;",
               "two categories show how inspections are split between them."),
      hr(),
      h4("2. Filter the data"),
      sliderInput("score_range", "Show inspections with scores between:",
                  min = 0, max = 100, value = c(0, 100), step = 1),
      selectInput("zip_filter", "Show only this ZIP code:",
                  choices = c("All ZIP codes" = "all", levels(df$zip)), selected = "all"),
      checkboxGroupInput("seasons", "Show only these seasons:",
                         choices = levels(df$season), selected = levels(df$season), inline = TRUE),
      helpText("Every graph and table on the right uses only the inspections that pass these filters."),
      hr(),
      h4("3. Customize the graph"),
      selectInput("color", "Graph color (used when the graph is not already colored by a variable):",
                  choices = color_choices),
      conditionalPanel(
        condition = "input.var1 == 'score' | input.var2 == 'score'",
        checkboxInput("show_mean", "Mark the mean on the graph", FALSE)
      ),
      conditionalPanel(
        condition = "input.var2 == 'none' & input.var1 != 'score'",
        checkboxInput("show_labels", "Show the count on each bar", FALSE)
      ),
      conditionalPanel(
        condition = "input.var2 != 'none' & input.var1 != 'score' & input.var2 != 'score'",
        checkboxInput("show_pct", "Show percentages instead of counts", FALSE)
      )
    ),
    mainPanel(
      width = 8,
      card(
        card_header("About this app"),
        p("Austin Public Health scores each food establishment inspection from 0 to 100.",
          "Scores of 90+ are Green, 70-89 are Yellow, and under 70 are Red.",
          "Use the side panel to pick variables, filter the data, and change the graph.",
          "The graph and statistics below update automatically.")
      ),
      card(
        card_header("Graph"),
        textOutput("var_warning"),
        textOutput("n_shown"),
        textOutput("plot_desc"),
        plotOutput("plot", height = "450px")
      ),
      card(
        card_header("Descriptive statistics"),
        textOutput("stat_desc"),
        div(style = "overflow-x: auto;", tableOutput("stats"))
      ),
      card(
        card_header("About the data"),
        p("Data: ", a("Food Establishment Inspection Scores",
          href = "https://data.austintexas.gov/Health-and-Community-Services/Food-Establishment-Inspection-Scores/ecmv-9xxi/data_preview",
          target = "_blank"),
          ", Austin Public Health, City of Austin Open Data Portal (downloaded Dec 17, 2026).",
          "Only 2025 inspections in the 15 ZIP codes with the most inspections are used."),
        tags$img(src = "austin_food.jpg", width = "50%", alt = "Ribbed corn at Arriba Abajo, Austin"),
        p("Photo: Banda, P. (2026). Ribbed Corn at Arriba Abajo, Austin, TX [Photograph].")
      )
    )
  )
    ),
    tabPanel("Predict low scores",
      br(),
      if (is.null(res)) {
        card(card_header("Model not found"),
             p("Run austin_model.R once to create model_results.rds, then restart this app."))
      } else {
        tagList(
          card(
            card_header("About the model"),
            p(paste0("This tab predicts whether an inspection scores below ", res$threshold,
                     " (anything that is not Green) using only ZIP code, season, and inspection type.",
                     " It was trained on ", format(res$n, big.mark = ","), " inspections from 2025; ",
                     round(100 * res$base_rate), "% of them scored below ", res$threshold, ".")),
            p("Models are compared with 10-fold cross-validation grouped by restaurant, so no restaurant",
              "is in both the training and validation data. The baseline gives every inspection the same",
              "predicted risk (the overall low-score rate), so it is the model to beat. AUC of 0.5 means",
              "no better than guessing; 1.0 is perfect.")
          ),
          card(
            card_header("How well do the models do?"),
            div(style = "overflow-x: auto;", tableOutput("model_table")),
            plotOutput("roc_plot", height = "380px")
          ),
          card(
            card_header("Try the logistic model"),
            fluidRow(
              column(4, selectInput("p_zip", "ZIP code (Other = less common ZIPs):", res$levels$zip)),
              column(4, selectInput("p_season", "Season:", res$levels$season)),
              column(4, selectInput("p_type", "Inspection type:", res$levels$insp_type))
            ),
            h4(textOutput("pred_text")),
            helpText("This is a statistical estimate for inspections in general. It says nothing about",
                     "any particular restaurant, and the model is only modestly better than the baseline.")
          )
        )
      }
    )
  )
)

# ------------------------------------------------------------------
# SERVER
# ------------------------------------------------------------------
server <- function(input, output) {

  # the inspections that pass all of the filters
  filtered <- reactive({
    validate(need(length(input$seasons) >= 1, "Please select at least one season."))
    d <- df %>%
      filter(score >= input$score_range[1], score <= input$score_range[2],
             season %in% input$seasons)
    if (input$zip_filter != "all") {
      d <- d %>% filter(zip == input$zip_filter)
    }
    validate(need(nrow(d) > 0, "No inspections match these filters. Try widening them."))
    droplevels(d)
  })

  # the variable(s) the user picked
  chosen <- reactive({
    v <- c(input$var1, input$var2)
    v <- v[v != "none"]
    validate(need(length(unique(v)) == length(v), FALSE))
    v
  })

  output$var_warning <- renderText({
    if (input$var2 != "none" && input$var1 == input$var2) {
      "Please choose two different variables, or set the second variable to None."
    }
  })

  output$n_shown <- renderText({
    d <- filtered()
    paste0("Showing ", format(nrow(d), big.mark = ","), " of ", format(nrow(df), big.mark = ","),
           " inspections after applying your filters.")
  })

  # ---------------- description text ----------------
  output$plot_desc <- renderText({
    vars <- chosen()
    has_num <- "score" %in% vars
    cats <- vars[vars != "score"]
    if (length(vars) == 1 && has_num) {
      "Single-variable graph: a histogram. Each bar counts the inspections with scores in a 2-point range; taller bars mean more inspections."
    } else if (length(vars) == 1) {
      paste0("Single-variable graph: a bar chart. Each bar is the number of inspections in one category of ", var_labels[cats[1]], ".")
    } else if (has_num) {
      paste0("Multi-variable graph: boxplots of inspection score for each ", var_labels[cats[1]],
             ". The box holds the middle 50% of scores, the line is the median, and dots are unusually low or high scores.")
    } else {
      paste0("Multi-variable graph: stacked bars. Each bar is one ", var_labels[cats[1]],
             " and the colors show how its inspections split by ", var_labels[cats[2]], ".")
    }
  })

  # ---------------- the graph ----------------
  output$plot <- renderPlot({
    d <- filtered()
    vars <- chosen()
    has_num <- "score" %in% vars
    cats <- vars[vars != "score"]
    # if the Red/Yellow/Green category is one of two categories, make it the color variable
    if (length(cats) == 2 && cats[1] == "category") cats <- c(cats[2], cats[1])
    if (length(cats) >= 1) d$x_var <- d[[cats[1]]]
    if (length(cats) == 2) d$g_var <- d[[cats[2]]]
    col <- input$color

    base <- theme_minimal(base_size = 15) +
      theme(plot.title = element_text(face = "plain"),
            axis.text.x = element_text(angle = 30, hjust = 1))

    if (length(cats) == 0) {
      # one numeric variable: histogram
      p <- ggplot(d, aes(x = score)) +
        geom_histogram(binwidth = 2, fill = col, color = "white") +
        labs(title = "Distribution of Inspection Scores",
             x = "Inspection score (0-100)", y = "Number of inspections") + base
      if (isTRUE(input$show_mean)) {
        p <- p + geom_vline(xintercept = mean(d$score), linetype = "dashed", linewidth = 1) +
          labs(subtitle = paste("Mean score (dashed line):", round(mean(d$score), 1)))
      }
    } else if (has_num) {
      # score + one category: boxplots
      if (cats[1] == "category") {
        p <- ggplot(d, aes(x = x_var, y = score, fill = x_var)) +
          geom_boxplot(outlier.alpha = 0.3) +
          scale_fill_manual(values = cat_colors, guide = "none")
      } else {
        p <- ggplot(d, aes(x = x_var, y = score)) +
          geom_boxplot(fill = col, alpha = 0.7, outlier.alpha = 0.3)
      }
      p <- p + labs(title = paste("Inspection Score by", var_labels[cats[1]]),
                    x = var_labels[cats[1]], y = "Inspection score (0-100)") + base
      if (isTRUE(input$show_mean)) {
        p <- p + stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
          labs(subtitle = paste("Overall mean score:", round(mean(d$score), 1), "(white diamonds mark each group's mean)"))
      }
    } else if (length(cats) == 1) {
      # one category: bar chart
      if (cats[1] == "category") {
        p <- ggplot(d, aes(x = x_var, fill = x_var)) + geom_bar() +
          scale_fill_manual(values = cat_colors, guide = "none")
      } else {
        p <- ggplot(d, aes(x = x_var)) + geom_bar(fill = col)
      }
      p <- p + labs(title = paste("Number of Inspections by", var_labels[cats[1]]),
                    x = var_labels[cats[1]], y = "Number of inspections") + base
      if (isTRUE(input$show_labels)) {
        p <- p + geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3)
      }
    } else {
      # two categories: stacked bars
      use_pct <- isTRUE(input$show_pct)
      pos <- if (use_pct) "fill" else "stack"
      p <- ggplot(d, aes(x = x_var, fill = g_var)) + geom_bar(position = pos)
      if (cats[2] == "category") {
        p <- p + scale_fill_manual(values = cat_colors)
      } else {
        p <- p + scale_fill_brewer(palette = "Set3")
      }
      if (use_pct) p <- p + scale_y_continuous(labels = scales::percent)
      p <- p + labs(title = paste(if (use_pct) "Share of Inspections by" else "Number of Inspections by",
                                  var_labels[cats[1]], "and", var_labels[cats[2]]),
                    x = var_labels[cats[1]],
                    y = if (use_pct) "Percent of inspections" else "Number of inspections",
                    fill = var_labels[cats[2]]) + base
    }
    p
  })

  # ---------------- statistics ----------------
  output$stat_desc <- renderText({
    vars <- chosen()
    has_num <- "score" %in% vars
    if (has_num && length(vars) == 1) {
      "Summary statistics for inspection score (n = number of inspections, SD = standard deviation, Q1/Q3 = 25th/75th percentiles)."
    } else if (has_num) {
      "Summary statistics of inspection score within each group."
    } else if (length(vars) == 1) {
      "Number and percent of inspections in each group."
    } else {
      "Number of inspections for every combination of the two variables (rows = first variable, columns = second variable)."
    }
  })

  output$stats <- renderTable({
    d <- filtered()
    vars <- chosen()
    has_num <- "score" %in% vars
    cats <- vars[vars != "score"]

    if (length(cats) == 0) {
      data.frame(n = nrow(d), Mean = round(mean(d$score), 1), Median = median(d$score),
                 SD = round(sd(d$score), 1), Min = min(d$score),
                 Q1 = quantile(d$score, 0.25), Q3 = quantile(d$score, 0.75), Max = max(d$score))
    } else if (has_num) {
      d$x_var <- d[[cats[1]]]
      out <- d %>% group_by(x_var) %>%
        summarize(n = n(), Mean = round(mean(score), 1), Median = median(score),
                  SD = round(sd(score), 1), Min = min(score),
                  Q1 = quantile(score, 0.25), Q3 = quantile(score, 0.75), Max = max(score))
      out$x_var <- as.character(out$x_var)
      names(out)[1] <- var_labels[[cats[1]]]
      out
    } else if (length(cats) == 1) {
      d$x_var <- d[[cats[1]]]
      out <- d %>% count(x_var) %>% mutate(Percent = round(100 * n / sum(n), 1))
      out$x_var <- as.character(out$x_var)
      names(out) <- c(var_labels[[cats[1]]], "Number of inspections", "Percent")
      out
    } else {
      tab <- as.data.frame.matrix(table(d[[cats[1]]], d[[cats[2]]]))
      out <- cbind(rownames(tab), tab)
      names(out)[1] <- var_labels[[cats[1]]]
      out
    }
  }, digits = 1, rownames = FALSE)
  # ---------------- prediction tab ----------------
  output$model_table <- renderTable({
    req(res)
    nice <- c(baseline = "Baseline (same risk for all)", logistic = "Logistic regression",
              forest = "Random forest")
    cv <- res$cv; te <- res$test
    data.frame(
      Model = nice[as.character(cv$model)],
      `CV AUC` = sprintf("%.3f (SE %.3f)", cv$AUC_mean, cv$AUC_se),
      `CV Brier` = sprintf("%.3f", cv$Brier_mean),
      `CV accuracy` = sprintf("%.1f%%", 100 * cv$Accuracy_mean),
      `Test AUC` = sprintf("%.3f", te$AUC[match(as.character(cv$model), te$model)]),
      check.names = FALSE)
  }, align = "lcccc")

  output$roc_plot <- renderPlot({
    req(res)
    nice <- c(baseline = "Baseline", logistic = "Logistic regression", forest = "Random forest")
    r <- res$roc
    r$model <- factor(nice[r$model], levels = nice)
    ggplot(r, aes(fpr, tpr, color = model)) +
      geom_abline(linetype = "dashed", color = "gray60") +
      geom_line(linewidth = 1) +
      coord_equal() +
      labs(title = paste0("ROC curves on held-out restaurants (low score = below ", res$threshold, ")"),
           x = "False positive rate", y = "True positive rate", color = NULL) +
      theme_minimal(base_size = 15)
  })

  output$pred_text <- renderText({
    req(res, input$p_zip, input$p_season, input$p_type)
    new <- data.frame(zip = factor(input$p_zip, levels = res$levels$zip),
                      season = factor(input$p_season, levels = res$levels$season),
                      insp_type = factor(input$p_type, levels = res$levels$insp_type))
    p <- predict(res$fit, newdata = new, type = "response")
    paste0("Estimated chance of a score below ", res$threshold, ": ", round(100 * p), "%")
  })
}

shinyApp(ui, server)
