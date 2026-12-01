# World Happiness Dashboard
# Packages (R/00_packages.R), data loading and the data dictionary (R/data.R)
# and the visual theme (R/theme.R) are loaded automatically by Shiny before
# this file runs.

whr <- load_whr()

year_min <- min(whr$year)
year_max <- max(whr$year)
countries <- sort(unique(whr$country))
indicator_vars <- setdiff(dictionary$var, "log_gdp")
indicator_choices <- setNames(indicator_vars, label_of(indicator_vars))

describe_r <- function(r) {
  a <- abs(r)
  s <- if (a >= 0.7) "strong" else if (a >= 0.4) "moderate" else
    if (a >= 0.2) "weak" else "little to no"
  if (a < 0.2) s else paste(s, if (r > 0) "positive" else "negative")
}

dt_options <- list(pageLength = 8, lengthChange = FALSE, scrollX = TRUE,
                   dom = "ftip")

# ---- UI ---------------------------------------------------------------------

explore_panel <- nav_panel(
  "Explore",
  layout_sidebar(
    sidebar = sidebar(
      width = 290,
      p(class = "lede", "How do well-being measures relate to income? Each
        dot is one country, averaged over the years you pick."),
      selectInput("ex_var", "Indicator", indicator_choices,
                  selected = "social_support"),
      sliderInput("ex_years", "Years", year_min, year_max,
                  value = c(year_min, year_max), step = 1, sep = ""),
      selectizeInput("ex_highlight", "Highlight countries", countries,
                     multiple = TRUE,
                     options = list(placeholder = "Type a country")),
      p(class = "note", "GDP is on a log scale: each step to the right is a
        multiple of income, not a fixed dollar amount.")
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE,
           card_header(textOutput("ex_title", inline = TRUE)),
           plotlyOutput("ex_scatter", height = "430px")),
      card(card_header("About this indicator"), uiOutput("ex_about"))
    ),
    card(card_header("Countries in this view"), DTOutput("ex_table", fill = FALSE))
  )
)

trends_panel <- nav_panel(
  "Trends",
  layout_sidebar(
    sidebar = sidebar(
      width = 290,
      p(class = "lede", "Follow one indicator over time and compare countries
        with the typical range."),
      selectInput("tr_var", "Indicator", indicator_choices,
                  selected = "social_support"),
      selectizeInput("tr_countries", "Countries (up to 5)", countries,
                     multiple = TRUE, selected = c("United States", "China"),
                     options = list(maxItems = 5)),
      sliderInput("tr_years", "Years", year_min, year_max,
                  value = c(year_min, year_max), step = 1, sep = ""),
      p(class = "note", "Shaded band: the middle half of countries surveyed
        that year. Grey line: the median.")
    ),
    card(full_screen = TRUE,
         card_header(textOutput("tr_title", inline = TRUE)),
         plotlyOutput("tr_lines", height = "380px")),
    card(card_header("Countries surveyed each year"),
         plotlyOutput("tr_counts", height = "160px"),
         p(class = "note", "Fewer countries were surveyed in 2005 and in 2020
           to 2022, so the band in those years describes a different set of
           countries."))
  )
)

data_panel <- nav_panel(
  "Data",
  layout_columns(
    col_widths = c(7, 5),
    card(card_header("Share of countries missing each indicator, by year"),
         plotlyOutput("dq_heatmap", height = "330px")),
    card(card_header("What is missing"), uiOutput("dq_notes"))
  ),
  card(card_header("Data dictionary"), DTOutput("dictionary_table", fill = FALSE),
       fill = FALSE),
  card(card_header("About this project"), uiOutput("about_text"), fill = FALSE)
)

ui <- page_navbar(
  title = "World Happiness & GDP",
  theme = app_theme,
  fillable = FALSE,
  explore_panel, trends_panel, data_panel,
  nav_spacer(),
  nav_item(span(class = "credit",
                "UCSB team project, 2024. Improved by Candis Wu, 2026."))
)

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  # ---- Explore --------------------------------------------------------------

  # One row per country. GDP and the indicator are averaged over the SAME
  # survey years, so a country is never compared using different years.
  ex_data <- reactive({
    v <- input$ex_var
    whr |>
      filter(between(year, input$ex_years[1], input$ex_years[2]),
             !is.na(log_gdp), !is.na(.data[[v]])) |>
      group_by(country) |>
      summarize(log_gdp = mean(log_gdp), value = mean(.data[[v]]),
                n_years = n(), first_year = min(year), last_year = max(year),
                .groups = "drop")
  })

  # Countries surveyed in these years that drop out because GDP or the
  # indicator is missing.
  ex_dropped <- reactive({
    in_range <- unique(whr$country[between(whr$year, input$ex_years[1],
                                           input$ex_years[2])])
    setdiff(in_range, ex_data()$country)
  })

  output$ex_title <- renderText({
    paste0(label_of(input$ex_var), " vs. GDP per capita, ",
           input$ex_years[1], "-", input$ex_years[2])
  })

  output$ex_scatter <- renderPlotly({
    d <- ex_data()
    validate(need(nrow(d) >= 3, "Not enough countries in this year range."))
    fit <- lm(value ~ log_gdp, data = d)
    line <- tibble(log_gdp = range(d$log_gdp))
    line$value <- predict(fit, newdata = line)
    d$hover <- sprintf(
      "<b>%s</b><br>GDP per capita: %s<br>%s: %.3f<br>%d survey years (%d-%d)",
      d$country, dollars(exp(d$log_gdp)), label_of(input$ex_var), d$value,
      d$n_years, d$first_year, d$last_year)
    hl <- filter(d, country %in% input$ex_highlight)

    p <- plot_ly(d, x = ~log_gdp, y = ~value, text = ~hover,
                 hoverinfo = "text", type = "scatter", mode = "markers",
                 marker = list(color = pal$teal, opacity = 0.55, size = 8)) |>
      add_lines(data = line, x = ~log_gdp, y = ~value, inherit = FALSE,
                line = list(color = pal$muted, dash = "dot", width = 1.5),
                hoverinfo = "skip")
    if (nrow(hl) > 0) {
      p <- p |>
        add_markers(data = hl, x = ~log_gdp, y = ~value, text = ~hover,
                    hoverinfo = "text", inherit = FALSE,
                    marker = list(color = pal$accent, size = 11)) |>
        add_annotations(data = hl, x = ~log_gdp, y = ~value, text = ~country,
                        showarrow = FALSE, yshift = 16,
                        bgcolor = "rgba(250,248,244,0.9)",
                        font = list(color = pal$accent, size = 12))
    }
    p |>
      style_plot() |>
      layout(xaxis = list(title = "GDP per capita (PPP, log scale)",
                          tickvals = log(gdp_ticks),
                          ticktext = dollars(gdp_ticks)),
             yaxis = list(title = label_of(input$ex_var)))
  })

  output$ex_about <- renderUI({
    d <- ex_data()
    req(nrow(d) >= 3)
    r <- cor(d$log_gdp, d$value)
    row <- dictionary[dictionary$var == input$ex_var, ]
    dropped <- ex_dropped()
    tagList(
      p(row$definition),
      p(class = "note", "Scale: ", row$scale),
      div(class = "stat", sprintf("r = %.2f", r)),
      p(sprintf("A %s linear relationship with log GDP across %d countries.",
                describe_r(r), nrow(d))),
      if (input$ex_var == "generosity")
        p(class = "note", "Generosity is already adjusted for GDP, so a
          correlation near zero is expected."),
      if (length(dropped) > 0)
        p(class = "note", strong(length(dropped), " not shown: "),
          paste(dropped, collapse = ", "),
          " (GDP or this indicator missing in these years)."),
      p(class = "note", "A correlation between country averages does not
        mean income causes the indicator.")
    )
  })

  output$ex_table <- renderDT({
    d <- ex_data() |>
      arrange(desc(log_gdp)) |>
      transmute(Country = country,
                `GDP per capita` = dollars(exp(log_gdp)),
                !!label_of(input$ex_var) := round(value, 3),
                `Survey years` = n_years,
                Span = paste0(first_year, "-", last_year))
    datatable(d, rownames = FALSE, options = dt_options,
              class = "compact hover")
  })

  # ---- Trends ---------------------------------------------------------------

  tr_data <- reactive({
    whr |>
      filter(between(year, input$tr_years[1], input$tr_years[2])) |>
      select(country, year, value = all_of(input$tr_var)) |>
      filter(!is.na(value))
  })

  output$tr_title <- renderText(paste(label_of(input$tr_var), "over time"))

  output$tr_lines <- renderPlotly({
    d <- tr_data()
    validate(need(nrow(d) > 0, "No data in this range."))
    band <- d |>
      group_by(year) |>
      summarize(lo = quantile(value, 0.25), mid = median(value),
                hi = quantile(value, 0.75), n = n(), .groups = "drop")
    colors <- c(pal$accent, pal$teal, "#8C6D9E", "#B59A3B", "#4F7FA8")

    p <- plot_ly(band, x = ~year) |>
      add_ribbons(ymin = ~lo, ymax = ~hi, fillcolor = pal$band,
                  line = list(width = 0), hoverinfo = "skip") |>
      add_lines(y = ~mid, line = list(color = pal$muted, width = 1.5),
                text = ~sprintf("Median of %d countries: %.3f", n, mid),
                hoverinfo = "text")
    for (i in seq_along(input$tr_countries)) {
      ci <- filter(d, country == input$tr_countries[i])
      if (nrow(ci) == 0) next
      p <- p |>
        add_trace(data = ci, x = ~year, y = ~value, type = "scatter",
                  mode = "lines+markers", inherit = FALSE,
                  line = list(color = colors[i], width = 2.5),
                  marker = list(color = colors[i], size = 6),
                  text = ~sprintf("<b>%s</b> %d: %.3f", country, year, value),
                  hoverinfo = "text") |>
        add_annotations(x = max(ci$year), y = ci$value[which.max(ci$year)],
                        text = input$tr_countries[i], showarrow = FALSE,
                        xanchor = "left", xshift = 6,
                        font = list(color = colors[i], size = 12))
    }
    p |>
      style_plot() |>
      layout(xaxis = list(title = "", dtick = 2,
                          range = c(input$tr_years[1] - 0.5,
                                    input$tr_years[2] + 0.5)),
             yaxis = list(title = label_of(input$tr_var)),
             margin = list(r = 110))
  })

  output$tr_counts <- renderPlotly({
    d <- count(tr_data(), year)
    plot_ly(d, x = ~year, y = ~n, type = "bar",
            marker = list(color = pal$teal, opacity = 0.6),
            text = ~sprintf("%d: %d countries", year, n),
            hoverinfo = "text", textposition = "none") |>
      style_plot() |>
      layout(xaxis = list(title = "", dtick = 2),
             yaxis = list(title = "Countries"),
             margin = list(t = 5, b = 30))
  })

  # ---- Data -----------------------------------------------------------------

  output$dq_heatmap <- renderPlotly({
    m <- whr |>
      pivot_longer(all_of(dictionary$var), names_to = "var") |>
      group_by(var, year) |>
      summarize(pct = 100 * mean(is.na(value)), n = n(), .groups = "drop") |>
      mutate(label = factor(label_of(var), levels = rev(dictionary$label)))
    plot_ly(m, x = ~year, y = ~label, z = ~pct, type = "heatmap",
            colorscale = list(c(0, pal$bg), c(0.25, "#E9C2AC"), c(1, pal$accent)),
            zmin = 0, zmax = 40, xgap = 2, ygap = 2,
            text = ~sprintf("%s, %d<br>%.0f%% of %d countries missing",
                            label, year, pct, n),
            hoverinfo = "text",
            colorbar = list(title = "% missing", ticksuffix = "%")) |>
      style_plot() |>
      layout(xaxis = list(title = "", dtick = 2), yaxis = list(title = ""),
             margin = list(l = 160))
  })

  output$dq_notes <- renderUI({
    never <- function(v) {
      whr |> group_by(country) |>
        summarize(none = all(is.na(.data[[v]])), .groups = "drop") |>
        filter(none) |> pull(country) |> paste(collapse = ", ")
    }
    per_country <- count(whr, country)
    per_year <- count(whr, year)
    tags$ul(
      tags$li(sprintf("%s country-year rows, %d countries, %d to %d.",
                      format(nrow(whr), big.mark = ","), length(countries),
                      year_min, year_max)),
      tags$li(sprintf("No country was surveyed every year; %d have 3 or fewer years.",
                      sum(per_country$n <= 3))),
      tags$li(sprintf("Only %d countries in %d. Coverage also drops in 2020 to 2022.",
                      per_year$n[per_year$year == year_min], year_min)),
      tags$li(paste0("Perceived corruption was never measured in ",
                     never("perceptions_of_corruption"), ".")),
      tags$li(paste0("Healthy life expectancy is missing for ",
                     never("healthy_life_expectancy"), ".")),
      tags$li(paste0("GDP is missing for ", never("log_gdp"),
                     ", so they drop out of every GDP comparison."))
    )
  })

  output$dictionary_table <- renderDT({
    miss <- vapply(dictionary$var, function(v) sum(is.na(whr[[v]])), 0)
    d <- dictionary |>
      transmute(Indicator = label, `Source column` = source_col,
                Scale = scale, Definition = definition, `Missing rows` = miss)
    datatable(d, rownames = FALSE, class = "compact",
              options = list(dom = "t", pageLength = 20, scrollX = TRUE))
  })

  output$about_text <- renderUI({
    markdown(sprintf("
**Data.** World Happiness Report 2023, one row per country per year
(%d to %d). Survey measures come from the Gallup World Poll, GDP from the
World Bank and healthy life expectancy from the WHO.

**Key choice.** In Explore, GDP and the indicator are averaged over the same
survey years for each country, so countries are compared on matching years.

**Limitations.** Country averages hide change over time and differences
within countries. A country surveyed once counts the same as one surveyed 17
times. Correlations are descriptive, not causal.

**Updating the data.** Save a newer country-year file in `data/` and change
`DATA_FILE` in `R/data.R`. The app checks for the expected columns when it
starts.

**Credits.** Original app and report: UCSB PSTAT 100 team project, Spring
2024, by Candis Wu (project lead) and three teammates. Improved by Candis Wu
in 2026: trends view, data-quality view, data dictionary, corrected GDP
labels and a cleaner layout.
", year_min, year_max))
  })
}

shinyApp(ui, server)
