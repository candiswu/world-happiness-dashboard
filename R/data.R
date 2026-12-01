# Data loading, data dictionary and per-country averages.
# Shiny sources every file in R/ automatically before app.R runs.

# To refresh the app with a newer World Happiness Report release, put the new
# country-year CSV in data/ and point DATA_FILE at it. load_whr() stops with a
# clear message if any expected column is missing or renamed.
DATA_FILE <- "data/whr-2023.csv"

# Data dictionary: one row per indicator.
#   var        name used in the code
#   source_col column name in the World Happiness Report file
dictionary <- tribble(
  ~var, ~source_col, ~label, ~scale, ~definition,
  "life_ladder", "Life Ladder", "Life Ladder", "0 to 10",
  "Average answer to the Cantril ladder question: imagine a ladder from 0 (worst possible life) to 10 (best possible life); which step are you on?",
  "log_gdp", "Log GDP per capita", "GDP per capita (log)", "log of PPP dollars",
  "Natural log of GDP per capita in purchasing power parity (constant 2017 international dollars), from the World Bank.",
  "social_support", "Social support", "Social Support", "share, 0 to 1",
  "Share of people who say yes to: if you were in trouble, do you have relatives or friends you can count on to help you whenever you need them?",
  "healthy_life_expectancy", "Healthy life expectancy at birth", "Healthy Life Expectancy", "years",
  "Years a newborn can expect to live in good health, based on World Health Organization data.",
  "freedom_of_choice", "Freedom to make life choices", "Freedom of Choice", "share, 0 to 1",
  "Share of people satisfied with their freedom to choose what they do with their life.",
  "generosity", "Generosity", "Generosity", "residual (can be negative)",
  "Donating to charity in the past month, after removing what GDP per capita predicts. Because GDP is already taken out, little relationship with GDP is expected by construction.",
  "perceptions_of_corruption", "Perceptions of corruption", "Perceived Corruption", "share, 0 to 1",
  "Share of people who say corruption is widespread in government and in business (average of the two questions).",
  "positive_affect", "Positive affect", "Positive Affect", "share, 0 to 1",
  "Share of people who experienced laughter, enjoyment and doing something interesting on the previous day.",
  "negative_affect", "Negative affect", "Negative Affect", "share, 0 to 1",
  "Share of people who experienced worry, sadness and anger on the previous day."
)

label_of <- function(v) dictionary$label[match(v, dictionary$var)]

load_whr <- function(path = DATA_FILE) {
  raw <- read_csv(path, show_col_types = FALSE,
                  locale = locale(encoding = "UTF-8"))
  needed <- c("Country name", "year", dictionary$source_col)
  missing <- setdiff(needed, names(raw))
  if (length(missing) > 0) {
    stop("The data file is missing expected columns: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  raw |>
    select(country = `Country name`, year,
           all_of(setNames(dictionary$source_col, dictionary$var))) |>
    arrange(country, year)
}
