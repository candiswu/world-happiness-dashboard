# World Happiness & GDP Dashboard

An interactive R Shiny dashboard for exploring how national well-being
indicators (social support, healthy life expectancy, freedom of choice and
others) relate to income, how they change over time, and where the data has
gaps.

![Explore tab: social support vs. GDP per capita, with the United States and China highlighted](docs/screenshot.png)

## The question

How do life evaluations, social conditions and emotions relate to GDP per
capita across countries, and how much should we trust each comparison given
what the data is missing?

## What you can do

- **Explore:** pick an indicator such as Social Support and a year range.
  Each dot is a country; hover for its values and how many survey years it
  has. The side panel gives the definition, the correlation with GDP, and
  which countries dropped out because of missing data.
- **Trends:** follow one indicator over time for up to five countries
  against the middle half of all countries, and see how many countries were
  surveyed each year.
- **Data:** a heatmap of missing values by indicator and year, a summary of
  the biggest gaps, and a data dictionary.

For example: select **Social Support**, highlight **United States** and
**China**, then switch to **Trends** to see that China's social support rose
from about 0.75 in 2006 to 0.86 in 2021, catching up with the global median.

## Run it

Requires R (4.1 or later).

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr", "plotly", "DT"))
shiny::runApp()
```

Run `shiny::runApp()` from the project folder. The app loads everything in
`R/` automatically, then `app.R`.

| File | What it does |
|---|---|
| `app.R` | Layout of the three tabs and the server logic for each chart |
| `R/data.R` | Loads and checks the data file; data dictionary |
| `R/theme.R` | Colors, fonts and shared plot style |
| `R/00_packages.R` | Packages |

## Data

`data/whr-2023.csv` is the
[World Happiness Report 2023](https://worldhappiness.report/ed/2023/)
country-year data, downloaded from a copy on Kaggle: one row per country per
year, 165 countries, 2005 to 2022. Survey measures come from the Gallup World
Poll, GDP per capita from the World Bank and healthy life expectancy from the
WHO. All credit for the data goes to the World Happiness Report.

To update the data, save a newer country-year file in `data/` and change
`DATA_FILE` in `R/data.R`. The app stops with a clear message if an
expected column is missing.

## One analytical choice

Countries are surveyed in different years, and GDP or an indicator is
sometimes missing in a given year. In Explore, GDP and the indicator are
averaged **over the same survey years for each country**, so a country is
never compared using its GDP from one set of years and its well-being from
another.

## One limitation

Each country is reduced to an average, and a country surveyed once counts
the same as one surveyed 17 times. Coverage also changes over time (27
countries in 2005, fewer during 2020 to 2022), so trends partly reflect
which countries were surveyed. All relationships shown are correlations,
not causal effects.

## Credits

Original dashboard and report: UCSB PSTAT 100 team project, Spring 2024, by
Candis Wu (project lead) and three teammates.

### 2026 improvements by Candis Wu

The first commit in this repository is the original course submission.
Changes since then:

- Fixed a misleading label: the "GDP" values were log GDP per capita. Axes
  now show dollar amounts on a log scale.
- Averaged GDP and each indicator over matching years for each country.
- Listed which countries drop out of each view because of missing data.
- Added the Trends tab, the Data tab (missing-data heatmap, data
  dictionary) and hover details.
- Removed an unneeded package, fixed text encoding, and split the code into
  data, theme and app files so it runs from a fresh clone.
- Redesigned the layout.
