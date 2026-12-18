# Fine, Thanks

*How satisfied are we, really, and why?*

Live at: https://catdgomez.shinyapps.io/fine_thanks/

A Shiny app exploring life satisfaction (rated 0-10) across ~50 countries, and what moves with it: social connection, health, education and safety. Data from the [OECD Data Explorer](https://data-explorer.oecd.org/).

## Tabs

| Tab | What it does |
|---|---|
| **Scoreboard** | World map and ranking of life satisfaction by period. Search for a country to zoom to it. Click a country to open its card. |
| **The Why** | How strongly each factor correlates with life satisfaction (with 95% CIs). Click a factor to see the countries behind it. |
| **On the Move** | Animated bubble chart of countries moving between 2010-14, 2015-19 and 2020-23. Follow one country. |
| **Year by Year** | Line chart of any measure for up to 8 countries, year by year. Missing years stay blank (dashed lines bridge them). Plus a head-to-head of two years showing who rose or fell. |
| **Country Card** | One country's score, rank and trend, and where it falls on every factor. Compare two countries. |
| **Guess the Score** | A game: see a mystery country's stats, guess its life satisfaction, and score points. |
| **About the Data** | Sources, how the data was combined, a missing-data heatmap and the full table. |

## Running it

```r
# rebuild data/ from the raw OECD files (only needed if those change)
# looks in raw_data/, or in the folder set as OECD_RAW_DATA in .Renviron
source("prep_data.R")

# rebuild the country positions used by the map search (downloads shapes from Natural Earth, public domain)
source("prep_map.R")

shiny::runApp()
```

Packages: shiny, bslib, tidyverse, plotly, DT.

## How the data was combined

- One row per country per year, then averaged into three periods.
- The source datasets split ages differently, so each measure uses its dataset's **all-ages total**: education covers ages 25-64, health covers 15+, and the social measures cover the whole adult population. The age range is part of each variable's name.
- Missing values are left missing, not imputed. Life satisfaction is the sparsest measure: most countries have it only in survey years (2013, 2018, 2021-2023).
- Regional aggregates (OECD, EU25, G20) are excluded.
