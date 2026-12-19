# Can You Buy Your Way to Safety?

**Money, playing style and newly promoted clubs in the Premier League, 2016/17 to 2024/25**

**[View the live interactive report](https://shlokrawal.shinyapps.io/Stat_3280_PL_Project_Shlok_Rawal/)**

A data story built in R that asks whether transfer spending buys Premier League success. It covers 180 club-seasons (20 clubs over 9 seasons) and makes its case in three parts:

1. **Money:** spending is only loosely linked to where clubs finish.
2. **Strengths:** the best teams are balanced and keep the ball. The worst defend a lot and create little.
3. **Newly promoted clubs:** they face much worse odds, especially on small budgets.

## What's inside

- **8 visualizations** built with ggplot2 and plotly, including an animated season-by-season chart, a heat map of standardized team stats, and an xG vs. goals comparison
- **2 Shiny apps**
  - `app1.R`: compare one or two clubs against the rest of the league on any stat
  - `app2.R`: explore how spending relates to results
- **A data-cleaning pipeline** (`clean_pl_data.R`) that combines club stats, league tables and transfer data into one table, `pl_clean.csv`
- **A colorblind-safe design system** (`theme_pl.R`) using the Okabe-Ito palette, with redundant shape encoding

## Data quality decisions

- Four club-seasons had every statistic recorded as 0, which means the data was missing. I recoded them as NA.
- Shots on target was exactly half of shots in every row, so it carried no information and I dropped it.
- xG is only complete for 2024/25, so it's used only for that season.
- The 2024/25 table and transfer window were incomplete, so the points and spending charts stop at 2023/24.

See `design_choices.pdf` for the full reasoning behind every chart and design choice.

## Run it locally

```r
install.packages(c("tidyverse", "scales", "ggrepel", "plotly", "shiny", "rmarkdown"))
rmarkdown::run("stories_we_tell.Rmd")
```

The report and apps read `pl_clean.csv`, which is included. To rebuild it from scratch, download the raw data from the sources below and run `clean_pl_data.R`.

## Data sources

- [Premier League data from 2016 to 2025](https://www.kaggle.com/datasets/danielijezie/premier-league-data-from-2016-to-2024), Daniel Ijezie (Kaggle)
- [English Premier League Player Transactions](https://www.kaggle.com/datasets/charleyyeung/english-premier-league-player-transactions), Charley Yeung (Kaggle)

## Tools

R, tidyverse, ggplot2, plotly, Shiny, R Markdown

---

Built by Shlok Rawal for STAT 3280 (Data Visualization) at the University of Virginia, Fall 2026.
