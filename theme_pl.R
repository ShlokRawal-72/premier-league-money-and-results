# theme_pl.R
# One shared look for every chart and both Shiny apps:
#   - Okabe-Ito colourblind-safe palette
#   - the SAME colour always means the SAME thing (finish tier / newly arrived)
#   - shape is used as a second cue so colour is never the only signal
library(tidyverse)
library(scales)

# ---- palettes (Okabe-Ito) ----
pal_tier   <- c("Top 4" = "#0072B2", "Mid-table" = "#7F7F7F", "Relegation zone" = "#D55E00")
shape_tier <- c("Top 4" = 15, "Mid-table" = 16, "Relegation zone" = 17)

pal_status   <- c("Established" = "#009E73", "Newly arrived" = "#E69F00")
shape_status <- c("Established" = 16, "Newly arrived" = 18)

ink      <- "#1B1B1B"   # text
paper    <- "#FAFAF7"   # background
gridline <- "#E3E3DE"

# ---- theme ----
theme_pl <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = paper, colour = NA),
      panel.background  = element_rect(fill = paper, colour = NA),
      panel.grid.minor  = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = gridline),
      text              = element_text(colour = ink),
      axis.text         = element_text(colour = ink),
      plot.title        = element_text(face = "bold", size = base_size + 3, hjust = 0),
      plot.subtitle     = element_text(size = base_size - 1, colour = "#444444"),
      plot.caption      = element_text(size = base_size - 3, colour = "#555555", hjust = 0),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position   = "top",
      legend.justification = "left",
      legend.title      = element_blank(),
      plot.margin       = margin(10, 14, 8, 10)
    )
}

source_note <- "Source: Premier League club stats, league tables and transfer data, 2016/17 onward. Spend in millions of euros."

# ---- short club names so labels fit ----
short_names <- c(
  "Brighton and Hove Albion" = "Brighton", "Manchester City" = "Man City",
  "Manchester United" = "Man Utd", "Newcastle United" = "Newcastle",
  "Tottenham Hotspur" = "Spurs", "Wolverhampton Wanderers" = "Wolves",
  "West Bromwich Albion" = "West Brom", "Nottingham Forest" = "Nott'm Forest",
  "West Ham United" = "West Ham", "Leicester City" = "Leicester",
  "Leeds United" = "Leeds", "Norwich City" = "Norwich", "Swansea City" = "Swansea",
  "Cardiff City" = "Cardiff", "Huddersfield Town" = "Huddersfield",
  "Ipswich Town" = "Ipswich", "Luton Town" = "Luton", "Sheffield United" = "Sheffield Utd"
)

# ---- load the cleaned data ----
load_pl <- function(path = "pl_clean.csv") {
  read_csv(path, show_col_types = FALSE) %>%
    mutate(
      status = factor(status, levels = c("Established", "Newly arrived")),
      finish = factor(finish, levels = c("Top 4", "Mid-table", "Relegation zone")),
      club_short = coalesce(unname(short_names[club]), club),
      season_lab = paste0(year, "/", substr(year + 1, 3, 4))
    )
}
