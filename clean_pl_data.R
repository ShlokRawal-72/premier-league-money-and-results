# STAT 3280 Final Project - data cleaning
# Output: pl_clean.csv (one row per club per season, 2016/17 - 2024/25)
# Put this file in the same folder as: datasets/ (from archive.zip),
# league_table.csv and transfer_data.csv (from archive_1.zip)

library(tidyverse)

# ---------- 1. Stack the club stats files ----------
stats_list <- list()
for (y in 2016:2024) {
  file_name <- paste0("datasets/club_stats/", y, "_season_club_stats.csv")
  stats_list[[length(stats_list) + 1]] <- read_csv(file_name, show_col_types = FALSE)
}
stats <- bind_rows(stats_list)

# keep only the columns that fit the strengths story
stats <- stats %>%
  mutate(year = as.numeric(substr(season, 1, 4))) %>%
  select(club = club_name, year, season,
         goals = Goals, goals_conceded = `Goals Conceded`,
         xg = XG, shots = Shots, shots_on_target = `Shots On Target`,
         crosses, passes = Passes, long_passes,
         interceptions = Interceptions, blocks = Blocks,
         clearances = Clearances, duels_won = `Duels Won`,
         aerial_duels_won = `Aerial Duels Won`,
         yellow_cards = `Yellow Cards`, red_cards = `Red Cards`,
         fouls = Fouls)

stats <- stats %>% mutate(goal_diff = goals - goals_conceded)

# ---------- 2. League table (points, position, newly arrived or not) ----------
lt <- read_csv("league_table.csv", show_col_types = FALSE)

# a club is "Newly arrived" if it was not in the league the season before
last_year <- lt %>%
  select(Club, Year) %>%
  mutate(Year = Year + 1, was_in_pl = TRUE)

lt <- lt %>%
  left_join(last_year, by = c("Club", "Year")) %>%
  mutate(status = if_else(is.na(was_in_pl), "Newly arrived", "Established"))

lt <- lt %>% filter(Year >= 2016)

# make the club names match the club stats files
lt <- lt %>%
  mutate(club = recode(Club,
                       "Brighton" = "Brighton and Hove Albion",
                       "Cardiff" = "Cardiff City",
                       "Huddersfield" = "Huddersfield Town",
                       "Ipswich" = "Ipswich Town",
                       "Leeds" = "Leeds United",
                       "Leicester" = "Leicester City",
                       "Luton" = "Luton Town",
                       "Man City" = "Manchester City",
                       "Man Utd" = "Manchester United",
                       "Newcastle" = "Newcastle United",
                       "Norwich" = "Norwich City",
                       "Nottm Forest" = "Nottingham Forest",
                       "Sheff Utd" = "Sheffield United",
                       "Swansea" = "Swansea City",
                       "Tottenham" = "Tottenham Hotspur",
                       "West Brom" = "West Bromwich Albion",
                       "West Ham" = "West Ham United",
                       "Wolves" = "Wolverhampton Wanderers"))

# the 2024 rows in this file are an empty table (0 games, 0 points),
# so 2024/25 gets NA for position, points and finish
lt <- lt %>%
  mutate(finish = case_when(Year == 2024 ~ NA_character_,
                            `#` <= 4 ~ "Top 4",
                            `#` >= 18 ~ "Relegation zone",
                            TRUE ~ "Mid-table"),
         position = if_else(Year == 2024, NA_integer_, `#`),
         wins = if_else(Year == 2024, NA_integer_, W),
         draws = if_else(Year == 2024, NA_integer_, D),
         losses = if_else(Year == 2024, NA_integer_, L),
         points = if_else(Year == 2024, NA_integer_, Pts))

lt <- lt %>%
  select(club, year = Year, position, wins, draws, losses, points,
         status, finish)

# ---------- 3. Transfer spending ----------
tr <- read_csv("transfer_data.csv", show_col_types = FALSE)

# turns text like "€39.90m", "€118k", "€1.10bn", "-" into millions of euros
to_millions <- function(x) {
  num <- as.numeric(str_extract(x, "[0-9.]+"))
  num <- ifelse(str_detect(x, "bn"), num * 1000, num)
  num <- ifelse(str_detect(x, "k"), num / 1000, num)
  num <- ifelse(is.na(num), 0, num)
  return(num)
}

tr <- tr %>%
  mutate(club = recode(`Club Name`,
                       "AFC Bournemouth" = "Bournemouth",
                       "Arsenal FC" = "Arsenal",
                       "Brentford FC" = "Brentford",
                       "Brighton & Hove Albion" = "Brighton and Hove Albion",
                       "Burnley FC" = "Burnley",
                       "Chelsea FC" = "Chelsea",
                       "Everton FC" = "Everton",
                       "Fulham FC" = "Fulham",
                       "Liverpool FC" = "Liverpool",
                       "Middlesbrough FC" = "Middlesbrough",
                       "Southampton FC" = "Southampton",
                       "Sunderland AFC" = "Sunderland",
                       "Watford FC" = "Watford"),
         spend = to_millions(Expenditure),
         income = to_millions(Income)) %>%
  mutate(net_spend = spend - income) %>%
  select(club, year = Year, spend, income, net_spend, arrivals = Arrivals)

# ---------- 4. Put it all together ----------
clean <- stats %>%
  left_join(lt, by = c("club", "year")) %>%
  left_join(tr, by = c("club", "year"))

# the 2024 transfer rows are only a partial window, so don't use them
clean <- clean %>%
  mutate(spend = if_else(year == 2024, NA_real_, spend),
         income = if_else(year == 2024, NA_real_, income),
         net_spend = if_else(year == 2024, NA_real_, net_spend),
         arrivals = if_else(year == 2024, NA_integer_, arrivals))

clean <- clean %>%
  mutate(status = factor(status, levels = c("Established", "Newly arrived")),
         finish = factor(finish, levels = c("Top 4", "Mid-table", "Relegation zone")))

# ---------- 4b. Fixes for problems found while checking the data ----------
# (a) four club-seasons (Watford 16/17 + 17/18, Wolves 20/21, Newcastle 22/23)
#     have every style stat = 0. That is missing data coded as zero, so make it NA.
style_cols <- c("shots", "crosses", "passes", "long_passes", "interceptions",
                "blocks", "clearances", "duels_won", "aerial_duels_won",
                "yellow_cards", "red_cards", "fouls")
no_data <- clean$passes == 0
clean[no_data, style_cols] <- NA

# (b) an xG of 0 means "not recorded" (most of 2023/24), so make it NA.
#     Only 2024/25 has xG for every club.
clean$xg[clean$xg == 0] <- NA

# (c) shots_on_target is exactly shots / 2 in every row, so it carries no
#     real information. Drop it rather than draw conclusions from it.
clean <- clean %>% select(-shots_on_target)

# ---------- 5. Quick checks ----------
print(nrow(clean))                      # should be 180
print(sum(is.na(clean$passes)))         # should be 4 (the all-zero rows)
print(sum(is.na(clean$points)))         # should be 20 (all of 2024/25)
print(table(clean$status))
print(table(clean$finish))
print(clean %>% filter(is.na(spend), year != 2024) %>% select(club, season))

write_csv(clean, "pl_clean.csv")
