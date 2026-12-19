# plots.R
# Builds every non-Shiny chart for the blog post. The Rmd calls source("plots.R")
# and then just prints p1 ... p8.
#
# Packages needed: tidyverse, scales, ggrepel, plotly
library(tidyverse)
library(scales)
library(ggrepel)
library(plotly)
source("theme_pl.R")

pl <- load_pl()

# 2016/17 - 2023/24 are the seasons with a complete final table (2024/25's
# table file is empty), so "hist" is what we use for anything involving points.
hist  <- pl %>% filter(year <= 2023)
money <- hist %>% filter(!is.na(spend))        # club-seasons with transfer data

eur_axis <- label_dollar(prefix = "\u20ac", suffix = "m", accuracy = 1)

# =====================================================================
# ACT 1: MONEY
# =====================================================================

# ---- p1: transfer spend by final finish (jitter + box) ----
med_spend <- money %>% group_by(finish) %>% summarise(m = median(spend), .groups = "drop")
top_spender <- money %>% slice_max(spend, n = 1)

p1 <- ggplot(money, aes(x = finish, y = spend, colour = finish, shape = finish)) +
  geom_boxplot(aes(fill = finish), alpha = 0.15, outlier.shape = NA,
               width = 0.5, linewidth = 0.6) +
  geom_jitter(width = 0.15, size = 2.6, alpha = 0.85) +
  geom_text(data = med_spend,
            aes(x = finish, y = m, label = paste0("median ", eur_axis(m))),
            inherit.aes = FALSE, nudge_x = 0.36, hjust = 0, size = 3.8, colour = ink) +
  geom_text_repel(data = top_spender,
                  aes(label = paste0(club_short, " ", season_lab, ": ", eur_axis(spend))),
                  nudge_x = -0.45, size = 3.6, colour = ink, seed = 1,
                  show.legend = FALSE) +
  scale_y_log10(labels = eur_axis, breaks = c(25, 50, 100, 250, 500, 1000)) +
  scale_colour_manual(values = pal_tier) +
  scale_fill_manual(values = pal_tier) +
  scale_shape_manual(values = shape_tier) +
  scale_x_discrete(expand = expansion(add = c(0.6, 1.1))) +
  labs(title = "Top-four clubs spend the most, but the ranges overlap",
       subtitle = "Transfer spending in the year before each season, by where the club finished (log scale)",
       x = NULL, y = "Transfer spend",
       caption = paste0(source_note, " Seasons 2016/17-2023/24.")) +
  theme_pl() + theme(legend.position = "none")

# ---- p2: ANIMATED + interactive (plotly): spend vs points, season by season ----
money_anim <- money %>%
  mutate(hover = paste0("<b>", club, "</b> ", season_lab,
                        "<br>Spend: ", eur_axis(spend),
                        "<br>Points: ", points,
                        "<br>Finish: ", finish))

g2 <- ggplot(money_anim, aes(x = spend, y = points, colour = finish, shape = finish,
                             text = hover, frame = season_lab)) +
  geom_point(size = 3.5, alpha = 0.85) +
  scale_x_log10(labels = eur_axis, breaks = c(25, 50, 100, 250, 500, 1000)) +
  scale_y_continuous(limits = c(10, 105)) +
  scale_colour_manual(values = pal_tier) +
  scale_shape_manual(values = shape_tier) +
  labs(x = "Transfer spend (log scale)", y = "Points") +
  theme_pl()

# plotly draws the legend title ("finish", "typical seasons") as a loose text
# annotation that lands on top of the legend/title, so remove it
drop_legend_title <- function(p) { p$x$layout$annotations <- NULL; p }

p2 <- ggplotly(g2, tooltip = "text") %>%
  drop_legend_title() %>%
  animation_opts(frame = 1400, transition = 700, redraw = FALSE) %>%
  animation_slider(currentvalue = list(prefix = "Season: ", font = list(size = 16))) %>%
  animation_button(x = 0, y = -0.05) %>%
  layout(title = list(text = "<b>Spend vs points, one season at a time</b>",
                      x = 0, xanchor = "left", y = 0.97, yanchor = "top"),
         legend = list(orientation = "h", x = 0, y = 1.03, yanchor = "bottom"),
         margin = list(t = 130, b = 90, r = 60))

# ---- p3: INTERACTIVE (plotly): who beats / misses what their budget predicts? ----
club_lvl <- hist %>%
  filter(!is.na(spend)) %>%
  group_by(club, club_short) %>%
  summarise(seasons = n(), avg_spend = mean(spend), avg_points = mean(points),
            share_top4 = mean(finish == "Top 4"),
            share_rel  = mean(finish == "Relegation zone"), .groups = "drop") %>%
  filter(seasons >= 3) %>%
  mutate(typical = case_when(share_top4 >= 0.5 ~ "Top 4",
                             share_rel  >= 0.5 ~ "Relegation zone",
                             TRUE ~ "Mid-table"),
         typical = factor(typical, levels = levels(hist$finish)))

fit3 <- lm(avg_points ~ log10(avg_spend), data = club_lvl)
club_lvl <- club_lvl %>%
  mutate(expected = predict(fit3, newdata = club_lvl),
         gap = avg_points - expected,
         hover = paste0("<b>", club, "</b> (", seasons, " seasons)",
                        "<br>Average spend: ", eur_axis(avg_spend),
                        "<br>Average points: ", round(avg_points, 1),
                        "<br>Budget predicts: ", round(expected, 1),
                        "<br>", ifelse(gap >= 0, "Beats", "Misses"), " its budget by ",
                        round(abs(gap), 1), " points per season"))

g3 <- ggplot(club_lvl, aes(x = avg_spend, y = avg_points)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#333333", linewidth = 0.6, linetype = "dashed") +
  geom_point(aes(colour = typical, shape = typical, size = seasons, text = hover), alpha = 0.9) +
  scale_x_log10(labels = eur_axis, breaks = c(50, 100, 200, 400)) +
  scale_colour_manual(values = pal_tier) +
  scale_shape_manual(values = shape_tier) +
  scale_size_continuous(range = c(3, 7)) +
  labs(x = "Average yearly transfer spend (log scale)", y = "Average points per season") +
  theme_pl()

p3 <- ggplotly(g3, tooltip = "text") %>%
  drop_legend_title() %>%
  layout(title = list(text = "<b>Liverpool and Man City beat their budgets. Chelsea and Leeds did not.</b>",
                      x = 0, xanchor = "left", y = 0.97, yanchor = "top"),
         legend = list(orientation = "h", x = 0, y = 1.03, yanchor = "bottom"),
         margin = list(t = 130, r = 40))

# =====================================================================
# ACT 2: STRENGTHS
# =====================================================================

# ---- p4: attack vs defence quadrant ----
# a club-season with 0 goals scored AND 0 conceded is missing data coded as zero
# (it showed up as a stray Top 4 dot in the corner), so it is left out of this chart
quad <- hist %>%
  filter(goals > 0, goals_conceded > 0) %>%
  mutate(lab = paste0(club_short, " ", substr(season_lab, 3, 7)))
n_quad_dropped <- nrow(hist) - nrow(quad)
xr <- range(hist$goals)            # keep the corner labels where they were
yr <- range(hist$goals_conceded)

# counts quoted in the post text (the Rmd reads these, so text and chart always agree)
med_g <- median(quad$goals)
med_c <- median(quad$goals_conceded)
n_top    <- sum(quad$finish == "Top 4")
k_top    <- sum(quad$finish == "Top 4" & quad$goals > med_g & quad$goals_conceded < med_c)
n_rel    <- sum(quad$finish == "Relegation zone")
k_rel    <- sum(quad$finish == "Relegation zone" & quad$goals < med_g & quad$goals_conceded > med_c)
extremes <- bind_rows(slice_max(quad, goal_diff, n = 3), slice_min(quad, goal_diff, n = 3))

p4 <- ggplot(quad, aes(x = goals, y = goals_conceded, colour = finish, shape = finish)) +
  geom_vline(xintercept = median(quad$goals), colour = "#999999", linetype = "dashed") +
  geom_hline(yintercept = median(quad$goals_conceded), colour = "#999999", linetype = "dashed") +
  geom_point(size = 2.8, alpha = 0.8) +
  # three best: labels pushed up into the empty strip above the cluster, spread sideways
  geom_text_repel(data = slice_max(quad, goal_diff, n = 3), aes(label = lab),
                  size = 3.5, colour = ink, seed = 2, show.legend = FALSE,
                  nudge_y = -10, direction = "x", box.padding = 0.4,
                  min.segment.length = 0, segment.colour = "#555555",
                  bg.color = paper, bg.r = 0.15) +
  # three worst: free to move in any direction, with more room around the points
  geom_text_repel(data = slice_min(quad, goal_diff, n = 3), aes(label = lab),
                  size = 3.5, colour = ink, seed = 2, show.legend = FALSE,
                  box.padding = 0.7, point.padding = 0.5, max.overlaps = Inf,
                  min.segment.length = 0, segment.colour = "#555555",
                  bg.color = paper, bg.r = 0.15) +
  annotate("text", x = xr[2], y = yr[1], hjust = 1, vjust = 1, size = 3.6, colour = "#444444",
           label = "Strong attack,\nstrong defence") +
  annotate("text", x = xr[1], y = yr[1], hjust = 0, vjust = 1, size = 3.6, colour = "#444444",
           label = "Few scored,\nfew conceded") +
  annotate("text", x = xr[2], y = yr[2], hjust = 1, vjust = 0, size = 3.6, colour = "#444444",
           label = "Scores a lot,\nconcedes a lot") +
  annotate("text", x = xr[1], y = yr[2], hjust = 0, vjust = 0, size = 3.6, colour = "#444444",
           label = "Weak at both ends") +
  scale_y_reverse() +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0.08))) +
  scale_colour_manual(values = pal_tier) +
  scale_shape_manual(values = shape_tier) +
  labs(title = "Top-four teams are strong at both ends; relegation candidates are weak at both",
       subtitle = "Goals scored and conceded per season. Defence axis is flipped so up = better. Dashed lines = median.",
       x = "Goals scored", y = "Goals conceded",
       caption = "Source: Premier League club stats, 2016/17-2023/24. Labelled: three best and three worst goal differences.") +
  theme_pl() + theme(panel.grid.major.x = element_line(colour = gridline))

# ---- p5: heat map of playing style by finish tier ----
style_vars <- c(passes = "Passes", shots = "Shots", crosses = "Crosses",
                long_passes = "Long passes", interceptions = "Interceptions",
                blocks = "Blocks", clearances = "Clearances", duels_won = "Duels won",
                aerial_duels_won = "Aerial duels won", fouls = "Fouls",
                yellow_cards = "Yellow cards")

heat <- hist %>%
  filter(!is.na(passes)) %>%
  group_by(year) %>%
  mutate(across(all_of(names(style_vars)), ~ as.numeric(scale(.x)))) %>%   # z-score within season
  ungroup() %>%
  pivot_longer(all_of(names(style_vars)), names_to = "stat", values_to = "z") %>%
  group_by(finish, stat) %>%
  summarise(z = mean(z, na.rm = TRUE), .groups = "drop") %>%
  mutate(stat_lab = unname(style_vars[stat]))

stat_order <- heat %>%
  filter(finish %in% c("Top 4", "Relegation zone")) %>%
  select(-stat) %>%
  pivot_wider(names_from = finish, values_from = z) %>%
  mutate(gap = `Top 4` - `Relegation zone`) %>%
  arrange(gap) %>%
  pull(stat_lab)

heat <- heat %>%
  mutate(stat_lab = factor(stat_lab, levels = stat_order),
         txt_col = if_else(abs(z) > 0.9, "white", "black"))

p5 <- ggplot(heat, aes(x = finish, y = stat_lab, fill = z)) +
  geom_tile(colour = paper, linewidth = 1.2) +
  geom_text(aes(label = sprintf("%+.1f", z), colour = txt_col), size = 4.2, fontface = "bold") +
  scale_colour_identity() +
  scale_fill_gradient2(low = "#D55E00", mid = "#F7F7F7", high = "#0072B2", midpoint = 0,
                       limits = c(-1.5, 1.5), name = "Std. deviations\nfrom league average") +
  scale_x_discrete(position = "top") +
  labs(title = "Top teams do things with the ball; relegation candidates do things without it",
       subtitle = "Average of each stat, standardised within each season, for 2016/17-2023/24",
       x = NULL, y = NULL,
       caption = "Source: Premier League club stats. Blue = above league average, orange = below. Four club-seasons with missing stats excluded.") +
  theme_pl() +
  theme(panel.grid = element_blank(), legend.position = "right",
        legend.title = element_text(size = 10), axis.text.x = element_text(face = "bold", size = 12))

# ---- p6: xG vs goals, 2024/25 ----
xg_dat <- pl %>% filter(year == 2024, !is.na(xg))

p6 <- ggplot(xg_dat, aes(x = xg, y = goals, colour = status, shape = status)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#555555") +
  geom_point(size = 3.6) +
  geom_text_repel(aes(label = club_short), size = 3.6, colour = ink, seed = 3,
                  max.overlaps = Inf, show.legend = FALSE,
                  box.padding = 0.5, point.padding = 0.3, min.segment.length = 0.2,
                  segment.colour = "#777777", bg.color = paper, bg.r = 0.15) +
  annotate("text", x = 28, y = 88, hjust = 0, size = 3.7, colour = "#444444",
           label = "Scored MORE than\ntheir chances suggested") +
  annotate("text", x = 88, y = 24, hjust = 1, size = 3.7, colour = "#444444",
           label = "Scored FEWER than\ntheir chances suggested") +
  scale_colour_manual(values = pal_status) +
  scale_shape_manual(values = shape_status) +
  coord_cartesian(xlim = c(24, 90), ylim = c(22, 90)) +   # was coord_equal: it shrank the plot so the title was cut off and white bars showed
  labs(title = "The three newly arrived clubs scored the fewest goals, and their chances were poor too",
       subtitle = "Expected goals (xG) vs actual goals, 2024/25. The dashed line is where goals = xG.",
       x = "Expected goals (xG)", y = "Goals scored",
       caption = "Source: Premier League club stats, 2024/25 (the only season with xG for all 20 clubs).") +
  theme_pl() + theme(panel.grid.major.x = element_line(colour = gridline))

# =====================================================================
# ACT 3: NEWLY ARRIVED CLUBS
# =====================================================================

# ---- p7: how newly arrived vs established clubs finish ----
fin <- hist %>%
  count(status, finish) %>%
  complete(status, finish, fill = list(n = 0)) %>%
  group_by(status) %>%
  mutate(pct = n / sum(n), total = sum(n)) %>%
  ungroup() %>%
  mutate(x_lab = paste0(status, "\n(", total, " club-seasons)"))

p7 <- ggplot(fin, aes(x = x_lab, y = pct, fill = finish)) +
  geom_col(width = 0.6, colour = paper) +
  geom_text(data = filter(fin, n > 0),
            aes(label = paste0(n, "  (", percent(pct, accuracy = 1), ")")),
            position = position_stack(vjust = 0.5), colour = "white",
            fontface = "bold", size = 4.2) +
  annotate("text", x = 2, y = 0.98, label = "0 finished\nin the top 4", vjust = 1,
           size = 3.8, colour = ink, fontface = "italic") +
  scale_fill_manual(values = pal_tier) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Half of all newly arrived clubs went straight back down",
       subtitle = "Final league finish, by whether the club was new to the Premier League that season",
       x = NULL, y = "Share of club-seasons",
       caption = "Source: Premier League tables 2016/17-2023/24. Newly arrived = not in the league the season before.") +
  theme_pl()

# ---- p8: can newly arrived clubs spend their way to safety? ----
safety <- hist %>% filter(position == 17) %>% summarise(m = median(points)) %>% pull(m)
newbies <- hist %>%
  filter(status == "Newly arrived", !is.na(spend)) %>%
  mutate(lab = paste0(club_short, " ", substr(season_lab, 3, 7)))

p8 <- ggplot(newbies, aes(x = spend, y = points, colour = finish, shape = finish)) +
  geom_hline(yintercept = safety, linetype = "dashed", colour = "#555555") +
  annotate("text", x = 24, y = safety + 1, hjust = 0, vjust = 0, size = 3.6, colour = "#444444",
           label = paste0("~", safety, " points: the usual safety\nmark (median of 17th place)")) +
  geom_point(size = 3.6) +
  geom_text_repel(aes(label = lab), size = 3.4, colour = ink, seed = 4,
                  max.overlaps = Inf, show.legend = FALSE,
                  box.padding = 0.5, point.padding = 0.4, force = 2,
                  min.segment.length = 0, segment.colour = "#777777",
                  bg.color = paper, bg.r = 0.15) +
  scale_x_log10(labels = eur_axis, breaks = c(25, 50, 100, 200, 400),
                expand = expansion(mult = c(0.04, 0.12))) +
  scale_colour_manual(values = pal_tier) +
  scale_shape_manual(values = shape_tier) +
  labs(title = "Every newly arrived club that spent under \u20ac80m went straight back down",
       subtitle = "Spend vs points for each newly arrived club-season (log scale)",
       x = "Transfer spend", y = "Points",
       caption = "Source: Premier League tables and transfer data. Cardiff 2018/19 and Norwich 2019/20 have no transfer data and are not shown.") +
  theme_pl() + theme(panel.grid.major.x = element_line(colour = gridline))
