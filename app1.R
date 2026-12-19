# app1.R - Club profile: one or two clubs against the rest of the league
library(shiny)
library(tidyverse)
source("theme_pl.R")

pl <- load_pl()

stat_choices <- c("Points" = "points", "League position (1 = champion)" = "position",
                  "Goals scored" = "goals", "Goals conceded" = "goals_conceded",
                  "Goal difference" = "goal_diff", "Passes" = "passes", "Shots" = "shots",
                  "Interceptions" = "interceptions", "Clearances" = "clearances",
                  "Transfer spend (\u20acm)" = "spend")
clubs <- sort(unique(pl$club))

ui <- fluidPage(
  titlePanel("Club profile: how does a club compare with the league?"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("club1", "Club", clubs, selected = "Liverpool"),
      selectInput("club2", "Compare with (optional)", c("None", clubs), selected = "None"),
      selectInput("stat", "Statistic", stat_choices, selected = "points"),
      checkboxInput("band", "Show the league's middle 50%", TRUE),
      helpText("The dashed line is the league median each season. Gaps in a line mean the club",
               "was not in the Premier League that season (or the data are missing).")
    ),
    mainPanel(
      plotOutput("plot", height = "420px"),
      tableOutput("tbl")
    )
  )
)

server <- function(input, output, session) {

  selected <- reactive({
    second <- if (input$club2 %in% c("None", input$club1)) NULL else input$club2
    c(input$club1, second)
  })

  stat_label <- reactive(names(stat_choices)[stat_choices == input$stat])

  league <- reactive({
    pl %>%
      mutate(value = .data[[input$stat]]) %>%
      group_by(year) %>%
      summarise(med = median(value, na.rm = TRUE),
                lo  = quantile(value, 0.25, na.rm = TRUE),
                hi  = quantile(value, 0.75, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(med))
  })

  picked <- reactive({
    pl %>%
      filter(club %in% selected()) %>%
      mutate(value = .data[[input$stat]]) %>%
      select(club, year, value) %>%
      complete(club, year = 2016:2024)          # missing seasons become gaps in the line
  })

  output$plot <- renderPlot({
    d <- picked(); lg <- league(); sel <- selected()
    cols   <- setNames(c("#0072B2", "#D55E00")[seq_along(sel)], sel)
    shapes <- setNames(c(16, 17)[seq_along(sel)], sel)

    g <- ggplot()
    if (input$band) {
      g <- g + geom_ribbon(data = lg, aes(x = year, ymin = lo, ymax = hi),
                           fill = "#BDBDBD", alpha = 0.5)
    }
    g <- g +
      geom_line(data = lg, aes(x = year, y = med), colour = "#555555",
                linetype = "dashed", linewidth = 0.8) +
      geom_line(data = d, aes(x = year, y = value, colour = club), linewidth = 1.3, na.rm = TRUE) +
      geom_point(data = d, aes(x = year, y = value, colour = club, shape = club),
                 size = 3.6, na.rm = TRUE) +
      scale_colour_manual(values = cols) +
      scale_shape_manual(values = shapes) +
      scale_x_continuous(breaks = 2016:2024,
                         labels = function(x) paste0(x, "/", substr(x + 1, 3, 4))) +
      labs(title = paste0(stat_label(), ": ", paste(sel, collapse = " vs ")),
           subtitle = "Dashed line = league median; grey band = middle 50% of clubs",
           x = NULL, y = stat_label(),
           caption = "Source: Premier League club stats, tables and transfer data. 2024/25 has no table or transfer data.") +
      theme_pl(base_size = 14)
    if (input$stat == "position") g <- g + scale_y_reverse(breaks = c(1, 5, 10, 15, 20))
    g
  })

  output$tbl <- renderTable({
    picked() %>%
      mutate(Season = paste0(year, "/", substr(year + 1, 3, 4))) %>%
      select(Season, club, value) %>%
      pivot_wider(names_from = club, values_from = value)
  }, na = "\u2013", digits = 0, striped = TRUE, spacing = "s")
}

shinyApp(ui, server)
