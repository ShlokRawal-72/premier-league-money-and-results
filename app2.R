# app2.R - Money vs results explorer
library(shiny)
library(tidyverse)
source("theme_pl.R")

pl <- load_pl() %>% filter(year <= 2023)     # seasons with a final table

x_choices <- c("Transfer spend (\u20acm)" = "spend",
               "Net spend: spend minus sales (\u20acm)" = "net_spend",
               "Number of arrivals" = "arrivals")
y_choices <- c("Points" = "points", "Goal difference" = "goal_diff",
               "Goals scored" = "goals", "Goals conceded" = "goals_conceded")

ui <- fluidPage(
  titlePanel("Money vs results: filter the clubs, then click a point"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      sliderInput("years", "Seasons (start year)", min = 2016, max = 2023,
                  value = c(2016, 2023), step = 1, sep = ""),
      checkboxGroupInput("status", "Clubs to include",
                         choices = c("Established", "Newly arrived"),
                         selected = c("Established", "Newly arrived")),
      selectInput("x", "Money measure (x axis)", x_choices),
      selectInput("y", "Result measure (y axis)", y_choices),
      conditionalPanel("input.x != 'net_spend'",
                       checkboxInput("logx", "Log scale on x axis", TRUE)),
      checkboxInput("trend", "Show straight-line trend", TRUE),
      helpText("Correlation is not causation: big clubs also have big budgets for other reasons.")
    ),
    mainPanel(
      plotOutput("plot", height = "450px", click = "click"),
      strong(textOutput("cor_text")),
      br(),
      helpText("Click a point to see which club-season it is."),
      tableOutput("info")
    )
  )
)

server <- function(input, output, session) {

  dat <- reactive({
    req(input$status)
    pl %>%
      filter(year >= input$years[1], year <= input$years[2],
             status %in% input$status,
             !is.na(.data[[input$x]]), !is.na(.data[[input$y]]))
  })

  use_log <- reactive(isTRUE(input$logx) && input$x != "net_spend")

  output$plot <- renderPlot({
    d <- dat()
    validate(need(nrow(d) > 2, "Not enough clubs match these filters."))
    xlab <- names(x_choices)[x_choices == input$x]
    ylab <- names(y_choices)[y_choices == input$y]

    g <- ggplot(d, aes(x = .data[[input$x]], y = .data[[input$y]],
                       colour = finish, shape = finish)) +
      geom_point(size = 3.4, alpha = 0.85) +
      scale_colour_manual(values = pal_tier) +
      scale_shape_manual(values = shape_tier) +
      labs(title = paste0(ylab, " vs ", tolower(substr(xlab, 1, 1)), substr(xlab, 2, nchar(xlab))),
           subtitle = paste0(nrow(d), " club-seasons, ", input$years[1], "/", substr(input$years[1] + 1, 3, 4),
                             " to ", input$years[2], "/", substr(input$years[2] + 1, 3, 4)),
           x = xlab, y = ylab,
           caption = "Source: Premier League tables and transfer data. Colour and shape show final finish.") +
      theme_pl(base_size = 14) +
      theme(panel.grid.major.x = element_line(colour = gridline))
    if (use_log()) g <- g + scale_x_log10()
    if (input$trend) g <- g + geom_smooth(aes(group = 1), method = "lm", formula = y ~ x,
                                          se = FALSE, colour = "#333333", linewidth = 0.8,
                                          linetype = "dashed", inherit.aes = TRUE)
    g
  })

  output$cor_text <- renderText({
    d <- dat()
    if (nrow(d) < 3) return("")
    xv <- if (use_log()) log10(d[[input$x]]) else d[[input$x]]
    r <- cor(xv, d[[input$y]])
    paste0("Correlation across these ", nrow(d), " club-seasons: r = ", round(r, 2),
           if (use_log()) " (using the log of the x variable)" else "")
  })

  output$info <- renderTable({
    req(input$click)
    near <- nearPoints(dat(), input$click, xvar = input$x, yvar = input$y,
                       threshold = 12, maxpoints = 1)
    req(nrow(near) > 0)
    near %>%
      transmute(Club = club, Season = season_lab, Finish = as.character(finish),
                Spend_EURm = round(spend), Net_spend_EURm = round(net_spend),
                Points = points, Goals = goals, Conceded = goals_conceded)
  }, digits = 0)
}

shinyApp(ui, server)