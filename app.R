library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

# Data ------------------------------------------------------------------
read_long <- function(file) {
  read_csv(file, show_col_types = FALSE) |>
    pivot_longer(-c(`State ID`, `State Name`),
                 names_to = "indicator", values_to = "value")
}
data <- bind_rows(read_long("data/migration.csv"),
                  read_long("data/voting.csv"))
states <- readRDS("data/states.rds")

# Dropdown names --------------------------------------------------------
labels <- c(
  NonMigrant = "Non-migrants", Migrant = "Migrants",
  LessThan1YearMig = "Migrant: under 1 year", `1_5YearsMig` = "Migrant: 1-5 years",
  `6_10YearsMig` = "Migrant: 6-10 years", `11_20YearsMig` = "Migrant: 11-20 years",
  `21_30YearsMig` = "Migrant: 21-30 years", `31_40YearsMig` = "Migrant: 31-40 years",
  `41+_YearsMig` = "Migrant: 41+ years",
  Birth_International = "Born abroad", Birth_Interstate = "Born in another state",
  Birth_Intrastate = "Migrant born in same state",
  Resi_International = "Last residence abroad",
  Resi_Interstate = "Last residence: another state",
  Resi_Intrastate = "Last residence: same state",
  Voted = "Voted", NotVoted = "Did not vote"
)
choices <- unique(data$indicator)

pension <- read_long("data/pensionsecurity.csv")
p_labels <- c(
  WorkReleatedPension = "Work-related pension", SocialPension = "Social pension",
  BothWorkSocialPension = "Both work and social",
  ExpectedWorkReleatedPensions = "Expected work-related pension",
  NoPension = "No pension", NotAscertainable = "Not ascertainable")
labels <- c(labels, p_labels)
p_choices <- setNames(names(p_labels), p_labels)


names(choices) <- coalesce(labels[choices], choices)

# Map: five groups of roughly equal size --------------------------------
draw_map <- function(ind, df = data) {
  m <- left_join(states, filter(df, indicator == ind), by = "State Name")
  breaks <- unique(quantile(m$value, seq(0, 1, 0.2), na.rm = TRUE))
  pal <- colorBin("YlGnBu", m$value, bins = breaks)
  
  
  leaflet(m) |>
    addPolygons(fillColor = pal(m$value), fillOpacity = 0.9, color = "grey40", weight = 1,
                label = sprintf("%s: %.2f%%", m$`State Name`, m$value),
                highlightOptions = highlightOptions(weight = 3)) |>
    addLegend(pal = pal, values = m$value, title = "%",
              labFormat = labelFormat(digits = 1))
}

draw_bars <- function(ind, df = data) {
  d <- filter(df, indicator == ind, `State Name` != "India")
  ggplot(d, aes(value, reorder(`State Name`, value))) +
    geom_col(fill = "#2c7fb8") +
    labs(x = "%", y = NULL, title = labels[[ind]]) +
    theme_minimal(base_size = 13)
}

# App -------------------------------------------------------------------
ui <- page_navbar(
  title = "State patterns", fillable = FALSE,
  theme = bs_theme(bootswatch = "flatly"),
  header = tags$style(".selectize-dropdown { z-index: 10000 !important; }"),
  nav_panel("Overview",
            layout_columns(
              card(selectInput("ind", NULL, choices, "NonMigrant"), leafletOutput("map", height = 500)),
              card(selectInput("ind2", NULL, choices, "Voted"), leafletOutput("map2", height = 500))),
            layout_columns(
              card(plotOutput("bars", height = 700), min_height = 740),
              card(plotOutput("bars2", height = 700), min_height = 740))),
  nav_panel("Pensions",
            selectInput("pind", NULL, p_choices, "NoPension"),
            layout_columns(
              card(leafletOutput("pmap", height = 700)),
              card(plotOutput("pbars", height = 700), min_height = 740)),
            card(plotOutput("pstack", height = 800), min_height = 840)),
  nav_panel("Pensions II",
            card(plotOutput("dot", height = 800), min_height = 840),
            card(plotOutput("age", height = 400), min_height = 440))
)

server <- function(input, output) {
  output$map  <- renderLeaflet(draw_map(input$ind))
  output$map2 <- renderLeaflet(draw_map(input$ind2))
  output$bars  <- renderPlot(draw_bars(input$ind))
  output$bars2 <- renderPlot(draw_bars(input$ind2))
  output$pmap  <- renderLeaflet(draw_map(input$pind, pension))
  output$pbars <- renderPlot(draw_bars(input$pind, pension))
  output$pstack <- renderPlot({
    d <- pension |>
      mutate(type = factor(p_labels[indicator], levels = p_labels),
             state = reorder(`State Name`, ifelse(indicator == "NoPension", value, 0), sum))
    ggplot(d, aes(value, state, fill = type)) +
      geom_col(position = position_fill(reverse = TRUE)) +
      scale_x_continuous(labels = scales::percent) +
      scale_fill_manual(values = c("#08519c", "#3182bd", "#6baed6",
                                   "#bdd7e7", "#fdae6b", "#bdbdbd"), name = NULL) +
      guides(fill = guide_legend(nrow = 2)) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  output$dot <- renderPlot({
    d <- read_csv("data/pensionsecuritydot.csv", show_col_types = FALSE)
    d$stateid <- sub("^[0-9]+\\s*", "", d$stateid)
    ggplot(d, aes(value, reorder(stateid, value))) +
      geom_line(aes(group = stateid), colour = "grey70") +
      geom_point(aes(colour = migrant_status, shape = n < 30), size = 3) +
      scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), name = "n < 30") +
      labs(title = "Currently receiving a pension", x = "%", y = NULL, colour = NULL) +
      theme_minimal(base_size = 13)
  })
  output$age <- renderPlot({
    d <- read_csv("data/pensionsecurityage.csv", show_col_types = FALSE)
    ggplot(d, aes(age_group, value, colour = migrant_status, group = migrant_status)) +
      geom_line(linewidth = 1) + geom_point(size = 3) +
      labs(title = "Pension receipt by age, India", x = "Age", y = "%", colour = NULL) +
      theme_minimal(base_size = 13)
  })

}

shinyApp(ui, server)
