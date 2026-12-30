install.packages(c("usethis", "gitcreds"))
usethis::use_git_config(user.name = "xhiku07", user.email = "chikudhok@gmail.com")
dir.create("data")
dir.create("docs")
usethis::create_github_token()
usethis::use_git()               
gitcreds::gitcreds_set()         
usethis::use_github()

# install.packages(c("readr", "dplyr", "tidyr"))
library(readr)
library(dplyr)
library(tidyr)

read_long <- function(file) {
  read_csv(file) |>
    pivot_longer(-c(`State ID`, `State Name`),
                 names_to = "indicator", values_to = "value")
}

data <- bind_rows(read_long("data/migration.csv"),
                  read_long("data/voting.csv"))

print(count(data, indicator), n = Inf)

library(shiny); library(leaflet); library(sf)   # install shiny and leaflet if needed
states <- readRDS("data/states.rds")

choices <- sort(unique(data$indicator))

draw_map <- function(ind) {
  m <- left_join(states, filter(data, indicator == ind), by = "State Name")
  pal <- colorNumeric("YlGnBu", m$value)
  leaflet(m) |>
    addPolygons(fillColor = pal(m$value), fillOpacity = 0.9, color = "grey40", weight = 1,
                label = sprintf("%s: %.2f%%", m$`State Name`, m$value),
                highlightOptions = highlightOptions(weight = 3)) |>
    addLegend(pal = pal, values = m$value, title = "%")
}

ui <- fluidPage(
  titlePanel("State patterns across indicators"),
  fluidRow(
    column(6, selectInput("ind", "Indicator A", choices, "NonMigrant"),
           leafletOutput("map", height = 500)),
    column(6, selectInput("ind2", "Indicator B", choices, "Voted"),
           leafletOutput("map2", height = 500))
  ),
  plotOutput("bars", height = 700)
)

server <- function(input, output) {
  output$map  <- renderLeaflet(draw_map(input$ind))
  output$map2 <- renderLeaflet(draw_map(input$ind2))
  output$bars <- renderPlot({
    d <- filter(data, indicator == input$ind, `State Name` != "India")
    ggplot(d, aes(value, reorder(`State Name`, value))) +
      geom_col(fill = "#2c7fb8") +
      labs(x = "%", y = NULL, title = input$ind) +
      theme_minimal(base_size = 13)
  })
}

shinyApp(ui, server)

