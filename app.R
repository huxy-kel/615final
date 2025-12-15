library(shiny)
library(tidyverse)
library(plotly)
library(readr)
data_clean <- read_csv("hainan_population_clean.csv") %>%
  mutate(
    total_population = male_population + female_population,
    urban_ratio = urban_population / total_population * 100,
    rural_ratio = rural_population / total_population * 100
  )

ui <- fluidPage(
  titlePanel("Hainan Population Dashboard (2005–2024)"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("chart_type", "Select a Chart:",
                  choices = c(
                    "Birth & Death Rates" = "birth_death",
                    "Natural Growth Rate" = "growth",
                    "Gender Ratio" = "gender",
                    "Urban vs Rural Population Ratio" = "urban_rural"
                  ),
                  selected = "birth_death"),
      sliderInput("year_range", "Select Year Range:",
                  min = min(data_clean$year),
                  max = max(data_clean$year),
                  value = c(min(data_clean$year), max(data_clean$year)),
                  sep = "")
    ),
    
    mainPanel(
      plotlyOutput("interactive_plot", height = "550px")
    )
  )
)

server <- function(input, output, session) {
  data_filtered <- reactive({
    data_clean %>%
      filter(year >= input$year_range[1],
             year <= input$year_range[2])
  })
  
  output$interactive_plot <- renderPlotly({
    
    df <- data_filtered()

    if (input$chart_type == "birth_death") {
      
      p <- df %>%
        pivot_longer(cols = c(birth_rate, death_rate),
                     names_to = "rate_type",
                     values_to = "rate") %>%
        ggplot(aes(x = year, y = rate, color = rate_type)) +
        geom_line(size = 1) +
        geom_point() +
        labs(title = "Birth & Death Rates",
             y = "Rate (%)", x = "Year") +
        theme_minimal()
      
      return(ggplotly(p))
      
    }
    if (input$chart_type == "growth") {
      
      p <- ggplot(df, aes(x = year, y = natural_growth_rate)) +
        geom_line(size = 1, color = "green") +
        geom_point() +
        labs(title = "Natural Growth Rate (%)",
             x = "Year", y = "%") +
        theme_minimal()
      
      return(ggplotly(p))
    }

    if (input$chart_type == "gender") {
      
      p <- ggplot(df, aes(x = year, y = gender_ratio_female100)) +
        geom_line(size = 1, color = "red") +
        geom_point() +
        labs(title = "Gender Ratio (Female per 100 Male)",
             x = "Year", y = "Ratio") +
        theme_minimal()
      
      return(ggplotly(p))
    }

    if (input$chart_type == "urban_rural") {
      
      p <- df %>%
        pivot_longer(cols = c(urban_ratio, rural_ratio),
                     names_to = "type", values_to = "ratio") %>%
        ggplot(aes(x = year, y = ratio, color = type)) +
        geom_line(size = 1) +
        geom_point() +
        labs(title = "Urban vs Rural Population Ratio",
             x = "Year", y = "Ratio (%)") +
        theme_minimal()
      
      return(ggplotly(p))
    }
    
  })
}

shinyApp(ui, server)

