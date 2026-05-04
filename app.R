
library(tidyverse)
library(shiny)
library(rinat)
library(leaflet)

# Download iNaturalist data for bats seen in Austin
bats <- get_inat_obs(
  taxon_name = "Chiroptera",
  geo = TRUE,
  bounds = c(30.1, -97.9, 30.5, -97.7)  # Austin, TX coordinates
)

# Save to csv
write.csv(bats, "austin_bats.csv")


# Load data
bats <- read.csv("austin_bats.csv") |>
  mutate(
    observed_on = as.Date(observed_on),
    year = year(observed_on),
    month = month(observed_on),
    species = common_name
  ) |>
  filter(!is.na(latitude), !is.na(longitude), !is.na(year)) |>
  filter(species != "Bats", year >= 2024) # Filtering out unspecified bat category

# UI
ui <- fluidPage(
  titlePanel(h1("Austin Bat Sightings")),
  sidebarLayout(
    sidebarPanel(width = 4,
                 selectInput("species",
                             label = "Choose a species...",
                             choices = c("All", unique(sort(bats$species))),
                             selected = "All"
                 ),
                 selectInput("year",
                             label = "Choose a year...",
                             choices = c("All", unique(sort(bats$year))),
                             selected = "All"
                 ),
                 actionButton("reset", "Reset Filters")
    ),

    mainPanel(width = 8,
              leafletOutput("map"),
              br(),
              h3("Species Abundance"),
              plotOutput("species_plot"),
              br(),
              h3("Seasonal Activity"),
              plotOutput("temporal_plot"),
              br(),
              textOutput("summary_stats")
    )
  )
)


# Server
server <- function(input, output) {

  # Reactive filtered data
  filtered_data <- reactive({
    data <- bats

    if (input$species != "All") {
      data <- data |> filter(species == input$species)
    }

    if (input$year != "All") {
      data <- data |> filter(year == as.numeric(input$year))
    }

    data
  })

  # Reset button
  observeEvent(input$reset, {
    updateSelectInput(session, "species", selected = "All")
    updateSelectInput(session, "year", selected = "All")
  })

  # Map output
  output$map <- renderLeaflet({
    data <- filtered_data()

    # Popup text with species info and iNaturalist link
    popup_text <- paste0(
      "<b>", data$species, "</b><br>",
      "<i>", data$scientific_name, "</i><br>",
      "<a href='", data$url, "' target='_blank'>View on iNaturalist</a>"
    )

    leaflet(data) |>
      addTiles() |>
      addCircleMarkers(
        ~longitude, ~latitude,
        popup = popup_text,
        radius = 5,
        color = "darkred",
        fillOpacity = 0.7
      )
  })

  # Species distribution plot
  output$species_plot <- renderPlot({
    data <- filtered_data()

    data |>
      count(species) |>
      ggplot(aes(x = reorder(species, n), y = n)) +
      geom_col(fill = "purple") +
      coord_flip() +
      labs(title = "Bat Sightings by Species",
           x = "Species", y = "Count") +
      theme_minimal()
  })

  output$temporal_plot <- renderPlot({
    data <- filtered_data()

    data |>
      count(month) |>
      ggplot(aes(x = month, y = n)) +
      geom_line(color = "darkred", size = 1) +
      geom_point(color = "darkred", size = 3) +
      scale_x_continuous(breaks = 1:12,
                         labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                                    "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")) +
      labs(title = "Seasonal Activity Pattern",
           x = "Month", y = "Sightings") +
      theme_minimal()
  })

  # Summary stats
  output$summary_stats <- renderText({
    data <- filtered_data()

    paste(
      "Total Sightings:", nrow(data), "\n",
      "Unique Species:", n_distinct(data$species), "\n",
      "Date Range:", min(data$observed_on), "to", max(data$observed_on)
    )
  })
}

# Running the app
shinyApp(ui = ui, server = server)
