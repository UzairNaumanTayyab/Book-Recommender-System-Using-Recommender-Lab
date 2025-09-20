# eda_tab.R
# Required packages
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidygeocoder)

# UI function for the EDA tab
eda_tab_ui <- function(id) {
  ns <- NS(id)
  tabPanel("📊 Visualisations",
           sidebarLayout(
             sidebarPanel(
               h4("Exploratory Data Options"),
               helpText("Explore user ratings, book popularity, publication trends, and more.")
             ),
             mainPanel(
               tabsetPanel(
                 tabPanel("Ratings Distribution", plotlyOutput(ns("plot_ratings"))),
                 tabPanel("Top Authors", plotlyOutput(ns("plot_top_authors"))),
                 tabPanel("User Age Distribution", plotlyOutput(ns("plot_age_distribution")))
                 
               )
             )
           )
  )
}

# Server logic for the EDA tab
eda_tab_server <- function(id, book_reference, ratings, books) {
  moduleServer(id, function(input, output, session) {
    
    output$plot_ratings <- renderPlotly({
      p <- ggplot(ratings, aes(x = Book.Rating)) +
        geom_histogram(bins = 10, fill = "steelblue", color = "white") +
        theme_minimal() +
        labs(title = "Distribution of Book Ratings", x = "Rating", y = "Count")
      ggplotly(p)
    })
    
    output$plot_top_authors <- renderPlotly({
      top_authors <- book_reference %>%
        group_by(Book.Author) %>%
        summarise(Count = n()) %>%
        arrange(desc(Count)) %>%
        slice_head(n = 10)
      
      p <- ggplot(top_authors, aes(x = reorder(Book.Author, Count), y = Count)) +
        geom_col(fill = "darkorange") +
        coord_flip() +
        theme_minimal() +
        labs(title = "Top 10 Most Frequent Authors", x = "Author", y = "Number of Books")
      ggplotly(p)
    })
    
    output$plot_age_distribution <- renderPlotly({
      # Clean and filter age if needed
      age_data <- users %>%
        filter(!is.na(Age), Age >= 5, Age <= 100)  # filter out invalid ages
      
      p <- ggplot(age_data, aes(x = Age)) +
        geom_histogram(binwidth = 5, fill = "mediumseagreen", color = "white") +
        theme_minimal() +
        labs(title = "Distribution of User Ages", x = "Age", y = "Number of Users")
      
      ggplotly(p)
    })
    
    
  })
}
