library(shiny)
source("Advanced R Project.R")
source("eda_tab.R")  

colnames(book_reference)

ui <- navbarPage("📚 Book Recommender App",
                 
                 tabPanel("Home",
                          tabPanel("Home",
                                   # Top-right search bar
                                   tags$head(
                                     tags$style(HTML("
      .top-search-bar {
        display: flex;
        justify-content: flex-end;
        align-items: center;
        gap: 10px;
        margin: 10px 20px;
      }
      .top-search-bar select,
      .top-search-bar input,
      .top-search-bar button {
        height: 38px;
      }
    "))
                                   ),
                                   
                                   div(class = "top-search-bar",
                                       selectInput("book_input", NULL,
                                                   choices = sort(unique(book_reference$Book.Title)),
                                                   width = "220px"),
                                       numericInput("num_recs", NULL, 5, min = 1, max = 10, width = "220px"),
                                       actionButton("go_btn", "Find Similar Books")
                                   ),
                            mainPanel(
                              conditionalPanel(
                                condition = "input.go_btn == 0",
                                h4("Top 10 Most Rated Books"),
                                div(style = "overflow-x: auto; white-space: nowrap; margin-bottom: 30px; background: #f5f5f5; padding: 15px 10px; border-radius: 8px;",
                                    uiOutput("top_books_cards")
                                ),
                              ),
                              conditionalPanel(
                                condition = "input.go_btn > 0",
                                h4("Recommended Books:"),
                                div(style = "overflow-x: auto; white-space: nowrap; margin-bottom: 30px; background: #f5f5f5; padding: 15px 10px; border-radius: 8px;",
                                    uiOutput("recommender_cards")
                                ),
                                
                                # Same Author Horizontal List
                                h4("Other Books by the Same Author"),
                                div(style = "overflow-x: auto; white-space: nowrap; margin-bottom: 30px; background: #f5f5f5; padding: 15px 10px; border-radius: 8px;",
                                    uiOutput("same_author_cards")
                                ),
                                
                                # Same Year Horizontal List
                                h4("Books Published the Same Year"),
                                div(style = "overflow-x: auto; white-space: nowrap; background: #f5f5f5; padding: 15px 10px; border-radius: 8px;",
                                    uiOutput("same_year_cards")
                                )
                              )
                            )
                          )
                 ),
                 eda_tab_ui("eda")
)

server <- function(input, output) {
  
  
  output$top_books <- renderTable({
    get_top_books()
  })
  
  # Get recommendations
  recs <- eventReactive(input$go_btn, {
    recommend_books(input$book_input, input$num_recs)
  })
  
  # Get books by same author (reactive)
  same_author_books <- eventReactive(input$go_btn, {
    get_books_by_author(input$book_input)
  })
  
  # Get books from same year (reactive)
  same_year_books <- eventReactive(input$go_btn, {
    get_books_by_year(input$book_input)
  })
  
  output$recommendation_table <- renderTable({
    recs()
  })
  
  output$same_author_cards <- renderUI({
    books <- same_author_books()
    
    # Handle error messages
    if (is.character(books)) {
      return(div(style = "padding: 10px; color: #666;", books))
    }
    
    # Handle empty results
    if (nrow(books) == 0) {
      return(div(style = "padding: 10px; color: #666;", 
                 "No other books by this author found"))
    }
    
    # Create horizontal card list
    tagList(
      div(style = "display: flex; overflow-x: auto; padding-bottom: 10px;",
          lapply(seq_len(nrow(books)), function(i) {
            div(style = "flex: 0 0 auto; width: 180px; margin-right: 15px;",
                div(style = "height: 240px; background: white; border-radius: 8px; overflow: hidden; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
                    if (!is.null(books$Image.URL.S[i]) && !is.na(books$Image.URL.S[i]) && nchar(books$Image.URL.S[i]) > 0) {
                      tags$img(src = books$Image.URL.S[i], 
                               style = "width: 100%; height: 160px; object-fit: cover;")
                    } else {
                      div(style = "height: 160px; background: #f0f0f0; display: flex; align-items: center; justify-content: center;",
                          icon("book", style = "font-size: 48px; color: #999;"))
                    },
                    div(style = "padding: 12px;",
                        h5(style = "margin: 0 0 5px 0; font-size: 14px; white-space: normal;",
                           books$Book.Title[i]),
                        p(style = "margin: 0; font-size: 12px; color: #666;",
                          books$Book.Author[i])
                    )
                )
            )
          })
      )
    )
  })
  
  output$top_books_cards <- renderUI({
    books <- get_top_books()
    
    # Handle error messages
    if (is.character(books)) {
      return(div(style = "padding: 10px; color: #666;", books))
    }
    
    # Handle empty results
    if (nrow(books) == 0) {
      return(div(style = "padding: 10px; color: #666;", 
                 "No other books by this author found"))
    }
    
    # Create horizontal card list
    tagList(
      div(style = "display: flex; overflow-x: auto; padding-bottom: 10px;",
          lapply(seq_len(nrow(books)), function(i) {
            div(style = "flex: 0 0 auto; width: 180px; margin-right: 15px;",
                div(style = "height: 240px; background: white; border-radius: 8px; overflow: hidden; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
                    if (!is.null(books$Image.URL.S[i]) && !is.na(books$Image.URL.S[i]) && nchar(books$Image.URL.S[i]) > 0) {
                      tags$img(src = books$Image.URL.S[i], 
                               style = "width: 100%; height: 160px; object-fit: cover;")
                    } else {
                      div(style = "height: 160px; background: #f0f0f0; display: flex; align-items: center; justify-content: center;",
                          icon("book", style = "font-size: 48px; color: #999;"))
                    },
                    div(style = "padding: 12px;",
                        h5(style = "margin: 0 0 5px 0; font-size: 14px; white-space: normal;",
                           books$Book.Title[i]),
                        p(style = "margin: 0; font-size: 12px; color: #666;",
                          books$Book.Author[i])
                    )
                )
            )
          })
      )
    )
  })
  
  
  output$recommender_cards <- renderUI({
    books <- recs()
    
    # Handle error messages
    if (is.character(books)) {
      return(div(style = "padding: 10px; color: #666;", books))
    }
    
    # Handle empty results
    if (nrow(books) == 0) {
      return(div(style = "padding: 10px; color: #666;", 
                 "No other books by this author found"))
    }
    
    # Create horizontal card list
    tagList(
      div(style = "display: flex; overflow-x: auto; padding-bottom: 10px;",
          lapply(seq_len(nrow(books)), function(i) {
            div(style = "flex: 0 0 auto; width: 180px; margin-right: 15px;",
                div(style = "height: 240px; background: white; border-radius: 8px; overflow: hidden; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
                    if (!is.null(books$Image.URL.S[i]) && !is.na(books$Image.URL.S[i]) && nchar(books$Image.URL.S[i]) > 0) {
                      tags$img(src = books$Image.URL.S[i], 
                               style = "width: 100%; height: 160px; object-fit: cover;")
                    } else {
                      div(style = "height: 160px; background: #f0f0f0; display: flex; align-items: center; justify-content: center;",
                          icon("book", style = "font-size: 48px; color: #999;"))
                    },
                    div(style = "padding: 12px;",
                        h5(style = "margin: 0 0 5px 0; font-size: 14px; white-space: normal;",
                           books$Book.Title[i]),
                        p(style = "margin: 0; font-size: 12px; color: #666;",
                          books$Book.Author[i])
                    )
                )
            )
          })
      )
    )
  })
  
  output$same_year_cards <- renderUI({
    books <- same_year_books()
    
    # Handle error messages
    if (is.character(books)) {
      return(div(style = "padding: 10px; color: #666;", books))
    }
    
    # Handle empty results
    if (nrow(books) == 0) {
      return(div(style = "padding: 10px; color: #666;", 
                 "No other books from this year found"))
    }
    
    # Create cards
    div(style = "display: flex; flex-wrap: nowrap; gap: 15px;",
        lapply(1:nrow(books), function(i) {
          has_image <- !is.null(books$Image.URL.S[i]) && 
            !is.na(books$Image.URL.S[i]) && 
            nchar(books$Image.URL.S[i]) > 0
          
          div(style = "flex: 0 0 auto; width: 180px; height: 280px; background: white; border-radius: 8px; overflow: hidden; box-shadow: 0 2px 8px rgba(0,0,0,0.1);",
              if (has_image) {
                tags$img(src = books$Image.URL.S[i], 
                         style = "width: 100%; height: 160px; object-fit: contain; background: #f5f5f5;")
              } else {
                div(style = "height: 160px; background: #e1e1e1; display: flex; align-items: center; justify-content: center;",
                    icon("calendar-alt", style = "font-size: 48px; color: #555;")
                )
              },
              div(style = "padding: 12px; height: 120px; display: flex; flex-direction: column;",
                  h5(style = "margin: 0 0 8px 0; font-size: 14px; white-space: normal; overflow: hidden; text-overflow: ellipsis; display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical;",
                     books$Book.Title[i]),
                  p(style = "margin: 0; font-size: 12px; color: #666;", 
                    paste("by", books$Book.Author[i])),
                  p(style = "margin: 4px 0 0 0; font-size: 11px; color: #999;",
                    paste("Year:", books$Year.Of.Publication[i]))
              )
          )
        })
    )
  })
  
  eda_tab_server("eda", book_reference = book_reference, ratings = ratings, books)
}

shinyApp(ui = ui, server = server)