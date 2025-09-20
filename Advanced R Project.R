# Install and load necessary libraries
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("recommenderlab", quietly = TRUE)) install.packages("recommenderlab")
if (!requireNamespace("reshape2", quietly = TRUE)) install.packages("reshape2")

library(tidyverse)
library(recommenderlab)
library(reshape2)

# Load the datasets
books <- read.csv("books.csv")
users <- read.csv("users.csv")
ratings <- read.csv("ratings.csv")

# Data Preparation ---------------------------------------------------------

# Merge ratings and books
ratings_with_books <- merge(ratings, books, by = "ISBN")

# Filter for meaningful data
# Keep users with at least 200 ratings
user_rating_counts <- ratings_with_books %>%
  group_by(User.ID) %>%
  summarise(rating_count = n()) %>%
  filter(rating_count >= 200)

# Keep books with at least 50 ratings
book_rating_counts <- ratings_with_books %>%
  group_by(ISBN) %>%
  summarise(book_count = n()) %>%
  filter(book_count >= 50)

# Filter the ratings
filtered_ratings <- ratings_with_books %>%
  filter(User.ID %in% user_rating_counts$User.ID,
         ISBN %in% book_rating_counts$ISBN)

# Create a clean book reference table
book_reference <- filtered_ratings %>%
  select(ISBN, Book.Title, Book.Author) %>%
  distinct(ISBN, .keep_all = TRUE)

# Create rating matrix -----------------------------------------------------

# Create user-item matrix
rating_matrix <- filtered_ratings %>%
  select(User.ID, ISBN, Book.Rating) %>%
  # Take average rating if multiple ratings exist for same user-book pair
  group_by(User.ID, ISBN) %>%
  summarise(Book.Rating = mean(Book.Rating, na.rm = TRUE)) %>%
  ungroup() %>%
  # Convert to wide format
  pivot_wider(names_from = ISBN, values_from = Book.Rating, values_fill = 0) %>%
  as.data.frame()

# Set row names and remove User.ID column
rownames(rating_matrix) <- rating_matrix$User.ID
rating_matrix <- rating_matrix[, -1]

# Convert to realRatingMatrix
rating_matrix <- as(as.matrix(rating_matrix), "realRatingMatrix")

# Create recommendation function -------------------------------------------

recommend_books <- function(book_title, n_recommendations = 5) {
  # Standardize the input title
  book_title <- tolower(trimws(book_title))
  
  # Find the ISBN for the requested book
  book_isbn <- book_reference %>%
    filter(tolower(trimws(Book.Title)) == book_title) %>%
    pull(ISBN) %>%
    first()
  
  if (is.na(book_isbn)) {
    return(paste("Book not found in our database:", book_title))
  }
  
  # Calculate similarity (cosine) between items
  similarity_matrix <- similarity(rating_matrix, method = "cosine", which = "items")
  
  # Convert to matrix and set row/col names
  sim_matrix <- as.matrix(similarity_matrix)
  rownames(sim_matrix) <- colnames(sim_matrix) <- colnames(rating_matrix)
  
  # Find similar items
  similar_items <- sort(sim_matrix[book_isbn, ], decreasing = TRUE)
  
  # Get top N similar items (excluding self)
  top_items <- similar_items[2:(n_recommendations + 1)]
  
  # Get book details for recommendations
  recommendations <- book_reference %>%
    filter(ISBN %in% names(top_items)) %>%
    left_join(books %>% select(ISBN, Image.URL.S), by = "ISBN") %>%
    mutate(Similarity = top_items[match(ISBN, names(top_items))]) %>%
    arrange(desc(Similarity)) %>%
    select(Book.Title, Book.Author, Image.URL.S)
  
  return(recommendations)
}
get_top_books <- function(n = 10) {
  # Step 1: Calculate average rating and count per ISBN
  top_books_stats <- ratings_with_books %>%
    filter(ISBN %in% book_reference$ISBN) %>%
    group_by(ISBN, Book.Title, Book.Author) %>%
    summarise(
      Average.Rating = mean(Book.Rating, na.rm = TRUE),
      Rating.Count = n(),
      .groups = "drop"
    ) %>%
    arrange(desc(Rating.Count)) %>%
    head(n)
  
  # Step 2: Join with book details like Image.URL.S
  top_books <- top_books_stats %>%
    left_join(books %>% select(ISBN, Image.URL.S), by = "ISBN") %>%
    select(Book.Title, Book.Author, Average.Rating, Rating.Count, Image.URL.S)
  
  return(top_books)
}


get_books_by_author <- function(book_title) {
  # Standardize the input title
  book_title <- tolower(trimws(book_title))
  
  # Find the author and ISBN for the requested book
  book_info <- book_reference %>%
    filter(tolower(trimws(Book.Title)) == book_title) %>%
    select(ISBN, Book.Author) %>%
    distinct() %>%
    slice(1)  # Take just the first match if multiple exist
  
  if (nrow(book_info) == 0) {
    return(paste("Book not found in our database:", book_title))
  }
  
  # Get all books by this author excluding the input book
  author_books <- book_reference %>%
    filter(Book.Author %in% book_info$Book.Author,  # Use %in% instead of ==
           ISBN != book_info$ISBN) %>%  # Exclude the input book
    left_join(books %>% select(ISBN, Image.URL.S), by = "ISBN") %>%
    select(Book.Title, Book.Author, Image.URL.S) %>%
    arrange(Book.Title) %>%
    distinct()
  
  if (nrow(author_books) == 0) {
    return(paste("No other books found for author:", book_info$Book.Author))
  }
  
  return(author_books)
}

get_books_by_year <- function(book_title) {
  # Standardize the input title
  book_title <- tolower(trimws(book_title))
  
  # Find the year and ISBN for the requested book
  book_info <- books %>%
    filter(tolower(trimws(Book.Title)) == book_title) %>%
    select(ISBN, Year.Of.Publication) %>%
    distinct() %>%
    slice(1)  # Take just the first match if multiple exist
  
  if (nrow(book_info) == 0) {
    return(paste("Book not found in our database:", book_title))
  }
  
  # Get publication year (handle potential non-numeric values)
  pub_year <- as.numeric(as.character(book_info$Year.Of.Publication[1]))
  
  if (is.na(pub_year)) {
    return(paste("No valid publication year found for:", book_title))
  }
  
  # Get all books from the same year (excluding the input book)
  same_year_books <- books %>%
    filter(Year.Of.Publication == pub_year,
           ISBN != book_info$ISBN) %>%  # Exclude the input book
    inner_join(book_reference, by = "ISBN") %>%
    select(Book.Title = Book.Title.x,
           Book.Author = Book.Author.y,
           Year.Of.Publication,
           Image.URL.S) %>%
    arrange(Book.Title) %>%
    distinct()
  
  if (nrow(same_year_books) == 0) {
    return(paste("No other books found published in", pub_year))
  }
  
  return(same_year_books)
}
# Get books published the same year as "The Da Vinci Code"
get_books_by_author("24 hours")

# Get books published the same year as "Harry Potter and the Sorcerer's Stone"
get_books_by_year("Harry Potter and the Sorcerer's Stone")

books %>% 
  filter(Book.Title == "Harry Potter and the Sorcerer's Stone") %>%
  inner_join(book_reference, by = "ISBN") %>%
  colnames()

