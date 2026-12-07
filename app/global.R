# Load packages -----------------------------------------------------------

library(shiny)
library(readr)
library(dplyr)
library(readxl)
library(readr)
library(tools)
library(janitor)
library(writexl)
library(bslib)
library(reactable)
library(purrr)
library(markdown)

# Function to Load Files --------------------------------------------------

#function to capitalize Names
.simpleCap <- function(x) {
  s <- strsplit(x, "_")[[1]]
  paste(toupper(substring(s, 1, 1)), substring(s, 2),
        sep = "", collapse = "_")
}

read_file <- function(file_path) {
  ext <- file_ext(file_path)
  
  df <- switch(
    tolower(ext),
    "csv"  = read_csv(file_path),
    "xlsx" = read_excel(path = file_path),
    "xls"  = read_excel(path = file_path),
    stop("Unsupported file extension")
  ) %>%
    mutate(across(contains("Concentration"), ~ as.numeric(as.character(.x))), ) %>%
    clean_names()
  names <- names(df)
  names(df) <- sapply(names, .simpleCap)
  if (!("Lab_Id" %in% names(df))) {
    warning(paste("Column 'Lab_Id' not available in file:", file_path))
  }
  
  return(df)
}


# Function Select Elements ------------------------------------------------

select_elements <- function(df){grep("Concentration", names(df), value = TRUE)}

get_elements <- function(df){gsub(".Concentration","",select_elements(df))}

# Normalization function --------------------------------------------------

normlization_fun <- function(df) {
  Lab_Id <- df["Lab_Id"]
  rows <- df[, select_elements(df)]
  normalized_row <- t(apply(rows, 1, \(row) {
    row_sum <- sum(row, na.rm = TRUE)
    
    if (row_sum == 0) {
      return(rep(0, length(row)))  # Handle rows that sum to 0
      
    }
    
    normalized_row <- row / row_sum * 100
    
    return(normalized_row)
    
  }))
  
  normalized_row <- cbind(Lab_Id, normalized_row)
  
  return(normalized_row)
}


# Drop Null columns function ----------------------------------------------

drop_0cols <- function(df) {
  elem_cols <- select_elements(df)
  
  if (length(elem_cols) == 0)
    return(df)
  
  is_not_zero <- sapply(df[elem_cols], function(col) {
    num_col <- as.numeric(as.character(col))
    sum(num_col, na.rm = TRUE) != 0
  })
  
  # 3. Filter columns to keep
  cols_to_keep <- elem_cols[is_not_zero]
  
  output <- df %>%
    select(!all_of(elem_cols), all_of(cols_to_keep))
  
  return(output)
}

# Function to clean column names ------------------------------------------

clean_colnames <- function(df, round = TRUE) {
  colnames(df) <- gsub(".Concentration", "", names(df))
  if (round) {
    df <- df %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
  }
  return(df)
}

# Function to subset elements ---------------------------------------------

subset_fun <- function(df) {
  df[, select_elements(df)] <- lapply(df[, select_elements(df)], as.numeric)
  output <- df[, c("Lab_Id", select_elements(df))]
  output[output == 0] <- NA_real_
  return(output)
}

# documentation -----------------------------------------------------------

docs_path <- "../docs"
docs_panel <- function(title, file){
  nav_panel(title, includeMarkdown(file.path(docs_path, file)))
}

setup <- docs_panel("Requirements & Data Setup", "setup.md" )
features <- docs_panel("Features & Workflow", "features.md")
contri <- nav_panel("Contributing to the app",includeMarkdown(file.path(docs_path, "contri.md")))
