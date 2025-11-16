# Load the dplyr library
library(dplyr)

# Set the working directory for the subsequent import and export operation
setwd("C:/CPC351/Q4/")

# Read the CSV files
df <- read.csv("tracks_features.csv")

file_index <- 0

# Split the dataset into multiple CSV files
for (i in 1:5){
  row_start = (i-1)*250000+1
  row_end = min(i*250000, nrow(df))
  
  for (j in 1:8){
    col_start = (j-1)*3+1
    col_end = j*3

    split_data = df[row_start:row_end, col_start:col_end]
    
    file_index <- file_index + 1
    file_name <- sprintf("spotify_%02d.csv", file_index)
    write.csv(split_data, file_name, row.names = FALSE) 
  }
}

# List all the files in the folder that end with .csv
files <- list.files(pattern = "\\.csv")

complete <- NULL

# Combine each CSV file into a single data frame
for (i in 1:5){
  index_start = (i-1)*8+1
  index_end = i*8
  combine_col = do.call(bind_cols, lapply(files[index_start:index_end], read.csv))
  
  complete <- bind_rows(complete, combine_col)
}