# Set the working directory for the subsequent import and export operation
setwd("C:/CPC351/Q6/")

# Read text files and convert into matrix form
board1 <- as.matrix(read.table("Q6_Input_01.txt", sep = ";", header = FALSE))
board2 <- as.matrix(read.table("Q6_Input_02.txt", sep = ";", header = FALSE))

# Check duplicate values in each row
checkRow <- function(board){
  violations <- c()
  
  for (i in 1:12){
    row_values <- board[i,]
    duplicate <- unique(row_values[duplicated(row_values)])
    
    if (length(duplicate)>0){
      msg <- paste("Row", i , "contain duplicate value", duplicate)
      violations <- c(violations, msg)
    }
  }
  return(violations)
}

# Check duplicate values in each column
checkCol <- function(board){
  violations <- c()
  
  for (i in 1:12){
    col_values <- board[,i]
    duplicate <- unique(col_values[duplicated(col_values)])
    
    if (length(duplicate)>0){
      msg <- paste("Column", i , "contain duplicate value", duplicate)
      violations <- c(violations, msg)
    }
  }
  return(violations)
}

# Check duplicate values in each block
checkBlock <- function(board){ 
  violations <- c()
  index <- 1
  
  for (i in 1:4){
    row_start <- i*3-2
    row_end <- i*3
    for (j in 1:3){
      col_start <- j*4-3
      col_end <- j*4
  
      block <- board[row_start:row_end , col_start: col_end]
      
      block_values <- as.vector(block)
      duplicate <- unique(block_values[duplicated(block_values)])
  
      if (length(duplicate)>0){
        msg <- paste("Block", index, "(Rows", row_start, "to", row_end, "and Columns", col_start, "to", col_end, ") contain duplicate value", duplicate)
        violations <- c(violations, msg)
      }
      index <- index+1
    }
  }
  return(violations) 
}

# Check puzzle validity
sudoku <- function(board){
  violations <- c(checkRow(board), checkCol(board), checkBlock(board))
  
  if (length(violations)>0){
    cat("The puzzle is an infeasible puzzle.\n")
    cat(paste(violations, collapse = "\n"))
  }
  else{
    cat("The puzzle is a feasible puzzle.")
  }
}

sudoku(board1)
sudoku(board2)
