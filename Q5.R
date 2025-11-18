library(ggplot2)
library(gridExtra)

# 10 queens solution vector
solution <- c(10, 6, 4, 7, 3, 5, 2, 1, 9, 8)
# Column of chessboard
columns <- c(1,2,3,4,5,6,7,8,9,10)
# Vector to store attack queen(s)
attacking_queen <- c()

# Function to check row conflict
checkRowConflict <- function(rows){
  # To get the duplicated rows
  dup_rows <- rows[duplicated(rows) | duplicated(rows, fromLast = TRUE)]

  # To get unique duplicated rows
  unique_dup_rows <- unique(dup_rows)
  
  # Exit with true if no queen involved in row conflicts
  if(length(unique_dup_rows) == 0){
    print("No row conflict found")
    return(TRUE)
  }
  
  print("Row conflict found:\n")
  # Check and display the queens that involve in row conflicts
  for(q in unique_dup_rows){
    queens <- which(rows == q)
    # Add queen involve in attacking to attacking_queen vector
    attacking_queen <<- c(attacking_queen, queens)
    cat(sprintf("Row %d → Queens %s\n", q, paste(queens, collapse = ", ")))
  }
  # Exit with false as queen involved in row conflicts
  return(FALSE)
}

# Function to check diagonal conflicts
checkDiagonalConflict <- function(diagonal_identifier, diagonal_type){
  # Identify the duplicated identifier(s)
  duplicated_identifier <- unique(diagonal_identifier[duplicated(diagonal_identifier)])
  
  # If no duplicated identifier, exit with true
  if(length(duplicated_identifier) == 0){
    cat("No ", diagonal_type, " conflict found\n")
    return(TRUE)
  }

  # Index to record number of attacking pair
  pair_index <- 1
  cat(diagonal_type, "conflict found:\n")
  
  # Identify the queens that involve in diagonal conflict
  for(id in duplicated_identifier){
    queens <- which(diagonal_identifier == id)
    attacking_queen <<- c(attacking_queen, queens)
    pairs <- combn(queens, 2)
    
    # Format all combinations
    combination_pairs <- sprintf("(Queen %d, Queen %d)", pairs[1, ], pairs[2, ])
    
    # Print all pairs in one line, separated by commas
    cat("Attacking pair(s)", pair_index, ": ", paste(combination_pairs, collapse = ", "), "\n")
    
    pair_index <- pair_index + 1
  }
  return(FALSE)
}

# Map vector (solution) to 10 x 10 matrix (chessboard)
mapMatrix <- function(solution, attacking_queen){
  chessboard <-  matrix(0, nrow = 10, ncol = 10)
  rownames(chessboard) <- 10:1
  for(col in 1:10){
    # Calculate to convert value to row index
    row_position <- 11 - solution[col]  
    chessboard[row_position, col] <- 1
  }
  
  # Convert the matrix into a dataframe for ggplot
  chess_df <- as.data.frame(as.table(chessboard))
  # Rename default column names
  colnames(chess_df) <- c("Row", "Col", "Value")
  
  # Convert row and col names to numeric for plotting
  # Initially will be factor class
  chess_df$Row <- as.numeric(chess_df$Row)
  chess_df$Col <- as.numeric(chess_df$Col)
  
  # Create a label vector for each queen (Q1, Q2, ...)
  queen_labels <- paste0("Q", 1:10)
  
  # Assign labels only to where Value == 1 (queens)
  chess_df$Label <- ifelse(chess_df$Value == 1, queen_labels[chess_df$Col], "")
  
  # Create new column 'Status' based on attacking queens
  chess_df$Status <- ifelse(
    chess_df$Value == 1 & chess_df$Label %in% paste0("Q", attacking_queen),
    "Unsafe",
    ifelse(chess_df$Value == 1, "Safe", "Empty")
  )
  return(chess_df)
}

# -------- Check solution feasibility -------- 
if(length(solution) != 10){ # Check if solution contains 10 queens exactly
  print("ERROR: Number of queens must be 10 in order to check for solution feasibility!")
}else{ # Check for each conflict
  main_diagonal <- solution - columns  # Use row (solution) - column vector
  anti_diagonal <- solution + columns # Use row (solution) + column vector
  row_conflict <- checkRowConflict(solution)
  main_diagonal_conflict <- checkDiagonalConflict(main_diagonal, "main diagonal")
  anti_diagonal_conflict <- checkDiagonalConflict(anti_diagonal, "anti diagonal")

  # Print solution feasibility after checking
  if(row_conflict && main_diagonal_conflict && anti_diagonal_conflict){
    print("CONCLUSION: Solution is feasible")
  }else{
    print("CONCLUSION: Solution is infeasible")
  }
  
  # Sort to get unique attacking_queen vector
  attacking_queen <- sort(unique(attacking_queen))  
  # Map vector to matrix to draw chessboard 
  chess_df <- mapMatrix(solution, attacking_queen)
  
  # Plot heatmap(chessboard) without conflict status
  plot1 <- ggplot(chess_df, aes(x = Col, y = Row)) +
    # Draw squares
    geom_tile(aes(fill = Value), color = "black") +
    
    # Adding text labels
    geom_text(aes(label = Label), color = "black", size = 3) +
    
    # Coloring settings and fill the squares with color
    scale_fill_gradient(low = "white", high = "orange") +
    
    # Axis settings
    scale_x_continuous(breaks = 1:10) +
    scale_y_reverse(breaks = 1:10, labels = 10:1) + # 'labels =' to make row label start from 10-1
    
    # Make each tile a perfectly square
    coord_fixed() +
    labs(title = "Queens on the Chessboard",
         x = "Column", y = "Row") +
    theme_minimal() +
    theme(
      legend.title = element_blank(),
      panel.grid = element_blank()
    )
  
  
  # Plot heatmap(chessboard) with queens' conflict status
  plot2 <- ggplot(chess_df, aes(x = Col, y = Row, fill = Status)) +
    # Draw squares
    geom_tile(color = "black") +
    
    # Adding text labels
    geom_text(aes(label = Label), color = "black", size = 3) +
    
    # Coloring settings and fill the squares with color
    scale_fill_manual(
      values = c("Safe" = "lightgreen", "Unsafe" = "red", "Empty" = "white")
    ) +
    
    # Axis settings
    scale_x_continuous(breaks = 1:10) +
    scale_y_reverse(breaks = 1:10, labels = 10:1) +  # keep row 10 on top
    
    # Make each tile a perfectly square
    coord_fixed() +
    
    labs(title = "Queens Conflict Status", x = "Column", y = "Row") +
    theme_minimal() +
    theme(
      legend.title = element_blank(),
      panel.grid = element_blank()
    )
  # To display 2 heatmaps (chessboard) side by side 
  grid.arrange(plot1, plot2, ncol = 2)
}





