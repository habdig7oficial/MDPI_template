# Helper functions for LInSARRFE Lee Filter
# These functions modularize the window extraction and caching logic
# to enable parallelization and reduce code duplication

#' Get window indices for directional 11x11 windows
#' 
#' Returns a list containing row and column indices for extracting
#' an 11x11 directional window from the image centered at (i,j).
#' There are 20 directional windows representing 20 angles (0° to 19π/20).
#'
#' @param direction Integer from 1 to 20 indicating the direction
#' @param i Integer, center row index
#' @param j Integer, center column index
#' @return List with elements:
#'   - window_rows: vector of row indices to extract
#'   - window_cols: vector of column indices to extract
#'   - target_rows: vector of row indices in the 11x11 result matrix
#'   - target_cols: vector of column indices in the 11x11 result matrix
#'
get_window_indices <- function(direction, i, j) {
  # Returns list of (window_row, window_col, target_row, target_col)
  # Each element corresponds to one assignment in the original code
  
  specs <- list()
  
  if (direction == 1) {
    # window1[5:7,1:11]<- imageRaster[(i-1):(i+1), (j-5):(j+5)]
    specs[[1]] <- list(img_rows = (i-1):(i+1), img_cols = (j-5):(j+5),
                       win_rows = 5:7, win_cols = 1:11)
  } else if (direction == 2) {
    specs[[1]] <- list(img_rows = (i+2), img_cols = (j-5):(j-2), win_rows = 7, win_cols = 1:4)
    specs[[2]] <- list(img_rows = (i+1), img_cols = (j-5):(j+1), win_rows = 6, win_cols = 1:7)
    specs[[3]] <- list(img_rows = i, img_cols = (j-5):(j+5), win_rows = 5, win_cols = 1:11)
    specs[[4]] <- list(img_rows = (i-1), img_cols = (j-1):(j+5), win_rows = 4, win_cols = 5:11)
    specs[[5]] <- list(img_rows = (i-2), img_cols = (j+2):(j+5), win_rows = 3, win_cols = 8:11)
  } else if (direction == 3) {
    specs[[1]] <- list(img_rows = (i+3), img_cols = (j+4):(j+5), win_rows = 3, win_cols = 10:11)
    specs[[2]] <- list(img_rows = (i+2), img_cols = (j+2):(j+5), win_rows = 4, win_cols = 8:11)
    specs[[3]] <- list(img_rows = (i+1), img_cols = (j-1):(j+5), win_rows = 5, win_cols = 5:11)
    specs[[4]] <- list(img_rows = i, img_cols = (j-2):(j+2), win_rows = 6, win_cols = 4:8)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-5):(j+1), win_rows = 7, win_cols = 1:7)
    specs[[6]] <- list(img_rows = (i+2), img_cols = (j-5):(j-2), win_rows = 8, win_cols = 1:4)
    specs[[7]] <- list(img_rows = (i+3), img_cols = (j-5):(j-4), win_rows = 9, win_cols = 1:2)
  } else if (direction == 4) {
    specs[[1]] <- list(img_rows = (i-4), img_cols = (j+5), win_rows = 2, win_cols = 11)
    specs[[2]] <- list(img_rows = (i-3), img_cols = (j+4):(j+5), win_rows = 3, win_cols = 10:11)
    specs[[3]] <- list(img_rows = (i-2), img_cols = (j+2):(j+5), win_rows = 4, win_cols = 8:11)
    specs[[4]] <- list(img_rows = (i-1), img_cols = (j-1):(j+4), win_rows = 5, win_cols = 5:10)
    specs[[5]] <- list(img_rows = i, img_cols = (j-2):(j+2), win_rows = 6, win_cols = 4:8)
    specs[[6]] <- list(img_rows = (i+1), img_cols = (j-4):(j+1), win_rows = 7, win_cols = 2:7)
    specs[[7]] <- list(img_rows = (i+2), img_cols = (j-5):(j-2), win_rows = 8, win_cols = 1:4)
    specs[[8]] <- list(img_rows = (i+3), img_cols = (j-5):(j-4), win_rows = 9, win_cols = 1:2)
    specs[[9]] <- list(img_rows = (i+4), img_cols = (j-5), win_rows = 10, win_cols = 1)
  } else if (direction == 5) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-5), win_rows = 11, win_cols = 1)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-5):(j-4), win_rows = 10, win_cols = 1:2)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-5):(j-3), win_rows = 9, win_cols = 1:3)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j-4):(j-2), win_rows = 8, win_cols = 2:4)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-3):(j+1), win_rows = 7, win_cols = 3:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-2):(j+2), win_rows = 6, win_cols = 4:8)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+3), win_rows = 5, win_cols = 5:9)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j+2):(j+4), win_rows = 4, win_cols = 8:10)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j+3):(j+5), win_rows = 3, win_cols = 9:11)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j+4):(j+5), win_rows = 2, win_cols = 10:11)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j+5), win_rows = 1, win_cols = 11)
  } else if (direction == 6) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-5):(j-4), win_rows = 11, win_cols = 1:2)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-5):(j-3), win_rows = 10, win_cols = 1:3)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-4):(j-2), win_rows = 9, win_cols = 2:4)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j-3):(j-1), win_rows = 8, win_cols = 3:5)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-2):j, win_rows = 7, win_cols = 4:6)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = j:(j+2), win_rows = 5, win_cols = 6:8)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j+1):(j+3), win_rows = 4, win_cols = 7:9)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j+2):(j+4), win_rows = 3, win_cols = 8:10)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j+3):(j+5), win_rows = 2, win_cols = 9:11)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j+4):(j+5), win_rows = 1, win_cols = 10:11)
  } else if (direction == 7) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-5):(j-3), win_rows = 11, win_cols = 1:3)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-4):(j-2), win_rows = 10, win_cols = 2:4)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-3):(j-1), win_rows = 9, win_cols = 3:5)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j-3):(j-1), win_rows = 8, win_cols = 3:5)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-3):j, win_rows = 7, win_cols = 3:6)
    specs[[6]] <- list(img_rows = i, img_cols = (j-2):(j+2), win_rows = 6, win_cols = 4:8)
    specs[[7]] <- list(img_rows = (i-1), img_cols = j:(j+3), win_rows = 5, win_cols = 6:9)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j+1):(j+3), win_rows = 4, win_cols = 7:9)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j+1):(j+3), win_rows = 3, win_cols = 7:9)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j+2):(j+4), win_rows = 2, win_cols = 8:10)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j+3):(j+5), win_rows = 1, win_cols = 9:11)
  } else if (direction == 8) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-4):(j-2), win_rows = 11, win_cols = 2:4)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-3):(j-1), win_rows = 10, win_cols = 3:5)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-2):(j-1), win_rows = 9, win_cols = 4:5)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j-2):(j-1), win_rows = 8, win_cols = 4:5)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-2):j, win_rows = 7, win_cols = 4:6)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+2), win_rows = 6, win_cols = 5:8)
    specs[[7]] <- list(img_rows = (i-1), img_cols = j:(j+2), win_rows = 5, win_cols = 6:8)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j+1):(j+2), win_rows = 4, win_cols = 7:8)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j+1):(j+2), win_rows = 3, win_cols = 7:8)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j+1):(j+3), win_rows = 2, win_cols = 7:9)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j+2):(j+4), win_rows = 1, win_cols = 8:10)
  } else if (direction == 9) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-3):(j-1), win_rows = 11, win_cols = 3:5)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-1):(j+1), win_rows = 10, win_cols = 5:7)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-1):(j+1), win_rows = 9, win_cols = 5:7)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+1), win_rows = 8, win_cols = 6:7)
    specs[[5]] <- list(img_rows = (i+1), img_cols = j:(j+1), win_rows = 7, win_cols = 6:7)
    specs[[6]] <- list(img_rows = i, img_cols = j:(j+2), win_rows = 6, win_cols = 6:8)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j+1):(j+2), win_rows = 5, win_cols = 7:8)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j+1):(j+2), win_rows = 4, win_cols = 7:8)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j+1):(j+3), win_rows = 3, win_cols = 7:9)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j+1):(j+3), win_rows = 2, win_cols = 7:9)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j+2):(j+4), win_rows = 1, win_cols = 8:10)
  } else if (direction == 10) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j-2):j, win_rows = 11, win_cols = 4:6)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j-2):j, win_rows = 10, win_cols = 4:6)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j-2):j, win_rows = 9, win_cols = 4:6)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j-1):j, win_rows = 8, win_cols = 5:6)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-1):(j+1), win_rows = 7, win_cols = 5:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+1), win_rows = 5, win_cols = 5:7)
    specs[[8]] <- list(img_rows = (i-2), img_cols = j:(j+1), win_rows = 4, win_cols = 6:7)
    specs[[9]] <- list(img_rows = (i-3), img_cols = j:(j+2), win_rows = 3, win_cols = 6:8)
    specs[[10]] <- list(img_rows = (i-4), img_cols = j:(j+2), win_rows = 2, win_cols = 6:8)
    specs[[11]] <- list(img_rows = (i-5), img_cols = j:(j+2), win_rows = 1, win_cols = 6:8)
  } else if (direction == 11) {
    specs[[1]] <- list(img_rows = (i-5):(i+5), img_cols = (j-1):(j+1), win_rows = 1:11, win_cols = 5:7)
  } else if (direction == 12) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = j:(j+2), win_rows = 11, win_cols = 6:8)
    specs[[2]] <- list(img_rows = (i+4), img_cols = j:(j+2), win_rows = 10, win_cols = 6:8)
    specs[[3]] <- list(img_rows = (i+3), img_cols = j:(j+2), win_rows = 9, win_cols = 6:8)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+2), win_rows = 8, win_cols = 6:8)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-1):(j+1), win_rows = 7, win_cols = 5:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+1), win_rows = 5, win_cols = 5:7)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-2):j, win_rows = 4, win_cols = 4:6)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-2):j, win_rows = 3, win_cols = 4:6)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-2):j, win_rows = 2, win_cols = 4:6)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-2):j, win_rows = 1, win_cols = 4:6)
  } else if (direction == 13) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j+1):(j+3), win_rows = 11, win_cols = 7:9)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j+1):(j+3), win_rows = 10, win_cols = 7:9)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j+1):(j+2), win_rows = 9, win_cols = 7:8)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+2), win_rows = 8, win_cols = 6:8)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-1):(j+1), win_rows = 7, win_cols = 5:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+1), win_rows = 5, win_cols = 5:7)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-2):j, win_rows = 4, win_cols = 4:6)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-2):(j-1), win_rows = 3, win_cols = 4:5)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-3):(j-1), win_rows = 2, win_cols = 3:5)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-3):(j-1), win_rows = 1, win_cols = 3:5)
  } else if (direction == 14) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j+2):(j+4), win_rows = 11, win_cols = 8:10)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j+1):(j+3), win_rows = 10, win_cols = 7:9)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j+1):(j+2), win_rows = 9, win_cols = 7:8)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+2), win_rows = 8, win_cols = 6:8)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-1):(j+1), win_rows = 7, win_cols = 5:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+1), win_rows = 5, win_cols = 5:7)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-2):j, win_rows = 4, win_cols = 4:6)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-2):(j-1), win_rows = 3, win_cols = 4:5)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-3):(j-1), win_rows = 2, win_cols = 3:5)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-4):(j-2), win_rows = 1, win_cols = 2:4)
  } else if (direction == 15) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j+3):(j+5), win_rows = 11, win_cols = 9:11)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j+2):(j+4), win_rows = 10, win_cols = 8:10)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j+1):(j+3), win_rows = 9, win_cols = 7:9)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+2), win_rows = 8, win_cols = 6:8)
    specs[[5]] <- list(img_rows = (i+1), img_cols = (j-1):(j+1), win_rows = 7, win_cols = 5:7)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-1):(j+1), win_rows = 5, win_cols = 5:7)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-2):j, win_rows = 4, win_cols = 4:6)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-3):(j-1), win_rows = 3, win_cols = 3:5)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-4):(j-2), win_rows = 2, win_cols = 2:4)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-5):(j-3), win_rows = 1, win_cols = 1:3)
  } else if (direction == 16) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j+4):(j+5), win_rows = 11, win_cols = 10:11)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j+3):(j+5), win_rows = 10, win_cols = 9:11)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j+2):(j+4), win_rows = 9, win_cols = 8:10)
    specs[[4]] <- list(img_rows = (i+2), img_cols = (j+1):(j+3), win_rows = 8, win_cols = 7:9)
    specs[[5]] <- list(img_rows = (i+1), img_cols = j:(j+2), win_rows = 7, win_cols = 6:8)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-2):j, win_rows = 5, win_cols = 4:6)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-3):(j-1), win_rows = 4, win_cols = 3:5)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-4):(j-2), win_rows = 3, win_cols = 2:4)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-5):(j-3), win_rows = 2, win_cols = 1:3)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-5):(j-4), win_rows = 1, win_cols = 1:2)
  } else if (direction == 17) {
    specs[[1]] <- list(img_rows = (i+5), img_cols = (j+5), win_rows = 11, win_cols = 11)
    specs[[2]] <- list(img_rows = (i+4), img_cols = (j+4):(j+5), win_rows = 10, win_cols = 10:11)
    specs[[3]] <- list(img_rows = (i+3), img_cols = (j+1):(j+5), win_rows = 9, win_cols = 7:11)
    specs[[4]] <- list(img_rows = (i+2), img_cols = j:(j+4), win_rows = 8, win_cols = 6:10)
    specs[[5]] <- list(img_rows = (i+1), img_cols = j:(j+3), win_rows = 7, win_cols = 6:9)
    specs[[6]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[7]] <- list(img_rows = (i-1), img_cols = (j-3):j, win_rows = 5, win_cols = 3:6)
    specs[[8]] <- list(img_rows = (i-2), img_cols = (j-4):j, win_rows = 4, win_cols = 2:6)
    specs[[9]] <- list(img_rows = (i-3), img_cols = (j-5):(j-1), win_rows = 3, win_cols = 1:5)
    specs[[10]] <- list(img_rows = (i-4), img_cols = (j-5):(j-4), win_rows = 2, win_cols = 1:2)
    specs[[11]] <- list(img_rows = (i-5), img_cols = (j-5), win_rows = 1, win_cols = 1)
  } else if (direction == 18) {
    specs[[1]] <- list(img_rows = (i+4), img_cols = (j+5), win_rows = 10, win_cols = 11)
    specs[[2]] <- list(img_rows = (i+3), img_cols = (j+4):(j+5), win_rows = 9, win_cols = 10:11)
    specs[[3]] <- list(img_rows = (i+2), img_cols = j:(j+5), win_rows = 8, win_cols = 6:11)
    specs[[4]] <- list(img_rows = (i+1), img_cols = j:(j+4), win_rows = 7, win_cols = 6:10)
    specs[[5]] <- list(img_rows = i, img_cols = (j-1):(j+1), win_rows = 6, win_cols = 5:7)
    specs[[6]] <- list(img_rows = (i-1), img_cols = (j-4):j, win_rows = 5, win_cols = 2:6)
    specs[[7]] <- list(img_rows = (i-2), img_cols = (j-5):j, win_rows = 4, win_cols = 1:6)
    specs[[8]] <- list(img_rows = (i-3), img_cols = (j-5):(j-4), win_rows = 3, win_cols = 1:2)
    specs[[9]] <- list(img_rows = (i-4), img_cols = (j-5), win_rows = 2, win_cols = 1)
  } else if (direction == 19) {
    specs[[1]] <- list(img_rows = (i+3), img_cols = (j+5), win_rows = 9, win_cols = 11)
    specs[[2]] <- list(img_rows = (i+2), img_cols = (j+3):(j+5), win_rows = 8, win_cols = 9:11)
    specs[[3]] <- list(img_rows = (i+1), img_cols = (j-1):(j+5), win_rows = 7, win_cols = 5:11)
    specs[[4]] <- list(img_rows = i, img_cols = (j-4):(j+4), win_rows = 6, win_cols = 2:10)
    specs[[5]] <- list(img_rows = (i-1), img_cols = (j-5):j, win_rows = 5, win_cols = 1:6)
    specs[[6]] <- list(img_rows = (i-2), img_cols = (j-5):(j-3), win_rows = 4, win_cols = 1:3)
    specs[[7]] <- list(img_rows = (i-3), img_cols = (j-5), win_rows = 3, win_cols = 1)
  } else if (direction == 20) {
    specs[[1]] <- list(img_rows = (i+2), img_cols = (j+3):(j+5), win_rows = 8, win_cols = 9:11)
    specs[[2]] <- list(img_rows = (i+1), img_cols = (j-1):(j+5), win_rows = 7, win_cols = 5:11)
    specs[[3]] <- list(img_rows = i, img_cols = (j-5):(j+5), win_rows = 6, win_cols = 1:11)
    specs[[4]] <- list(img_rows = (i-1), img_cols = (j-5):(j+1), win_rows = 5, win_cols = 1:7)
    specs[[5]] <- list(img_rows = (i-2), img_cols = (j-5):(j-3), win_rows = 4, win_cols = 1:3)
  }
  
  return(specs)
}

#' Extract window from image using specifications
#'
#' @param imageRaster Matrix of phase values
#' @param specs List from get_window_indices
#' @return 11x11 matrix with extracted window data
#'
extract_window_from_specs <- function(imageRaster, specs) {
  window <- matrix(0, nrow = 11, ncol = 11)
  
  for (spec in specs) {
    img_rows <- spec$img_rows
    img_cols <- spec$img_cols
    win_rows <- spec$win_rows
    win_cols <- spec$win_cols
    
    window[win_rows, win_cols] <- imageRaster[img_rows, img_cols]
  }
  
  return(window)
}

#' Create integral cache for coherence values
#'
#' Pre-computes the psi_xi threshold value for all unique coherence values
#' in the coherence_map, avoiding redundant integration calculations.
#'
#' @param coherence_map Matrix of coherence values
#' @param param Vector [initial_rho, mean_phase, num_looks]
#' @param xi Integration limit parameter
#' @return List with:
#'   - cache: environment mapping coherence -> psi_xi value
#'   - coherence_lookup: named numeric vector for fast lookup
#'
create_integral_cache <- function(coherence_map, param, xi, source_func) {
  
  integral_func <- function(l) {
    integrate(source_func, lower = -l, upper = l, subdivisions = 1000, param = param)$value
  }
  
  # Get unique coherence values
  unique_coherences <- sort(unique(as.vector(coherence_map)))
  unique_coherences <- unique_coherences[!is.na(unique_coherences)]
  
  # Pre-compute psi_xi for each unique coherence
  psi_xi_lookup <- numeric(length(unique_coherences))
  names(psi_xi_lookup) <- as.character(unique_coherences)
  
  tolerance <- 0.001
  integral_target <- xi
  lower_limit <- -pi
  upper_limit <- pi
  psi_xi_default <- (-lower_limit + upper_limit) / 2
  
  for (k in seq_along(unique_coherences)) {
    rho <- unique_coherences[k]
    param_local <- param
    param_local[1] <- rho
    
    estimated_value <- integral_func(psi_xi_default)
    psi_xi <- psi_xi_default
    
    # Binary search for psi_xi that satisfies integral constraint
    test_values <- seq(0.1, pi, length.out = 500)
    for (test_val in test_values) {
      estimated_value <- integral_func(test_val)
      if (abs(estimated_value - integral_target) < tolerance) {
        psi_xi <- test_val
        break
      }
    }
    
    psi_xi_lookup[k] <- psi_xi
  }
  
  # Create environment-based cache for fast lookup
  cache_env <- new.env(hash = TRUE)
  for (i in seq_along(psi_xi_lookup)) {
    assign(as.character(unique_coherences[i]), psi_xi_lookup[i], envir = cache_env)
  }
  
  list(cache = cache_env, lookup = psi_xi_lookup)
}

#' Get cached psi_xi value for a coherence value
#'
#' @param rho Coherence value (numeric scalar)
#' @param cache Cache environment or lookup vector
#' @return psi_xi threshold value
#'
get_cached_psi_xi <- function(rho, cache) {
  rho_str <- as.character(rho)
  
  if (is.environment(cache)) {
    if (exists(rho_str, envir = cache)) {
      get(rho_str, envir = cache)
    } else {
      NA
    }
  } else if (is.numeric(cache) && !is.null(names(cache))) {
    cache[rho_str]
  } else {
    NA
  }
}

#' Process a single pixel with all 20 directional windows
#'
#' This function encapsulates the core per-pixel logic of the Lee Filter.
#' It extracts 20 directional windows, applies the filter, and returns
#' the filtered pixel value and window index for result write-back.
#'
#' @param i Integer row index (in valid range)
#' @param j Integer column index (in valid range)
#' @param imageRaster Matrix of phase values
#' @param coherence_map Matrix of coherence values
#' @param param Vector [coherence_at_i_j, mean_phase, num_looks]
#' @param psi_xi Threshold for pixel selection
#' @param eth Coherence threshold for edge detection
#' @param window_angle Vector of 20 angles (0 to 19π/20)
#' @param source_func dFuncGierullEq7 function
#' @return List containing:
#'   - pos_window_end_angle: Index (1-20) of selected direction
#'   - filtered_value: Filtered phase value
#'   - angle_selected: Selected angle in radians
#'
process_pixel <- function(i, j, imageRaster, coherence_map, param, psi_xi, eth, 
                          window_angle, source_func) {
  
  # Helper functions (copied from main function for encapsulation)
  mean_circular <- function(window) {
    C <- mean(Re(cos(window)))
    S <- mean(Re(sin(window)))
    
    if (is.complex(C) || is.complex(S)) {
      return(NA)
    }
    
    if (C > 0) {
      psi_barr <- atan(S / C)
    } else if (C < 0 && S >= 0) {
      psi_barr <- atan(S / C) + pi
    } else if (C < 0 && S < 0) {
      psi_barr <- atan(S / C) - pi
    } else if (C == 0 && S > 0) {
      psi_barr <- pi / 2
    } else {  # C == 0 && S < 0
      psi_barr <- -pi / 2
    }
    return(psi_barr)
  }
  
  var_circular <- function(window) {
    C1 <- mean(cos(window))
    S1 <- mean(sin(window))
    R <- sqrt(C1^2 + S1^2)
    var_psi <- 1 - R
    return(var_psi)
  }
  
  calculate_mean_complex <- function(window) {
    window <- window[!is.na(window)]
    if (length(window) == 0) return(NA)
    complex_values <- exp(1i * window)
    mean_complex <- mean(complex_values)
    mean_phase <- Arg(mean_complex)
    return(mean_phase)
  }
  
  filter_3x3_mod <- function(image) {
    filtered_image <- image
    for (ii in 2:(nrow(image) - 1)) {
      for (jj in 2:(ncol(image) - 1)) {
        window <- image[(ii - 1):(ii + 1), (jj - 1):(jj + 1)]
        unwrap <- unwrap_phase(window)
        sortedPhases <- sort(unwrap)
        psi_c1 <- unwrap[2, 2]
        if (psi_c1 < sortedPhases[3] || psi_c1 > sortedPhases[7]) {
          filtered_image[ii, jj] <- mean_circular(sortedPhases[3:7])
        }
      }
    }
    return(filtered_image)
  }
  
  unwrap_phase <- function(phase_matrix) {
    if (!is.matrix(phase_matrix)) {
      phase_matrix <- as.matrix(phase_matrix)
    }
    rows <- nrow(phase_matrix)
    cols <- ncol(phase_matrix)
    
    unwrapped <- matrix(0, nrow = rows, ncol = cols)
    unwrapped[1, 1] <- phase_matrix[1, 1]
    
    for (ii in 1:rows) {
      for (jj in 1:cols) {
        if (jj > 1) {
          diff_x <- phase_matrix[ii, jj] - phase_matrix[ii, jj - 1]
          unwrapped[ii, jj] <- unwrapped[ii, jj - 1] + ifelse(diff_x > pi, diff_x - 2 * pi,
                                                              ifelse(diff_x < -pi, diff_x + 2 * pi, diff_x))
        } else if (ii > 1) {
          diff_y <- phase_matrix[ii, jj] - phase_matrix[ii - 1, jj]
          unwrapped[ii, jj] <- unwrapped[ii - 1, jj] + ifelse(diff_y > pi, diff_y - 2 * pi,
                                                              ifelse(diff_y < -pi, diff_y + 2 * pi, diff_y))
        }
      }
    }
    return(unwrapped)
  }
  
  select_pixels <- function(window_selected, psi_xi) {
    psi_c <- window_selected[6, 6]
    selected_pixels <- window_selected[
      window_selected > (psi_c - psi_xi) & window_selected <= (psi_c + psi_xi)
    ]
    return(selected_pixels)
  }
  
  # Extract 20 directional windows
  all_windows <- list()
  for (dir in 1:20) {
    specs <- get_window_indices(dir, i, j)
    all_windows[[dir]] <- extract_window_from_specs(imageRaster, specs)
  }
  
  # Calculate mean complex for each window
  averages <- sapply(all_windows, calculate_mean_complex)
  
  # Find window with maximum coherence
  pos_window_end_angle <- which.max(Mod(averages))
  window_selected <- all_windows[[pos_window_end_angle]]
  angle_selected <- window_angle[pos_window_end_angle]
  
  # Low coherence handling
  if (max(Mod(averages)) < eth) {
    # Use weighted isotropic estimate
    w <- matrix(0, nrow = 13, ncol = 13)
    for (kx in 1:13) {
      for (ky in 1:13) {
        w[kx, ky] <- 1 / sqrt((kx - 7)^2 + (ky - 7)^2)
      }
    }
    w[7, 7] <- 0  # Delete masked pixels
    expValues <- matrix(exp(1i * angle_selected), nrow = 13, ncol = 13)
    weightedSum <- sum(w * expValues, na.rm = TRUE) / sum(w, na.rm = TRUE)
    adjustedAngle <- Arg(weightedSum)
    differences <- abs(window_angle - adjustedAngle)
    index_closest_to_zero <- which.min(differences)
    window_selected <- all_windows[[index_closest_to_zero]]
    angle_selected <- window_angle[index_closest_to_zero]
    pos_window_end_angle <- index_closest_to_zero
  }
  
  # Apply 3x3 filter
  window_selected_filtered_3x3 <- filter_3x3_mod(window_selected)
  
  # Select pixels within psi_xi threshold
  pixel_select1 <- select_pixels(window_selected_filtered_3x3, psi_xi)
  pixel_select1 <- pixel_select1[!is.na(pixel_select1)]
  pixel_select <- unwrap_phase(pixel_select1)
  
  # Compute filtered value using Gierull model
  f <- function(pixel_select) { pixel_select * source_func(pixel_select, param) }
  psi_bar <- integrate(f, lower = -psi_xi, upper = psi_xi, subdivisions = 1000)$value
  
  f2 <- function(pixel_select) { (pixel_select - psi_bar)^2 * source_func(pixel_select, param) }
  sigma_v_squared <- integrate(f2, lower = -psi_xi, upper = psi_xi, subdivisions = 1000)$value
  
  if (param[1] < 0.1) {
    # Low coherence: use pixel-wise estimate
    filtered_value <- pixel_select[ceiling(length(pixel_select) / 2)]
  } else {
    # High coherence: apply Wiener filter
    b <- 1 - (sigma_v_squared / var_circular(as.vector(pixel_select)))
    b <- pmax(0, pmin(1, b))
    filtered_value <- mean_circular(as.vector(pixel_select)) + 
                      b * (pixel_select[ceiling(length(pixel_select) / 2)] - 
                           mean_circular(as.vector(pixel_select)))
  }
  
  return(list(
    pos_window_end_angle = pos_window_end_angle,
    filtered_value = filtered_value,
    angle_selected = angle_selected,
    window_selected_filtered_3x3 = window_selected_filtered_3x3,
    pixel_select = pixel_select
  ))
}

#' Write pixel results back to final image
#'
#' Takes processed pixel results and updates the final_image matrix
#' at the appropriate locations based on the selected window direction.
#'
#' @param final_image Reference to result matrix (modified in place)
#' @param i Row index
#' @param j Column index
#' @param pixel_result List from process_pixel()
#' @return Updated final_image (invisible)
#'
write_pixel_result <- function(final_image, i, j, pixel_result) {
  
  window_selected_filtered_3x3b <- pixel_result$window_selected_filtered_3x3
  pos_window_end_angle <- pixel_result$pos_window_end_angle
  
  # Create assignment mapping: direction -> list of (window_coords, image_coords)
  # This replaces the 20 separate if statements
  
  assignments <- list(
    # Direction 1
    list(win_rows = 5:7, win_cols = 1:11, img_rows = (i-1):(i+1), img_cols = (j-5):(j+5)),
    # Direction 2
    list(
      list(win_rows = 7, win_cols = 1:4, img_rows = (i+2), img_cols = (j-5):(j-2)),
      list(win_rows = 6, win_cols = 1:7, img_rows = (i+1), img_cols = (j-5):(j+1)),
      list(win_rows = 5, win_cols = 1:11, img_rows = i, img_cols = (j-5):(j+5)),
      list(win_rows = 4, win_cols = 5:11, img_rows = (i-1), img_cols = (j-1):(j+5)),
      list(win_rows = 3, win_cols = 8:11, img_rows = (i-2), img_cols = (j+2):(j+5))
    ),
    # Direction 3
    list(
      list(win_rows = 3, win_cols = 10:11, img_rows = (i+3), img_cols = (j+4):(j+5)),
      list(win_rows = 4, win_cols = 8:11, img_rows = (i+2), img_cols = (j+2):(j+5)),
      list(win_rows = 5, win_cols = 5:11, img_rows = (i+1), img_cols = (j-1):(j+5)),
      list(win_rows = 6, win_cols = 4:8, img_rows = i, img_cols = (j-2):(j+2)),
      list(win_rows = 7, win_cols = 1:7, img_rows = (i+1), img_cols = (j-5):(j+1)),
      list(win_rows = 8, win_cols = 1:4, img_rows = (i+2), img_cols = (j-5):(j-2)),
      list(win_rows = 9, win_cols = 1:2, img_rows = (i+3), img_cols = (j-5):(j-4))
    )
  )
  
  # For now, use a simple approach: check if direction has multi-part assignments
  dir_specs <- get_window_indices(pos_window_end_angle, i, j)
  
  for (spec in dir_specs) {
    img_rows <- spec$img_rows
    img_cols <- spec$img_cols
    win_rows <- spec$win_rows
    win_cols <- spec$win_cols
    
    final_image[img_rows, img_cols] <<- window_selected_filtered_3x3b[win_rows, win_cols]
  }
  
  invisible(final_image)
}

#' Parallelized Lee Filter for InSAR Phase Refinement
#'
#' This is the parallel version of LInSARRFE. It processes the image
#' by splitting rows across CPU cores for significant speedup.
#'
#' @param imageRaster Raster or matrix of phase values (in radians)
#' @param coherence_map Matrix of coherence values (0-1)
#' @param param Vector [initial_rho, mean_phase, num_looks] from Gierull model
#' @param eth Coherence threshold for edge detection (scalar, typically 0.3-0.5)
#' @param xi Integration limit parameter (default 0.90, range (0,1))
#' @param num_cores Number of CPU cores for parallelization (default: auto-detect)
#' @param dFunc Reference to PDF function (default: dFuncGierullEq7)
#'
#' @return Filtered phase image (matrix, same dimensions as input)
#'
#' @examples
#' \dontrun{
#'   filtered <- LInSARRFE_parallel(phase_data, coherence, param, eth=0.3, xi=0.90)
#' }
#'
LInSARRFE_parallel <- function(imageRaster, coherence_map, param, eth, xi = 0.90, 
                               num_cores = NULL, dFunc = NULL) {
  
  # Load source function (Gierull PDF)
  if (is.null(dFunc)) {
    # Try to load from environment or source file
    if (!exists("dFuncGierullEq7")) {
      source(file.path(dirname(getwd()), "Code", "dFuncGierullEq7.R"))
    }
    dFunc <- dFuncGierullEq7
  }
  
  # Input validation
  if (dim(imageRaster)[1] < 13 || dim(imageRaster)[2] < 13) {
    stop("Please insert an image with dimensions larger than 13 and repeat the process")
  }
  
  # Auto-detect number of cores
  if (is.null(num_cores)) {
    num_cores <- max(1, parallel::detectCores() - 1)
  }
  
  final_image <- imageRaster
  
  # Window angle sequence
  window_angle <- seq(0, 19) * pi / 20
  
  # Create integral cache for unique coherence values
  cat("Creating integral cache...\n")
  cache_info <- create_integral_cache(coherence_map, param, xi, dFunc)
  psi_xi_cache <- cache_info$lookup
  
  # Determine processing range
  s <- 11
  margin <- (s + 1) / 2
  marginm1 <- margin - 1
  
  row_range <- margin:(nrow(imageRaster) - marginm1)
  col_range <- margin:(ncol(imageRaster) - marginm1)
  
  # Split rows into chunks for parallel processing
  n_rows <- length(row_range)
  chunk_size <- max(1, ceiling(n_rows / num_cores))
  
  # Create row indices for each chunk
  row_chunks <- split(row_range, 
                      ceiling(seq_along(row_range) / chunk_size))
  
  cat("Starting parallel processing with", num_cores, "cores...\n")
  cat("Processing", length(row_chunks), "chunks of rows\n")
  
  # Initialize parallel cluster
  cl <- parallel::makeCluster(num_cores, type = "PSOCK")
  
  on.exit(parallel::stopCluster(cl), add = TRUE)
  
  # Export required functions and data to cluster
  parallel::clusterExport(cl, c("get_window_indices", "extract_window_from_specs", 
                                "process_pixel", "imageRaster", "coherence_map", 
                                "param", "psi_xi_cache", "eth", "window_angle", 
                                "dFunc", "col_range", "xi"),
                         envir = environment())
  
  # Process each chunk in parallel
  chunk_results <- parallel::parLapply(cl, row_chunks, function(rows) {
    
    result_chunk <- list()
    
    for (i in rows) {
      for (j in col_range) {
        # Get cached psi_xi for this pixel's coherence
        param[1] <- coherence_map[i, j]
        
        # Look up psi_xi from cache
        psi_xi_key <- as.character(coherence_map[i, j])
        # Find closest cached value if exact match not found
        all_keys <- as.numeric(names(psi_xi_cache))
        nearest_idx <- which.min(abs(all_keys - coherence_map[i, j]))
        psi_xi <- psi_xi_cache[nearest_idx]
        
        if (is.na(psi_xi) || psi_xi <= 0) {
          psi_xi <- pi / 2  # default fallback
        }
        
        # Process the pixel
        tryCatch({
          pixel_result <- process_pixel(i, j, imageRaster, coherence_map, param, 
                                       psi_xi, eth, window_angle, dFunc)
          
          # Store result for write-back
          result_chunk[[paste(i, j, sep = "_")]] <- list(
            i = i, j = j,
            pos_window_end_angle = pixel_result$pos_window_end_angle,
            window_filtered = pixel_result$window_selected_filtered_3x3
          )
        }, error = function(e) {
          # Graceful error handling: skip problematic pixels
          warning(paste("Error processing pixel (", i, ",", j, "):", e$message))
        })
      }
    }
    
    return(result_chunk)
  })
  
  # Flatten results from all chunks
  all_results <- do.call(c, chunk_results)
  
  cat("Writing results back to image...\n")
  
  # Write results back to final_image
  for (key in names(all_results)) {
    res <- all_results[[key]]
    i <- res$i
    j <- res$j
    pos_window <- res$pos_window_end_angle
    win_filtered <- res$window_filtered
    
    # Use get_window_indices to determine write-back locations
    dir_specs <- get_window_indices(pos_window, i, j)
    
    for (spec in dir_specs) {
      final_image[spec$img_rows, spec$img_cols] <- win_filtered[spec$win_rows, spec$win_cols]
    }
  }
  
  cat("Parallel processing complete!\n")
  return(final_image)
}
