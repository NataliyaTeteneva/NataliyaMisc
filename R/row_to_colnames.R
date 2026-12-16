#' Colnames are shifted? Not a problem at all!
#'
#' Defines the first row of the tibble as colnames
#'
#' @param tbl a tibble to create colnames
#'
#' @return tibble
#'
#' @import dplyr
#'
#' @export
#'

row_to_colnames <- function(tbl){
  nms <- as.character(tbl[1, ])
  colnames(tbl) <- nms
  tbl <- tbl[-1, ]
}
