#' Like paste0, bit paste_
#'
#' @param x string
#' @param y string
#' @param ... additional argumants for paste
#'
#' @return string
#' @export
#'

paste_ <- function(x, y, ...){
  paste(x, y, sep = "_", ...)
}
