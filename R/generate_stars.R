#' Generate stars for p-values
#'
#' @param pVal p-value
#'
#' @return string of stars
#' @export
#'
#' @import dplyr
generate_stars <- function(pVal){
  case_when(pVal<0.001 ~ '***',
            pVal<0.01 ~ '**',
            pVal<0.05 ~ '*',
            .default = 'ns')
}
