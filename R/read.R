#' Reading a single measurement plate
#'
#' Read the TECAN plate reader single measurement output file (plate as MATRIX).
#' Can read parts of the plate, works with the plates other than 96.
#'
#' @param f filepath as string
#'
#' @param lbls measured parameters (optical density, fluorescence, etc.)
#'
#' @param ... optional arguments to read.xlsx
#' (such as sheet name, read openxlsx::read.xlsx documentation for more)
#'
#' @return tibble
#'
#' @import dplyr
#' @import tidyr
#' @importFrom purrr map map2
#' @importFrom openxlsx read.xlsx
#' @importFrom magrittr %>%
#'
#' @export

#'
#'
read.plate.xlsx <- function(f, lbls = c("OD", "GFP"), ...){
  plate <- as_tibble(read.xlsx(f, colNames = F, skipEmptyRows = T, ...))
  act <- which(plate$X1 %in% LETTERS)
  if (length(lbls)>1){
    act <- split(act,
                 cut(seq_along(act), length(lbls), labels = FALSE))
    act <- map(act, ~append(., .[[1]]-1) %>% sort())
    measured <- map2(lbls, act, ~rep(.x, length(.y))) %>% unlist()
  }else{
    act <- append(act, act[[1]]-1) %>% sort()
    measured <- rep(lbls, length(act))
  }


  plate <- slice(plate, unlist(act)) %>%
    select_if(~!all(is.na(.))) %>%
    mutate(Measurement = measured) %>%
    group_by(Measurement) %>%
    nest()

  plate %>%
    mutate(data = map(data, row_to_colnames)) %>%
    mutate(data = map(data, ~mutate_at(., -1, as.numeric) %>%
                        pivot_longer(., cols = -1, names_to = "cols", values_to = "vals") %>%
                        mutate(cols = sprintf("%02d", as.numeric(cols))) %>%
                        unite("Wells", 1, cols, sep = ""))) %>%
    unnest(data) %>%
    pivot_wider(names_from = "Measurement", values_from = "vals")
}
