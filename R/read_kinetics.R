#' Reading a growth curve
#'
#' Read the TECAN plate reader growth curve output file (plate as MATRIX).
#' Can read parts of the plate, works with the plates other than 96.
#' Supports multiple measurements
#'
#' TODO: something with the warnings
#'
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
read_kinetics <- function(f, lbls = c("OD", "GFP"), ...){
  plate <- as_tibble(read.xlsx(f, colNames = F, skipEmptyRows = T, ...))
  to_select <- grep("^[A-H]\\d+|^Cycle|^Time|^Temp", plate$X1)[-1]
  plate <- slice(plate, to_select)
  if (length(lbls)>1){
    to_select <- split(to_select,
                       cut(seq_along(to_select), length(lbls), labels = FALSE))
    measured <- map2(lbls, to_select, ~rep(.x, length(.y))) %>% unlist()
  }else{
    measured <- rep(lbls, length(to_select))
  }
  plate <- plate %>%
    mutate(Measurement = measured) %>%
    group_by(Measurement) %>%
    nest()

  plate <- plate %>%
    mutate(data = map(data, ~t(.) %>%
                        as_tibble(.name_repair = "minimal") %>%
                        row_to_colnames() %>%
                        mutate_all(as.numeric) %>%
                        drop_na()))
  plate <- plate %>%
    mutate(data = map(data, ~pivot_longer(., matches("[A-H]\\d+"),
                                                names_to = "Wells", values_to = "vals") %>%
                        setNames(., c("Cycle", "Time", "Temperature", "Wells", "vals")) %>%
                        extract(., col = "Wells", into = c("row", "col"), "([A-H])(\\d+)") %>%
                        mutate(., col = sprintf("%02d", as.numeric(col))) %>%
                        unite("Wells", row, col, sep = ""))) %>%
    unnest(data)

  plate <- plate %>%
    group_by(Cycle) %>%
    nest() %>%
    mutate(data = map(data, ~mutate(., Time = mean(Time),
                                          Temperature = mean(Temperature)))) %>%
    unnest(data)

  plate <- pivot_wider(plate, names_from = "Measurement", values_from = "vals")
  plate
}
