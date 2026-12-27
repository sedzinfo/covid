##########################################################################################
# READ TEST DATA
##########################################################################################
#' @title Read test data
#' @description Returns a small table in the layout of the Johns Hopkins files, in place of a download.
#' @param file address of the file, which says whether it holds infections or deaths
#' @param ... other arguments of \code{read.csv()}, not used
#' @return dataframe with two provinces of Australia and one row of Greece
#' @noRd
#' @examples
#' read_test_data(file = "time_series_covid19_deaths_global.csv")
read_test_data <- function(file, ...) {
  result <- data.frame(
    "Province/State" = c("Victoria", "Queensland", ""),
    "Country/Region" = c("Australia", "Australia", "Greece"),
    Lat = c(-37, -27, 39),
    Long = c(145, 153, 22),
    "1/22/20" = c(1, 2, 5),
    "1/23/20" = c(10, 20, 50),
    check.names = FALSE
  )
  if (grepl("deaths", file)) {
    result[["1/22/20"]] <- c(0, 0, 0)
    result[["1/23/20"]] <- c(3, 4, 7)
  }
  return(result)
}
##########################################################################################
# GET TEST SERVER
##########################################################################################
#' @title Get test server
#' @description Returns the server function of an app with the session argument that \code{shiny::testServer()} needs.
#' @param app shiny app
#' @return server function with the arguments input, output and session
#' @noRd
#' @examples
#' if (interactive()) get_test_server(app = covid())
get_test_server <- function(app) {
  server <- app$serverFuncSource()
  result <- function(input, output, session) {
    return(server(input, output))
  }
  return(result)
}
