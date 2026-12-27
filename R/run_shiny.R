##########################################################################################
# PLOT COVID-19 TIME SERIES
##########################################################################################
#' @title Plot COVID-19 time series
#' @description Starts a shiny app that plots the running totals of confirmed COVID-19 infections and deaths of a country.
#' @param country_region country shown when the app starts
#' @return shiny app object
#' @import shiny
#' @importFrom utils read.csv
#' @importFrom shinyWidgets dropdownButton tooltipOptions
#' @importFrom reshape2 melt
#' @importFrom plotly plotlyOutput renderPlotly plot_ly layout add_trace %>%
#' @importFrom plyr ddply
#' @keywords covid
#' @export
#' @examples
#' if (interactive()) covid(country_region = "Germany")
#' if (interactive()) covid(country_region = "Greece")
covid <- function(country_region = "Greece") {
  confirmed <- utils::read.csv("https://raw.githubusercontent.com/CSSEGISandData/COVID-19/master/csse_covid_19_data/csse_covid_19_time_series/time_series_covid19_confirmed_global.csv", stringsAsFactors = FALSE, check.names = FALSE)
  deaths <- utils::read.csv("https://raw.githubusercontent.com/CSSEGISandData/COVID-19/master/csse_covid_19_data/csse_covid_19_time_series/time_series_covid19_deaths_global.csv", stringsAsFactors = FALSE, check.names = FALSE)

  covid_c <- reshape2::melt(confirmed, id.vars = c("Province/State", "Country/Region", "Lat", "Long"), variable.name = "Date", value.name = "Confirmed")
  covid_d <- reshape2::melt(deaths, id.vars = c("Province/State", "Country/Region", "Lat", "Long"), variable.name = "Date", value.name = "Deaths")
  covid_all <- merge(covid_c, covid_d, all = TRUE, by = c("Province/State", "Country/Region", "Date", "Lat", "Long"))
  # the dates come as column names such as 1/22/20: as dates, plotly draws a date axis
  covid_all$Date <- as.Date(as.character(covid_all$Date), format = "%m/%d/%y")
  covid_all <- transform(covid_all, Days = as.numeric(strftime(covid_all$Date, "%j")))
  names(covid_all) <- make.names(names(covid_all))

  ui <- tagList(
    tags$head(tags$script('
                        var dimension=[0,0];
                        $(document).on("shiny:connected",function(e) {
                        dimension[0]=window.innerWidth;
                        dimension[1]=window.innerHeight;
                        Shiny.onInputChange("dimension",dimension);
                        });
                        $(window).resize(function(e) {
                        dimension[0]=window.innerWidth;
                        dimension[1]=window.innerHeight;
                        Shiny.onInputChange("dimension",dimension);
                        });
                        ')),
    fluidPage(
      shinyWidgets::dropdownButton(
        selectInput(
          inputId = "country",
          label = "Country",
          choices = sort(unique(covid_all$Country.Region)),
          selected = c(country_region),
          selectize = FALSE,
          size = 20,
          width = "100%"
        ),
        circle = FALSE, status = "info",
        icon = icon("info"),
        width = "500px",
        inline = TRUE,
        tooltip = shinyWidgets::tooltipOptions(title = "Click!")
      ),
      plotly::plotlyOutput("plot_country", width = "100%")
    )
  )

  server <- function(input, output) {
    output$plot_country <- plotly::renderPlotly({
      temp_country <- plyr::ddply(covid_all[covid_all$Country.Region %in% input$country, ], c("Date", "Country.Region"), plyr::numcolwise(sum, na.rm = TRUE))
      plotly::plot_ly(temp_country,
        x = ~Date,
        y = ~Confirmed,
        text = ~ paste0(
          "\nConfirmed infections=", temp_country$Confirmed,
          "\nDeaths=", temp_country$Deaths,
          "\nCountry=", input$country,
          "\nDate=", temp_country$Date
        ),
        name = "Infections",
        mode = "markers",
        type = "scatter",
        width = (as.numeric(input$dimension[1]) - 30),
        height = (as.numeric(input$dimension[2]) - 50)
      ) %>%
        plotly::add_trace(y = ~ temp_country$Deaths, name = "Deaths", mode = "markers") %>%
        plotly::layout(
          title = unique(input$country),
          margin = list(l = 50, r = 50, b = 50, t = 50, pad = 0),
          legend = list(orientation = "h", xanchor = "center", x = .5, y = 1.2),
          xaxis = list(title = "Date")
        )
    })
  }

  # numbers are written in full, not as 1e+05, while the app runs
  on_start <- function() {
    old_options <- options(scipen = 999)
    onStop(function() options(old_options))
  }

  result <- shinyApp(ui = ui, server = server, onStart = on_start)
  return(result)
}
