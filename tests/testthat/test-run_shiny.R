# covid() reads its data from GitHub: the tests replace the download

test_that("covid() returns an app that starts with the chosen country", {
  local_mocked_bindings(read.csv = read_test_data, .package = "utils")
  app <- covid(country_region = "Australia")
  expect_s3_class(app, "shiny.appobj")
  page <- app$httpHandler(list(
    REQUEST_METHOD = "GET", PATH_INFO = "/", QUERY_STRING = "", HTTP_HOST = "localhost"
  ))
  expect_match(page$content, "<option value=\"Australia\" selected>", fixed = TRUE)
})

test_that("covid() leaves the scipen option as it was", {
  withr::local_options(scipen = 3)
  local_mocked_bindings(read.csv = read_test_data, .package = "utils")
  covid()
  expect_equal(getOption("scipen"), 3)
})

test_that("the plot adds up the provinces of a country, day by day", {
  local_mocked_bindings(read.csv = read_test_data, .package = "utils")
  shiny::testServer(get_test_server(app = covid()), {
    session$setInputs(country = "Australia", dimension = c(800, 600))
    chart <- jsonlite::fromJSON(output$plot_country, simplifyVector = FALSE)$x
    expect_equal(chart$layout$title, "Australia")
    expect_equal(vapply(chart$data, function(trace) trace$name, ""), c("Infections", "Deaths"))
    expect_equal(unlist(chart$data[[1]]$x), c("2020-01-22", "2020-01-23"))
    expect_equal(unlist(chart$data[[1]]$y), c(3, 30))
    expect_equal(unlist(chart$data[[2]]$y), c(0, 7))
  })
})

test_that("the plot follows the country that is picked", {
  local_mocked_bindings(read.csv = read_test_data, .package = "utils")
  shiny::testServer(get_test_server(app = covid()), {
    session$setInputs(country = "Australia", dimension = c(800, 600))
    session$setInputs(country = "Greece")
    chart <- jsonlite::fromJSON(output$plot_country, simplifyVector = FALSE)$x
    expect_equal(chart$layout$title, "Greece")
    expect_equal(unlist(chart$data[[1]]$y), c(5, 50))
  })
})
