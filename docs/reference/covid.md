# Plot COVID-19 time series

Starts a shiny app that plots the running totals of confirmed COVID-19
infections and deaths of a country.

## Usage

``` r
covid(country_region = "Greece")
```

## Arguments

- country_region:

  country shown when the app starts

## Value

shiny app object

## Examples

``` r
if (interactive()) covid(country_region = "Germany")
if (interactive()) covid(country_region = "Greece")
```
