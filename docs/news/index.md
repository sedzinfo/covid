# Changelog

## covid 0.1.0

- First version:
  [`covid()`](https://sedzinfo.github.io/covid/reference/covid.md)
  starts a ‘shiny’ app that plots the running totals of confirmed
  COVID-19 infections and deaths of a country, from January 2020 to
  March 2023.
- Loading covid no longer attaches plotly, plyr, reshape2, shiny and
  shinyWidgets: they are installed with it, but a script that uses their
  functions has to load them itself.
