# TODO

## Live app

- **The app on shinyapps.io is a 2021-22 build**, older than the repository: a dead Universal
  Analytics tag (UA-167708355-1, set on shinyapps.io, not in the code) makes every click log
  "ga is not defined", the plot has no title, and the hover dates are yy-mm-dd. Redeploy it
  from the repository.

## App ([R/run_shiny.R](R/run_shiny.R))

- **Legend over the title**: in a low window, such as a phone held sideways (844 x 390), the
  legend (`y = 1.2`, line 71) covers the name of the country.
- **Country list on phones**: its menu is 500 px wide (line 43), so on a 390 px screen the
  right side is cut off.
