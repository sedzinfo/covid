# TODO

## Live app

- **The app on shinyapps.io is a 2021-22 build**, older than the repository: a dead Universal
  Analytics tag (UA-167708355-1, set on shinyapps.io, not in the code) makes every click log
  "ga is not defined", the plot has no title, and the hover dates are yy-mm-dd. Redeploy it
  from the repository.

## App ([R/run_shiny.R](R/run_shiny.R))

- **Deaths are flattened**: confirmed cases and deaths share one y axis, so deaths look like
  zero.
- **Resize script**: lines 36 and 41 call `Shiny.onInputChange()` before Shiny has loaded, a
  TypeError on phones. `Shiny.onInputChange()` is also the old name of
  `Shiny.setInputValue()`.
- **Plot size**: the plot takes the size of the window, but sits in a 400 px `plotlyOutput()`
  box, which it overflows.
- **`Days` column** (line 27): computed but never used.
- **Country picker**: hidden behind an "info" icon button (line 56).
- **`options(scipen = 999)`** (line 18) is never set back. golemworldbank and golemenviro
  restore it in `onStop()`.

## Package

- **DESCRIPTION**:
  - five packages in `Depends`, which belong in `Imports`;
  - lowercase `Title` and `Description`;
  - `LazyData: true` without a `data/` folder;
  - a hand-written `Author` and `Maintainer` next to `Authors@R`;
  - a maintainer address that differs from the other packages.
- No tests and no `NEWS.md`. The version is still 0.0.0.9000.
