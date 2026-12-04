library(shiny)
library(bslib)
is_mcdr <- TRUE
ui <- page_navbar(
  title = "Test",
  nav_panel(
    if (is_mcdr) "Resources" else "Help",
    navset_pill(
      nav_panel("A", "Panel A"),
      if (is_mcdr) nav_panel("B", "Panel B"),
      if (!is_mcdr) nav_panel("C", "Panel C")
    )
  )
)
print(ui)
