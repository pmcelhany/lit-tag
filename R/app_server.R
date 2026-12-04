#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @import shinyWidgets
#' @noRd
app_server <- function(input, output, session) {
  # Check for pre-loaded options
  golem_opts <- golem::get_golem_options()
  has_db <- !is.null(golem_opts$database_file)
  has_cat <- !is.null(golem_opts$categories_file)

  app_title <- if (!is.null(golem_opts$app_title)) {
    golem_opts$app_title
  } else {
    "lit-tag"
  }
  is_mcdr <- grepl("mCDRxFisheries", as.character(app_title))

  has_shown_modal <- reactiveVal(FALSE)

  pre_load_active <- FALSE
  if (has_db && has_cat) {
    pre_load_active <- TRUE
  } else if (has_db || has_cat) {
    showNotification(
      "Both database_file and categories_file must be provided for pre-loading. Falling back to standard app.",
      type = "warning",
      duration = 10
    )
  }

  # In Shiny, if you call `showModal()` on the same tick as `renderUI()` for the
  # parent container, the `renderUI` replacement of the DOM destroys the modal.
  # The most robust way to handle an initialization modal is to observe the
  # UI element that is being rendered and only trigger the modal once that
  # element exists. However, if the element updates multiple times (like during module selection),
  # we only want it to pop once.

  observeEvent(
    input$lit_tag_module,
    {
      if (is_mcdr && !isolate(has_shown_modal())) {
        has_shown_modal(TRUE) # Set immediately so other observers don't trigger
        # The UI is already built for module selection, but wait a moment
        # for any subsequent renderUIs to finish
        session$onFlushed(
          function() {
            showModal(
              modalDialog(
                tags$iframe(
                  style = "height: 400px; width: 100%; border: none;",
                  src = "www/mcdr_pop_up.html"
                ),
                size = "m",
                easyClose = FALSE,
                footer = tagList(
                  tags$button(
                    type = "button",
                    class = "btn btn-default btn-secondary",
                    "data-dismiss" = "modal",
                    "data-bs-dismiss" = "modal",
                    "Close"
                  )
                )
              )
            )
          },
          once = TRUE
        )
      }
    },
    ignoreNULL = FALSE,
    once = TRUE
  )

  # For pre-loaded apps, `input$lit_tag_module` doesn't get triggered.
  # We can trigger off the main container instead.
  if (pre_load_active) {
    observeEvent(
      input$viewer_instance,
      {
        if (is_mcdr && !isolate(has_shown_modal())) {
          has_shown_modal(TRUE) # Set immediately so other observers don't trigger
          session$onFlushed(
            function() {
              showModal(
                modalDialog(
                  tags$iframe(
                    style = "height: 400px; width: 100%; border: none;",
                    src = "www/mcdr_pop_up.html"
                  ),
                  size = "m",
                  easyClose = FALSE,
                  footer = tagList(
                    tags$button(
                      type = "button",
                      class = "btn btn-default btn-secondary",
                      "data-dismiss" = "modal",
                      "data-bs-dismiss" = "modal",
                      "Close"
                    )
                  )
                )
              )
            },
            once = TRUE
          )
        }
      },
      ignoreNULL = FALSE,
      once = TRUE
    )
  }

  if (pre_load_active) {
    # Skip selection and load viewer directly
    output$module_ui_container <- renderUI({
      viewer_ui("viewer_instance")
    })
    viewer_server("viewer_instance")
  } else {
    # Standard app logic
    output$module_ui_container <- renderUI({
      page_navbar(
        ## App title --------------------------------
        title = div(
          img(src = "www/lit_tag_logo_1.png", height = "100px"),
          h1("Welcome to lit-tag!"),
          HTML("&nbsp; &nbsp;"),
          style = if (is_mcdr) {
            "color: #0c2544; display: flex; align-items: center;"
          } else {
            "color: brown; display: flex; align-items: center;"
          }
        ),
        nav_panel(
          "",
          tags$head(
            tags$link(
              rel = "stylesheet",
              type = "text/css",
              href = "www/styles.css"
            ),
            if (is_mcdr) {
              tags$link(
                rel = "stylesheet",
                type = "text/css",
                href = "www/mcdr-styles.css"
              )
            }
          ),
          h3("Select the module for this lit-tag session."),
          h3("Use lit-tag-builder to create or modify a lit-tag database."),
          h3(
            "Use lit-tag-viewer to search, create reports, and generate graphics from an existing lit-tag database."
          ),
          h3(
            "You can open a seperate lit-tag window on your browser for simultaneous builder and viewer sessions."
          ),
          shinyWidgets::radioGroupButtons(
            "lit_tag_module",
            label = "",
            choices = c("lit-tag-builder", "lit-tag-viewer"),
            selected = character(0),
            individual = TRUE
          )
        )
      )
    })

    # When the user selects a module (builder or viewer),
    # display the appropriate ui and load server code
    observeEvent(input$lit_tag_module, {
      # get selected module
      selected_module <- input$lit_tag_module

      #load module ui
      output$module_ui_container <- renderUI({
        if (is.null(selected_module)) {} else if (
          selected_module == "lit-tag-builder"
        ) {
          builder_ui("builder_instance")
        } else if (selected_module == "lit-tag-viewer") {
          viewer_ui("viewer_instance")
        }
      })
      #load module server code
      if (selected_module == "lit-tag-builder") {
        builder_server("builder_instance")
      } else if (selected_module == "lit-tag-viewer") {
        viewer_server("viewer_instance")
      }

      #dismiss dialog (no longer needed because dialog is handled on the client side, but we also removed the global one earlier, so this might be clearing our startup modal)
      # removeModal()
    })
  }
}
