# R/builder_server_tab_06_help.R

#' @noRd
builder_server_tab_06_help <- function() {
  output$download_builder_guide_pdf <- downloadHandler(
    filename = function() {
      "lit_tag_builder_guide.pdf"
    },
    content = function(file) {
      file.copy(app_sys("app/www/lit_tag_builder_guide.pdf"), file)
    },
    contentType = "application/pdf"
  )

  output$download_mcdr_metadata_pdf <- downloadHandler(
    filename = function() {
      "mCDRxFisheries_Literature_Database_Metadata.pdf"
    },
    content = function(file) {
      file.copy(
        app_sys("app/www/mCDRxFisheries Literature Database Metadata.pdf"),
        file
      )
    },
    contentType = "application/pdf"
  )

  output$unicorn_example <- downloadHandler(
    filename = function() {
      "unicorn_example.zip"
    },
    content = function(file) {
      file.copy("data/unicorn_example.zip", file)
    },
    contentType = "application/zip"
  )

  output$mcdr_example <- downloadHandler(
    filename = function() {
      "mcdr_example.zip"
    },
    content = function(file) {
      file.copy("data/mcdr_example.zip", file)
    },
    contentType = "application/zip"
  )
}
