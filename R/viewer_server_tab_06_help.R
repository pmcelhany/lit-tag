# R/viewer_server_tab_06_help.R

viewer_server_tab_06_help <- function() {
  output$download_viewer_guide_pdf <- downloadHandler(
    filename = function() {
      "lit_tag_viewer_guide.pdf"
    },
    content = function(file) {
      file.copy(app_sys("app/www/lit_tag_viewer_guide.pdf"), file)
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

  output$download_ris <- downloadHandler(
    filename = function() {
      paste("fisheries_mcdr_Zotero_2025_10_29", "ris", sep = ".")
    },
    content = function(file) {
      file.copy("fisheries_mcdr_Zotero_2025_10_29.ris", file)
    }
  )

  ## Download mcdr example button ------------------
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
