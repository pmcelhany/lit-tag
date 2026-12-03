# refactor_tags.R
# Script to refactor tag values in the fisheries lit tag database and categories files

# Install required packages if missing
required_pkgs <- c("dplyr", "readr", "stringr", "purrr", "janitor", "openxlsx")
missing_pkgs <- required_pkgs[
  !(required_pkgs %in% installed.packages()[, "Package"])
]
if (length(missing_pkgs)) {
  install.packages(missing_pkgs)
}

library(dplyr)
library(readr)
library(stringr)
library(purrr)
library(janitor)
library(openxlsx)

# Define file paths
dir_path <- "mcdx_x_fisheries_refactor/refactor_2026_12_03"
mapping_file <- file.path(dir_path, "mcdr_fisheries_db_refactor_2026_12_03.csv")
db_file <- file.path(
  dir_path,
  "mcdr-x-fisheries-lit-tag-database_2026_12_03_2133_UTC.csv"
)
excel_file <- file.path(dir_path, "mcdr-x-fisheries-lit-tag-categories.xlsx")

# 1. Load data
mapping <- read_csv(mapping_file, show_col_types = FALSE)
db <- read_csv(db_file, show_col_types = FALSE)

# 2. Refactor Database CSV
cat("Refactoring Database CSV...\n")

# Helper function to replace tags in a semicolon-separated string
replace_tag_in_string <- function(text, old_val, new_val) {
  if (is.na(text)) {
    return(NA_character_)
  }

  # Split by semicolon (handling optional whitespace)
  tags <- str_trim(unlist(str_split(text, ";")))

  # Replace exact matches
  tags[tags == old_val] <- new_val

  # Re-collapse
  paste(tags, collapse = ";")
}

# Iterate through mapping and update database
for (i in seq_len(nrow(mapping))) {
  col_orig <- mapping$tag[i]
  col_snake <- make_clean_names(col_orig)
  old_val <- mapping$old_tag_value[i]
  new_val <- mapping$new_tag_value[i]

  if (col_snake %in% colnames(db)) {
    db[[col_snake]] <- map_chr(
      db[[col_snake]],
      ~ replace_tag_in_string(.x, old_val, new_val)
    )
    cat(sprintf(
      "  Updated DB: %s ('%s' -> '%s')\n",
      col_snake,
      old_val,
      new_val
    ))
  } else {
    warning(sprintf("Column '%s' not found in database.", col_snake))
  }
}

# Write updated database back to file
write_csv(db, db_file)
cat("Saved updated database to:", db_file, "\n\n")


# 3. Refactor Categories Excel File
cat("Refactoring Categories Excel File...\n")
wb <- loadWorkbook(excel_file)
sheets <- names(wb)

for (i in seq_len(nrow(mapping))) {
  col_orig <- mapping$tag[i]
  old_val <- mapping$old_tag_value[i]
  new_val <- mapping$new_tag_value[i]

  # Search for the column across all sheets
  for (sheet in sheets) {
    df_sheet <- read.xlsx(
      wb,
      sheet = sheet,
      check.names = FALSE,
      sep.names = " "
    )

    if (col_orig %in% colnames(df_sheet)) {
      # Replace exact matches
      idx <- which(df_sheet[[col_orig]] == old_val)
      if (length(idx) > 0) {
        df_sheet[[col_orig]][idx] <- new_val

        # Write back to workbook (overwrite the specific sheet's data)
        writeData(wb, sheet = sheet, x = df_sheet, colNames = TRUE)
        cat(sprintf(
          "  Updated Excel [%s]: %s ('%s' -> '%s')\n",
          sheet,
          col_orig,
          old_val,
          new_val
        ))
      }
      break # Move to next mapping row once found
    }
  }
}

# Save updated workbook
saveWorkbook(wb, excel_file, overwrite = TRUE)
cat("Saved updated categories to:", excel_file, "\n")

cat("\nRefactoring complete.\n")
