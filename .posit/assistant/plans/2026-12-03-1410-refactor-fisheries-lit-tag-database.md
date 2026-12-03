# Refactor Plan: Fisheries Lit Tag Database

## Objective
Write an R script in the `mcdx_x_fisheries_refactor/refactor_2026_12_03` folder to update tag values in both a database CSV and a categories Excel file, using a mapping CSV.

## Verification Performed
1. **Mapping Tag Names:** 
   - Converted mapping tag names to snake_case and verified that they **all exist** as column names in the database file `mcdr-x-fisheries-lit-tag-database_2026_12_03_2133_UTC.csv`.
   - Verified that the mapping tag names **all exist** as column names across the sheets of `mcdr-x-fisheries-lit-tag-categories.xlsx`.
2. **Old Tag Values:** 
   - Scanned the database file to ensure the target `old_tag_value` names from the mapping file **all exist** in the corresponding columns.
   - Scanned the Excel file to ensure the target `old_tag_value` names from the mapping file **all exist** in the corresponding columns.

*Result:* All verifications passed successfully. The columns match perfectly, and all old values exist in the target files.

## Files Involved
1. **Mapping File:** `mcdr_fisheries_db_refactor_2026_12_03.csv`
2. **Database:** `mcdr-x-fisheries-lit-tag-database_2026_12_03_2133_UTC.csv`
3. **Categories:** `mcdr-x-fisheries-lit-tag-categories.xlsx`

## Approach

### 1. Setup & Dependencies
The script will ensure necessary packages are installed and loaded:
- `dplyr`, `readr`, `stringr`, `purrr` for data manipulation.
- `janitor` for converting tag names to snake_case column names.
- `openxlsx` for modifying the Excel file in place without destroying its formatting or multiple sheets.

### 2. Refactoring the Database CSV
- Read the mapping CSV and the database CSV.
- Iterate through each row of the mapping file.
- Convert the `tag` column from the mapping file into snake_case to match the database column names (e.g., `Paper topic` becomes `paper_topic`).
- Update the tag values in the database. Since a single cell in the database can contain multiple tags separated by semicolons (e.g., `"Community impacts;Species sensitivity"`), the script will use a helper function to:
  1. Split the string by `;`
  2. Exactly match and replace the `old_tag_value` with the `new_tag_value`
  3. Re-collapse the string with `;`
- Write the modified dataframe back to the database CSV file.

### 3. Refactoring the Categories Excel File
- Load the Excel workbook using `openxlsx::loadWorkbook()`.
- Iterate through each row of the mapping file.
- Iterate through each sheet in the workbook to find the column name that exactly matches the mapping `tag` name (e.g., `Paper topic`).
- Once found, replace the exact `old_tag_value` with the `new_tag_value` in that specific column.
- Write the updated workbook back to the original `.xlsx` file using `openxlsx::saveWorkbook(overwrite = TRUE)`.

## Output
An R script named `refactor_tags.R` (or similar) will be created in the `mcdx_x_fisheries_refactor/refactor_2026_12_03` directory. When run, it will perform all the replacements across the CSV and Excel files.