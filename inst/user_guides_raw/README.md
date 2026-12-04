# User Guides Maintenance Workflow

The user guides for `lit-tag-builder` and `lit-tag-viewer` are maintained as Quarto (`.qmd`) files in this directory (`inst/user_guides_raw/`).

When you need to update the user guides, follow these steps:

1. Edit the `.qmd` files in this directory (`lit_tag_builder_guide.qmd` and `lit_tag_viewer_guide.qmd`).
2. Render the `.qmd` files. They are configured to output both `.html` and `.pdf` formats.
   - The HTML format is used to display the guide directly within the Shiny app's Help tab.
   - The PDF format is provided as a downloadable file for users.
3. Copy the resulting `.html` and `.pdf` files into the `inst/app/www/` directory.

**Important:** Do not forget to copy both the `.html` and `.pdf` files to `inst/app/www/` after rendering, otherwise the app will not reflect your updates.
