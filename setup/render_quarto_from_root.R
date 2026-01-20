#!/usr/bin/env Rscript
# render_quarto_from_root.R
# Wrapper script to render Quarto documents from project root
# Usage: Rscript render_quarto_from_root.R briefs/03_predictive_modeling.qmd
# Or: Rscript render_quarto_from_root.R briefs/ (to render all)

library(here)

render_from_root <- function(qmd_file) {
  # Get absolute paths
  project_root <- here::here()
  qmd_path <- here(qmd_file)
  
  if (!file.exists(qmd_path)) {
    stop("Error: File not found: ", qmd_path)
  }
  
  # Get filename
  qmd_filename <- basename(qmd_path)
  temp_root_path <- file.path(project_root, qmd_filename)
  
  # Copy to root
  cat("📋 Copying", qmd_file, "to project root...\n")
  file.copy(qmd_path, temp_root_path, overwrite = TRUE)
  
  # Change to project root for rendering
  original_wd <- getwd()
  on.exit({
    setwd(original_wd)
    # Clean up: remove temporary file from root
    if (file.exists(temp_root_path)) {
      cat("🧹 Cleaning up temporary file...\n")
      file.remove(temp_root_path)
    }
  })
  
  setwd(project_root)
  
  # Render from root using quarto CLI
  cat("📝 Rendering", qmd_filename, "from project root...\n")
  result <- system2("quarto", args = c("render", qmd_filename), stdout = TRUE, stderr = TRUE)
  
  if (attr(result, "status") != 0 && !is.null(attr(result, "status"))) {
    cat("❌ Error during rendering:\n")
    cat(paste(result, collapse = "\n"), "\n")
    stop("Rendering failed")
  } else {
    cat(paste(result, collapse = "\n"), "\n")
    
    # Move output files to correct location (output/reports/)
    output_dir <- file.path(project_root, "output", "reports")
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Move HTML file
    html_output <- file.path(project_root, paste0(tools::file_path_sans_ext(qmd_filename), ".html"))
    if (file.exists(html_output)) {
      dest_html <- file.path(output_dir, basename(html_output))
      cat("📦 Moving output to", dest_html, "...\n")
      file.rename(html_output, dest_html)
    }
    
    # Clean up any intermediate files (like .knit.md)
    knit_file <- file.path(project_root, paste0(tools::file_path_sans_ext(qmd_filename), ".knit.md"))
    if (file.exists(knit_file)) {
      file.remove(knit_file)
    }
    
    cat("✅ Success! Output is in output/reports/\n")
  }
}

# Main execution
if (!interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) == 0) {
    cat("Usage: Rscript render_quarto_from_root.R <path/to/file.qmd>\n")
    cat("Example: Rscript render_quarto_from_root.R briefs/03_predictive_modeling.qmd\n")
    quit(status = 1)
  }
  
  for (arg in args) {
    render_from_root(arg)
  }
} else {
  # Interactive mode - can call function directly
  cat("Interactive mode. Call render_from_root('briefs/03_predictive_modeling.qmd') to use.\n")
}

