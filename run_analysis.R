# ==============================================================================
# EMBRACE 器官毒性数据分析 - 主运行脚本 (v0.0.2)
# ==============================================================================
# v0.0.2 changes:
# 1. Runs author-evidence import, digitization appendix setup and SOP table generation
# 2. Does not auto-run legacy cleanup/visualization scripts
# ==============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("EMBRACE 器官毒性数据分析 - SOP pipeline v0.0.2", "\n")
cat(strrep("=", 80), "\n")
cat("Start:", as.character(Sys.time()), "\n\n")

start_time <- Sys.time()

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

cat("[1/4] Importing author-reported evidence...\n")
source("scripts/01_data_import.R")
imported_data <- main_import_all()
save_imported_data(imported_data)
cat("Completed data import\n\n")

cat("[2/4] Building digitization appendix templates...\n")
source("scripts/05_digitization_appendix.R")
digitization_file <- main_build_digitization_appendix()
cat("Completed digitization appendix setup\n\n")

cat("[3/4] Generating SOP tables...\n")
source("scripts/03_clinical_tables.R")
results <- main_generate_clinical_tables()
cat("Completed SOP table generation\n\n")

cat("[4/4] Loading utility helpers...\n")
source("scripts/99_utils.R")
cat("Utility helpers loaded\n\n")

end_time <- Sys.time()
cat(strrep("-", 60), "\n")
cat("Duration:", round(as.numeric(difftime(end_time, start_time, units = "secs")), 2), "seconds\n")
cat(strrep("-", 60), "\n")

if (!is.null(results$excel_file) && file.exists(results$excel_file)) {
  info <- file.info(results$excel_file)
  cat(sprintf("[Excel] %s (%.1f KB)\n", results$excel_file, info$size / 1024))
}

if (!is.null(results$word_file) && file.exists(results$word_file)) {
  info <- file.info(results$word_file)
  cat(sprintf("[Word]  %s (%.1f KB)\n", results$word_file, info$size / 1024))
}

if (!is.null(results$markdown_file) && file.exists(results$markdown_file)) {
  info <- file.info(results$markdown_file)
  cat(sprintf("[Markdown] %s (%.1f KB)\n", results$markdown_file, info$size / 1024))
}

if (!is.null(results$simplified_word_file) && file.exists(results$simplified_word_file)) {
  info <- file.info(results$simplified_word_file)
  cat(sprintf("[Word-Simple] %s (%.1f KB)\n", results$simplified_word_file, info$size / 1024))
}

if (!is.null(results$simplified_markdown_file) && file.exists(results$simplified_markdown_file)) {
  info <- file.info(results$simplified_markdown_file)
  cat(sprintf("[Markdown-Simple] %s (%.1f KB)\n", results$simplified_markdown_file, info$size / 1024))
}

if (!is.null(digitization_file) && file.exists(digitization_file)) {
  info <- file.info(digitization_file)
  cat(sprintf("[Appendix] %s (%.1f KB)\n", digitization_file, info$size / 1024))
}

cat("\nCore rules for v0.0.2:\n")
cat("- SOP main table uses author-reported values only\n")
cat("- KM, prevalence, author model and scenario prediction are separated\n")
cat("- Digitization tasks are queued separately in the appendix\n")
cat("- Legacy visualization outputs are archived and not refreshed\n\n")
