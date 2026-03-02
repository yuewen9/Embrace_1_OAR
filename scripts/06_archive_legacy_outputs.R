# ==============================================================================
# EMBRACE 器官毒性数据分析 - Archive Legacy Outputs (v0.0.2)
# ==============================================================================
# 用途:
# 1. 将 v0.0.1 风格的旧版表格和图形归档到 output/legacy/
# 2. 保持 output/tables 只放当前正式产物
# ==============================================================================

suppressPackageStartupMessages({
  library(fs)
  library(tibble)
  library(readr)
  library(here)
})

archive_legacy_outputs <- function() {
  root <- here::here()
  tables_dir <- file.path(root, "output", "tables")
  figures_dir <- file.path(root, "output", "figures")
  legacy_tables_dir <- file.path(root, "output", "legacy", "tables")
  legacy_figures_dir <- file.path(root, "output", "legacy", "figures")

  fs::dir_create(legacy_tables_dir, recurse = TRUE)
  fs::dir_create(legacy_figures_dir, recurse = TRUE)

  keep_tables <- c(
    "EMBRACE_Clinical_Standard_Guideline.docx",
    "EMBRACE_Clinical_Standard_Tables.xlsx",
    "EMBRACE_Digitization_Appendix.xlsx"
  )

  table_files <- dir_ls(tables_dir, type = "file")
  figure_files <- dir_ls(figures_dir, type = "file")

  legacy_table_files <- table_files[!basename(table_files) %in% keep_tables]

  moved <- tibble(
    source = character(),
    target = character(),
    category = character()
  )

  if (length(legacy_table_files) > 0) {
    for (file in legacy_table_files) {
      target <- file.path(legacy_tables_dir, basename(file))
      file_move(file, target)
      moved <- add_row(moved, source = file, target = target, category = "legacy_table")
    }
  }

  if (length(figure_files) > 0) {
    for (file in figure_files) {
      target <- file.path(legacy_figures_dir, basename(file))
      file_move(file, target)
      moved <- add_row(moved, source = file, target = target, category = "legacy_figure")
    }
  }

  if (nrow(moved) > 0) {
    write_csv(moved, file.path(root, "output", "legacy", "archive_manifest.csv"))
  }

  moved
}

if (!interactive()) {
  archive_legacy_outputs()
}
