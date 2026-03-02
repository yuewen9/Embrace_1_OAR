# ==============================================================================
# EMBRACE 器官毒性数据分析 - Digitization Appendix Builder (v0.0.2)
# ==============================================================================
# 用途:
# 1. 为后续 KM 曲线数字化建立统一模板
# 2. 明确哪些缺口可以通过数字化补齐，哪些不能
# 3. 生成附录工作簿，避免把二次提取结果混入 SOP 主表
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(openxlsx)
  library(here)
  library(fs)
})

create_digitization_queue <- function() {
  tibble(
    organ = c("Rectum", "Rectum", "Rectum", "Vagina", "Bladder", "GI"),
    endpoint = c(
      "Bleeding",
      "Proctitis",
      "Overall rectal morbidity",
      "Stenosis",
      "Cystitis or bleeding grouped curve check",
      "Dose-stratified bleeding"
    ),
    preferred_statistic = c(
      "KM annual risk",
      "KM annual risk",
      "KM annual risk",
      "Actuarial annual trend if curve exists",
      "Grouped curve verification only",
      "5-year grouped KM statement verification"
    ),
    target_years = c("2,3,4,5", "2,3,4,5", "2,3,4,5", "2,3,4,5", "4", "5"),
    source_figure_or_table = c(
      "Published curve figure",
      "Published curve figure",
      "Published curve figure",
      "Published curve figure",
      "Published grouped figure",
      "Published grouped statement/figure"
    ),
    status = c("pending", "pending", "pending", "pending", "pending", "pending"),
    rationale = c(
      "Authors give 3-year KM and 5-year prevalence, but not annual KM table.",
      "Authors give 3-year KM only.",
      "Model anchors exist, but annual observed KM table is absent.",
      "Authors give 2-year actuarial estimate and model anchors, not annual table.",
      "Sparse-event endpoints require careful interpretation.",
      "Main SOP uses author text; digitization would be appendix-only."
    ),
    method_note = c(
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Digitized values must remain appendix-only.",
      "Do not upgrade crude incidence into KM without source support.",
      "Preserve original wording if source says <5% rather than exact value."
    )
  )
}

create_digitization_capture_template <- function() {
  tibble(
    organ = character(),
    endpoint = character(),
    grade = character(),
    statistic_type = character(),
    year = numeric(),
    extracted_risk_percent = numeric(),
    extraction_method = character(),
    figure_reference = character(),
    extractor = character(),
    extraction_date = character(),
    qa_status = character(),
    qa_note = character()
  )
}

create_digitization_rules <- function() {
  tibble(
    rule = c(
      "Digitized data must never overwrite author-reported fields.",
      "Digitized values are appendix-only until manually reviewed.",
      "If the paper gives a qualitative threshold such as <5%, preserve that wording.",
      "Always store figure ID, axis calibration method and extractor name.",
      "Do not convert crude incidence into KM or actuarial estimates."
    )
  )
}

create_digitization_appendix_excel <- function(output_dir = here::here("output", "tables"), data_dir = here::here("data", "processed")) {
  fs::dir_create(output_dir, recurse = TRUE)
  fs::dir_create(data_dir, recurse = TRUE)

  queue <- create_digitization_queue()
  capture <- create_digitization_capture_template()
  rules <- create_digitization_rules()

  write_csv(queue, file.path(data_dir, "digitization_queue.csv"))
  write_csv(capture, file.path(data_dir, "digitization_capture_template.csv"))

  wb <- createWorkbook()
  header_style <- createStyle(fontSize = 11, fontColour = "#FFFFFF", fgFill = "#7A3E00", textDecoration = "Bold", border = "TopBottomLeftRight")

  sheets <- list(
    "数字化任务清单" = queue,
    "数字化录入模板" = capture,
    "数字化规则" = rules
  )

  for (sheet_name in names(sheets)) {
    addWorksheet(wb, sheet_name)
    writeData(wb, sheet_name, sheets[[sheet_name]], headerStyle = header_style)
    setColWidths(wb, sheet_name, cols = 1:ncol(sheets[[sheet_name]]), widths = "auto")
    freezePane(wb, sheet_name, firstActiveRow = 2)
  }

  out <- file.path(output_dir, "EMBRACE_Digitization_Appendix.xlsx")
  saveWorkbook(wb, out, overwrite = TRUE)
  out
}

main_build_digitization_appendix <- function() {
  create_digitization_appendix_excel()
}

if (!interactive()) {
  main_build_digitization_appendix()
}
