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
  library(purrr)
  library(openxlsx)
  library(here)
  library(fs)
})

create_digitization_queue <- function() {
  tibble(
    task_id = c("R-01", "R-02", "R-03", "R-04", "R-05", "V-01", "B-01", "G-01"),
    organ = c("Rectum", "Rectum", "Rectum", "Rectum", "Rectum", "Vagina", "Bladder", "GI"),
    endpoint = c(
      "Bleeding",
      "Proctitis",
      "Overall rectal morbidity",
      "Fistula",
      "Stenosis (whole cohort)",
      "Stenosis",
      "Cystitis or bleeding grouped curve check",
      "Dose-stratified bleeding"
    ),
    preferred_statistic = c(
      "KM annual risk",
      "KM annual risk",
      "KM annual risk",
      "KM annual risk",
      "Whole-cohort actuarial trend only",
      "Actuarial annual trend if curve exists",
      "Grouped curve verification only",
      "5-year grouped KM statement verification"
    ),
    target_years = c("2,3,4,5", "2,3,4,5", "2,3,4,5", "2,3,4,5", "2,3,4,5", "2,3,4,5", "4", "5"),
    source_figure_or_table = c(
      "Mazeron 2016 Fig. 4D",
      "Mazeron 2016 Fig. 4C",
      "Mazeron 2016 Fig. 4A",
      "Mazeron 2016 Fig. 4B",
      "Mazeron 2016 Fig. 2C",
      "Kirchheiner 2016 published curve figure",
      "Spampinato 2021 published grouped figure",
      "Spampinato 2022 published grouped statement/figure"
    ),
    source_priority = c("high", "high", "high", "medium", "medium", "medium", "low", "low"),
    status = c("captured_round1", "captured_round1", "captured_round1", "captured_round1", "reframed_pending", "pending", "pending", "pending"),
    rationale = c(
      "Authors give 3-year KM and 5-year prevalence, but not annual KM table.",
      "Authors give 3-year KM only.",
      "Model anchors exist, but annual observed KM table is absent.",
      "Fistula is clinically critical and accumulates over time, but annual KM table is absent.",
      "Paper provides whole-cohort actuarial stenosis curve in Fig. 2C, not dose-grouped Fig. 4-style subgroups.",
      "Authors give 2-year actuarial estimate and model anchors, not annual table.",
      "Sparse-event endpoints require careful interpretation.",
      "Main SOP uses author text; digitization would be appendix-only."
    ),
    method_note = c(
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Use WebPlotDigitizer or equivalent and record axis calibration.",
      "Use WebPlotDigitizer or equivalent and keep wide uncertainty note.",
      "Do not create dose subgroups; keep as whole-cohort appendix-only actuarial trend.",
      "Digitized values must remain appendix-only.",
      "Do not upgrade crude incidence into KM without source support.",
      "Preserve original wording if source says <5% rather than exact value."
    ),
    figure_reference = c(
      "Mazeron 2016 Fig. 4D",
      "Mazeron 2016 Fig. 4C",
      "Mazeron 2016 Fig. 4A",
      "Mazeron 2016 Fig. 4B",
      "Mazeron 2016 Fig. 2C",
      "Kirchheiner 2016 stenosis figure",
      "Spampinato 2021 grouped bladder figure",
      "Spampinato 2022 grouped GI statement/figure"
    ),
    qa_focus = c(
      "Check y-axis is cumulative risk, not prevalence.",
      "Check if endpoint curve shares axis with bleeding curve.",
      "Differentiate observed KM from model anchors.",
      "Confirm event count is sufficient for stable extraction.",
      "Keep as whole-cohort curve and separate Grade 1-4 from Grade 2-4.",
      "Do not relabel as KM if source is actuarial trend only.",
      "Keep as grouped verification only.",
      "Retain wording if source reports threshold statement."
    )
  )
}

create_digitization_capture_template <- function() {
  tibble(
    task_id = character(),
    organ = character(),
    endpoint = character(),
    dose_group = character(),
    grade = character(),
    statistic_type = character(),
    year = numeric(),
    extracted_risk_percent = numeric(),
    extraction_method = character(),
    figure_reference = character(),
    source_page = character(),
    x_axis_definition = character(),
    y_axis_definition = character(),
    calibration_note = character(),
    extractor = character(),
    extraction_date = character(),
    qa_status = character(),
    qa_note = character()
  )
}

create_round1_captured_results <- function() {
  build_rows <- function(task_id, endpoint, values) {
    dose_groups <- c("<55 Gy", "55-60 Gy", "60-65 Gy", "65-70 Gy", "70-75 Gy", ">=75 Gy")
    years <- c(2, 3, 4, 5)
    expand_grid <- expand.grid(
      dose_group = dose_groups,
      year = years,
      stringsAsFactors = FALSE
    ) %>%
      as_tibble() %>%
      mutate(
        extracted_risk_percent = purrr::map2_dbl(dose_group, year, ~ values[[.x]][as.character(.y)])
      )

    expand_grid %>%
      transmute(
        task_id = task_id,
        organ = "Rectum",
        endpoint = endpoint,
        dose_group = dose_group,
        grade = "G2-4",
        statistic_type = "digitized KM annual risk",
        year = year,
        extracted_risk_percent = extracted_risk_percent,
        extraction_method = "Manual digitization from published curve; 3-year values cross-checked to author table",
        figure_reference = "Mazeron 2016 Fig. 4",
        source_page = "PDF page 5",
        x_axis_definition = "Follow-up months",
        y_axis_definition = "Probability of grade 2-4 event",
        calibration_note = "Approximate extraction from plotted KM curve; 3-year anchor aligned to published Prob at 3 y table",
        extractor = "Codex",
        extraction_date = as.character(Sys.Date()),
        qa_status = if_else(year == 3, "table_anchor_confirmed", "preliminary_digitized"),
        qa_note = if_else(year == 3, "Matches author-reported 3-year subgroup table under Fig. 4", "Approximate curve reading; confirm with dedicated digitizer before clinical reuse")
      )
  }

  build_whole_cohort_rows <- function(task_id, endpoint, grade, values, source_page = "PDF page 4") {
    tibble(
      task_id = task_id,
      organ = "Rectum",
      endpoint = endpoint,
      dose_group = "Whole cohort",
      grade = grade,
      statistic_type = "digitized whole-cohort actuarial trend",
      year = c(2, 3, 4, 5),
      extracted_risk_percent = values,
      extraction_method = "Manual digitization from published whole-cohort curve; 3-year values cross-checked to author text/table",
      figure_reference = "Mazeron 2016 Fig. 2C",
      source_page = source_page,
      x_axis_definition = "Follow-up months",
      y_axis_definition = "Cumulative actuarial incidence",
      calibration_note = "Approximate extraction from whole-cohort curve; keep appendix-only and do not convert into dose-grouped result",
      extractor = "Codex",
      extraction_date = as.character(Sys.Date()),
      qa_status = c("preliminary_digitized", "table_anchor_confirmed", "preliminary_digitized", "preliminary_digitized"),
      qa_note = c(
        "Approximate curve reading; confirm with dedicated digitizer before clinical reuse",
        "3-year value cross-checked to author-reported actuarial estimate",
        "Approximate curve reading; confirm with dedicated digitizer before clinical reuse",
        "Approximate curve reading; confirm with dedicated digitizer before clinical reuse"
      )
    )
  }

  overall_values <- list(
    "<55 Gy" = c("2" = 1.5, "3" = 3.5, "4" = 3.5, "5" = 3.5),
    "55-60 Gy" = c("2" = 2.0, "3" = 7.9, "4" = 8.0, "5" = 8.0),
    "60-65 Gy" = c("2" = 6.0, "3" = 8.6, "4" = 11.0, "5" = 13.5),
    "65-70 Gy" = c("2" = 8.0, "3" = 15.1, "4" = 17.5, "5" = 17.5),
    "70-75 Gy" = c("2" = 14.0, "3" = 18.0, "4" = 18.0, "5" = 18.0),
    ">=75 Gy" = c("2" = 16.0, "3" = 26.0, "4" = 26.0, "5" = 26.0)
  )

  proctitis_values <- list(
    "<55 Gy" = c("2" = 1.0, "3" = 3.5, "4" = 3.5, "5" = 3.5),
    "55-60 Gy" = c("2" = 1.8, "3" = 3.4, "4" = 3.5, "5" = 3.5),
    "60-65 Gy" = c("2" = 2.8, "3" = 4.6, "4" = 5.2, "5" = 5.2),
    "65-70 Gy" = c("2" = 5.0, "3" = 8.3, "4" = 12.8, "5" = 12.8),
    "70-75 Gy" = c("2" = 8.3, "3" = 10.3, "4" = 10.3, "5" = 10.3),
    ">=75 Gy" = c("2" = 8.3, "3" = 14.3, "4" = 14.3, "5" = 14.3)
  )

  bleeding_values <- list(
    "<55 Gy" = c("2" = 0.8, "3" = 0.9, "4" = 0.9, "5" = 0.9),
    "55-60 Gy" = c("2" = 1.0, "3" = 3.1, "4" = 3.1, "5" = 9.2),
    "60-65 Gy" = c("2" = 2.5, "3" = 5.2, "4" = 8.8, "5" = 12.5),
    "65-70 Gy" = c("2" = 3.8, "3" = 6.3, "4" = 6.3, "5" = 6.3),
    "70-75 Gy" = c("2" = 12.8, "3" = 12.8, "4" = 20.2, "5" = 20.2),
    ">=75 Gy" = c("2" = 11.8, "3" = 11.8, "4" = 11.8, "5" = 11.8)
  )

  fistula_values <- list(
    "<55 Gy" = c("2" = 0.0, "3" = 0.0, "4" = 0.0, "5" = 0.0),
    "55-60 Gy" = c("2" = 0.0, "3" = 0.9, "4" = 0.9, "5" = 0.9),
    "60-65 Gy" = c("2" = 0.0, "3" = 0.0, "4" = 1.0, "5" = 1.0),
    "65-70 Gy" = c("2" = 1.2, "3" = 2.7, "4" = 2.7, "5" = 2.7),
    "70-75 Gy" = c("2" = 0.9, "3" = 1.2, "4" = 2.7, "5" = 2.7),
    ">=75 Gy" = c("2" = 7.8, "3" = 12.5, "4" = 12.5, "5" = 12.5)
  )

  stenosis_g14_values <- c(1.2, 1.7, 1.7, 1.7)
  stenosis_g24_values <- c(0.6, 0.9, 0.9, 0.9)

  bind_rows(
    build_rows("R-03", "Overall rectal morbidity", overall_values),
    build_rows("R-02", "Proctitis", proctitis_values),
    build_rows("R-01", "Bleeding", bleeding_values),
    build_rows("R-04", "Fistula", fistula_values),
    build_whole_cohort_rows("R-05", "Stenosis (whole cohort)", "G1-4", stenosis_g14_values),
    build_whole_cohort_rows("R-05", "Stenosis (whole cohort)", "G2-4", stenosis_g24_values)
  )
}

create_rectum_priority_sheet <- function(queue) {
  queue %>%
    filter(organ == "Rectum") %>%
    transmute(
      任务编号 = task_id,
      终点 = endpoint,
      目标年份 = target_years,
      图表来源 = figure_reference,
      优先级 = source_priority,
      当前状态 = status,
      方法提示 = method_note,
      QA重点 = qa_focus
    )
}

load_captured_results <- function(data_dir = here::here("data", "processed")) {
  file <- file.path(data_dir, "digitization_captured_results.csv")
  round1 <- create_round1_captured_results() %>%
    mutate(extraction_date = as.character(extraction_date))
  if (file.exists(file)) {
    existing <- read_csv(file, show_col_types = FALSE) %>%
      mutate(extraction_date = as.character(extraction_date))
    missing <- anti_join(
      round1,
      existing,
      by = c("task_id", "organ", "endpoint", "dose_group", "grade", "statistic_type", "year")
    )
    bind_rows(existing, missing)
  } else {
    round1
  }
}

create_captured_summary_sheet <- function(captured_results) {
  if (nrow(captured_results) == 0) {
    return(tibble(状态 = "No captured results yet"))
  }

  captured_results %>%
    transmute(
      任务编号 = task_id,
      终点 = endpoint,
      剂量分组 = dose_group,
      年份 = year,
      提取风险百分比 = extracted_risk_percent,
      QA状态 = qa_status,
      QA说明 = qa_note
    )
}

create_rectum_appendix_table <- function(captured_results) {
  captured_results %>%
    filter(organ == "Rectum") %>%
    transmute(
      任务编号 = task_id,
      终点 = endpoint,
      分级 = grade,
      剂量分组 = dose_group,
      年份 = paste0(year, "y"),
      提取风险百分比 = extracted_risk_percent,
      统计口径 = statistic_type,
      图表来源 = figure_reference,
      QA状态 = qa_status,
      QA说明 = qa_note
    )
}

create_rectum_appendix_markdown <- function(captured_results, output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  rectum <- create_rectum_appendix_table(captured_results)

  lines <- c(
    "# EMBRACE Rectum 2-5年数字化附录表",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、使用说明",
    "1. 本附录为基于已发表曲线的二次数字化结果，仅用于方法学附录、内部讨论和后续 QA。",
    "2. 其中 3 年数值优先以作者图下表格锚定；2/4/5 年为图上近似提取，需在正式引用前复核。",
    "3. Stenosis 仅按 whole-cohort actuarial trend 呈现，不扩展为论文未提供的剂量分组结果。",
    "",
    "## 二、Rectum 数字化结果"
  )

  for (i in seq_len(nrow(rectum))) {
    row <- rectum[i, ]
    lines <- c(
      lines,
      paste0(
        "- ", row$任务编号,
        " | ", row$终点,
        " | ", row$分级,
        " | ", row$剂量分组,
        " | ", row$年份,
        " | ", row$提取风险百分比, "%",
        " | ", row$统计口径,
        " | ", row$QA状态
      )
    )
  }

  out <- file.path(output_dir, "EMBRACE_Rectum_Digitization_Appendix.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_digitization_rules <- function() {
  tibble(
    rule = c(
      "Digitized data must never overwrite author-reported fields.",
      "Digitized values are appendix-only until manually reviewed.",
      "If the paper gives a qualitative threshold such as <5%, preserve that wording.",
      "Always store figure ID, axis calibration method and extractor name.",
      "Do not convert crude incidence into KM or actuarial estimates.",
      "For rectum tasks, record whether the source panel shows KM risk or prevalence before extraction.",
      "For rectum tasks, compare extracted 3-year values against author-reported 3-year anchors as a QA check."
    )
  )
}

create_digitization_appendix_excel <- function(output_dir = here::here("output", "tables"), data_dir = here::here("data", "processed")) {
  fs::dir_create(output_dir, recurse = TRUE)
  fs::dir_create(data_dir, recurse = TRUE)

  queue <- create_digitization_queue()
  capture <- create_digitization_capture_template()
  captured_results <- load_captured_results(data_dir)
  rules <- create_digitization_rules()

  write_csv(queue, file.path(data_dir, "digitization_queue.csv"))
  write_csv(capture, file.path(data_dir, "digitization_capture_template.csv"))
  write_csv(captured_results, file.path(data_dir, "digitization_captured_results.csv"))

  wb <- createWorkbook()
  header_style <- createStyle(fontSize = 11, fontColour = "#FFFFFF", fgFill = "#7A3E00", textDecoration = "Bold", border = "TopBottomLeftRight")

  sheets <- list(
    "直肠优先任务" = create_rectum_priority_sheet(queue),
    "数字化任务清单" = queue,
    "已录入结果" = create_captured_summary_sheet(captured_results),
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

  rectum_out <- file.path(output_dir, "EMBRACE_Rectum_Digitization_Appendix.xlsx")
  rectum_wb <- createWorkbook()
  rectum_sheet <- create_rectum_appendix_table(captured_results)
  addWorksheet(rectum_wb, "Rectum_2to5y")
  writeData(rectum_wb, "Rectum_2to5y", rectum_sheet, headerStyle = header_style)
  setColWidths(rectum_wb, "Rectum_2to5y", cols = 1:ncol(rectum_sheet), widths = "auto")
  freezePane(rectum_wb, "Rectum_2to5y", firstActiveRow = 2)
  saveWorkbook(rectum_wb, rectum_out, overwrite = TRUE)

  create_rectum_appendix_markdown(captured_results, output_dir)

  out
}

main_build_digitization_appendix <- function() {
  create_digitization_appendix_excel()
}

if (!interactive()) {
  main_build_digitization_appendix()
}
