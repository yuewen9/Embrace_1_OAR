# ==============================================================================
# EMBRACE 器官毒性数据分析 - 临床规范表格生成 (v0.0.2)
# ==============================================================================
# 原则:
# 1. SOP 主表只使用作者明示值
# 2. 不把 KM、患病率、作者模型和项目推算混写为同一口径
# 3. 把证据缺口和数字化任务单独列出，避免伪精确
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(stringr)
  library(openxlsx)
  library(here)
  library(fs)
})

has_officer <- requireNamespace("officer", quietly = TRUE)

load_data_for_clinical_tables <- function() {
  data_dir <- here::here("data", "processed")
  all_data <- readRDS(file.path(data_dir, "embrace_all_data.rds"))
  literature <- read_csv(file.path(data_dir, "literature_info.csv"), show_col_types = FALSE)

  digitization_queue_file <- file.path(data_dir, "digitization_queue.csv")
  digitization_queue <- if (file.exists(digitization_queue_file)) {
    read_csv(digitization_queue_file, show_col_types = FALSE)
  } else {
    tibble()
  }

  list(
    all = all_data$all,
    by_organ = list(
      rectum = all_data$rectum,
      bladder = all_data$bladder,
      vagina = all_data$vagina,
      gi = all_data$gi
    ),
    literature = literature,
    digitization_queue = digitization_queue
  )
}

make_cover_sheet <- function() {
  tibble(
    字段 = c(
      "Document",
      "Version",
      "Purpose",
      "Evidence rule",
      "Main separation",
      "Generated",
      "Status"
    ),
    内容 = c(
      "EMBRACE OAR Toxicity SOP Working Package",
      "v0.0.2",
      "Department SOP drafting based on author-reported EMBRACE evidence",
      "SOP main tables only contain author-reported values",
      "Observed values, author models, scenario predictions and digitized data are stored separately",
      as.character(Sys.time()),
      "Working draft"
    )
  )
}

make_sop_summary_sheet <- function() {
  tibble(
    器官 = c("Rectum", "Rectum", "Bladder", "Bladder", "Vagina", "GI", "GI"),
    类型 = c("Hard", "Soft", "Soft", "Observed caveat", "Soft", "Scenario", "Scenario"),
    剂量指标 = c("D2cm3", "D2cm3", "D2cm3", "D2cm3", "RV-RP", "Scenario", "Scenario"),
    建议或情景 = c(
      ">=75 Gy not recommended",
      "<65 Gy preferred",
      "<=75 Gy reference starting point",
      "Bladder fistula KM not reported; only grouped crude incidence",
      "<=65 Gy planning aim",
      "Low intensity",
      "High intensity"
    ),
    作者明示时间点 = c("3 years", "3 years + author model anchors", "4 years", "4 years / grouped incidence", "2 years", "5 years", "5 years"),
    终点 = c(
      "Fistula G>=2",
      "Overall rectal morbidity / proctitis",
      "Cystitis G>=2",
      "Fistula G>=2",
      "Stenosis G>=2",
      "Pooled G>=3 and pooled G>=2",
      "Pooled G>=3 and pooled G>=2"
    ),
    主数字 = c(
      "12.5% at 3y",
      "60/65/70/75 Gy -> 6.0/7.9/10.2/13.1% at 3y; <65 Gy qualitative lower risk",
      "8% at 4y",
      "0.3% / 2.0% / 1.4% by <80 / 80-85 / >85 Gy groups",
      "20% modeled at 65 Gy; whole cohort 21% at 2y",
      "1.6% pooled G>=3; 17.3% pooled G>=2",
      "10.1% pooled G>=3; 28.0% pooled G>=2"
    )
  )
}

make_evidence_rules_sheet <- function() {
  tibble(
    字段 = c(
      "author_observed",
      "author_model",
      "author_scenario",
      "usable_for_sop_main = Yes",
      "usable_for_sop_main = No"
    ),
    含义 = c(
      "作者正文或表格直接给出的观察值，如 KM/actuarial/粗发生率/PRO",
      "作者论文中直接给出的模型预测点，不是本项目外推",
      "作者论文中直接给出的情景预测值，如 GI Table 4",
      "可直接进入科室 SOP 主表",
      "仅可进入附录、方法学说明或数字化任务，不宜作为主约束数字"
    )
  )
}

make_gap_sheet <- function() {
  tibble(
    器官 = c("Rectum", "Bladder", "Vagina", "GI"),
    缺口 = c(
      "No tabulated annual KM values for years 2-5. Prevalence curves exist but yearly KM table would require digitization.",
      "Main numerical timepoint is 4-year actuarial estimate. Fistula too sparse for KM table.",
      "Main numerical timepoint is 2-year actuarial estimate plus author model points. No 3-5 year annual table.",
      "Main numerical outputs are 5-year scenario predictions and selected dose-stratified statements, not annual KM series."
    ),
    SOP处理原则 = c(
      "Keep 3-year KM and author model anchors in the main table; do not backfill annual values.",
      "Keep 4-year cystitis/bleeding and grouped fistula incidence separately.",
      "Keep 2-year actuarial estimate and author model anchors separately.",
      "Label as scenario-based prediction; do not rename as hard constraint."
    )
  )
}

make_endpoint_definition_sheet <- function() {
  tibble(
    器官 = c("Vagina", "Vagina", "Vagina"),
    分级 = c("G1", "G2", "G3"),
    定义 = c(
      "Does not affect function",
      "Affects function",
      "Complete occlusion and not surgically correctable"
    ),
    来源 = c("Kirchheiner 2016", "Kirchheiner 2016", "Kirchheiner 2016")
  )
}

make_digitization_summary_sheet <- function(digitization_queue) {
  if (nrow(digitization_queue) == 0) {
    return(tibble(状态 = "Digitization appendix not built yet"))
  }

  digitization_queue %>%
    transmute(
      器官 = organ,
      终点 = endpoint,
      目标统计口径 = preferred_statistic,
      目标年份 = target_years,
      来源位置 = source_figure_or_table,
      当前状态 = status,
      原因 = rationale
    )
}

make_authoritative_sheet <- function(df) {
  df %>%
    mutate(
      剂量或分组 = case_when(
        !is.na(dose_group) ~ dose_group,
        !is.na(dose_value_gy) & !is.na(dose_metric) ~ paste0(dose_metric, " = ", dose_value_gy, " Gy"),
        TRUE ~ "Whole cohort / not dose-grouped"
      ),
      作者明示风险 = case_when(
        !is.na(risk_2yr) ~ paste0("2y: ", risk_2yr, "%"),
        !is.na(risk_3yr) ~ paste0("3y: ", risk_3yr, "%"),
        !is.na(risk_4yr) ~ paste0("4y: ", risk_4yr, "%"),
        !is.na(risk_5yr) ~ paste0("5y: ", risk_5yr, "%"),
        TRUE ~ NA_character_
      )
    ) %>%
    transmute(
      器官 = organ,
      亚部位 = coalesce(suborgan, "-"),
      约束层级 = coalesce(constraint_level, "-"),
      证据类型 = evidence_source_type,
      统计口径 = statistic_type,
      剂量指标 = coalesce(dose_metric, "-"),
      剂量或分组,
      终点 = endpoint,
      分级 = grade,
      作者明示风险,
      是否纳入SOP主表 = if_else(usable_for_sop_main, "Yes", "No"),
      说明 = coalesce(notes, definition, "-"),
      参考文献 = reference
    )
}

style_sheet <- function(wb, sheet_name, data, type_col = NULL) {
  header_style <- createStyle(fontSize = 11, fontColour = "#FFFFFF", fgFill = "#1F4E78", textDecoration = "Bold", border = "TopBottomLeftRight", halign = "center", valign = "center", wrapText = TRUE)
  body_style <- createStyle(border = "TopBottomLeftRight", valign = "top", wrapText = TRUE)
  appendix_style <- createStyle(fgFill = "#FFF4CC")
  yes_style <- createStyle(fgFill = "#E8F5E9")
  no_style <- createStyle(fgFill = "#FDECEC")

  addWorksheet(wb, sheet_name, gridLines = FALSE)
  writeData(wb, sheet_name, data, headerStyle = header_style)
  addStyle(wb, sheet_name, body_style, rows = 2:(nrow(data) + 1), cols = 1:ncol(data), gridExpand = TRUE, stack = TRUE)
  setColWidths(wb, sheet_name, cols = 1:ncol(data), widths = "auto")
  freezePane(wb, sheet_name, firstActiveRow = 2)

  if (!is.null(type_col) && type_col %in% names(data)) {
    idx <- match(type_col, names(data))
    rows_yes <- which(data[[type_col]] == "Yes") + 1
    rows_no <- which(data[[type_col]] == "No") + 1
    if (length(rows_yes) > 0) addStyle(wb, sheet_name, yes_style, rows = rows_yes, cols = idx, gridExpand = TRUE, stack = TRUE)
    if (length(rows_no) > 0) addStyle(wb, sheet_name, no_style, rows = rows_no, cols = idx, gridExpand = TRUE, stack = TRUE)
  }

  if (sheet_name %in% c("证据缺口", "数字化任务摘要")) {
    addStyle(wb, sheet_name, appendix_style, rows = 2:(nrow(data) + 1), cols = 1:ncol(data), gridExpand = TRUE, stack = TRUE)
  }
}

create_clinical_standard_excel <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  data <- load_data_for_clinical_tables()

  wb <- createWorkbook(creator = "Codex GPT-5")

  sheets <- list(
    "封面" = make_cover_sheet(),
    "SOP主表_摘要" = make_sop_summary_sheet(),
    "证据分层规则" = make_evidence_rules_sheet(),
    "直肠_作者明示" = make_authoritative_sheet(data$by_organ$rectum),
    "膀胱_作者明示" = make_authoritative_sheet(data$by_organ$bladder),
    "阴道_作者明示" = make_authoritative_sheet(data$by_organ$vagina),
    "GI_作者明示" = make_authoritative_sheet(data$by_organ$gi),
    "终点定义" = make_endpoint_definition_sheet(),
    "证据缺口" = make_gap_sheet(),
    "数字化任务摘要" = make_digitization_summary_sheet(data$digitization_queue),
    "文献信息" = data$literature
  )

  for (sheet_name in names(sheets)) {
    type_col <- if (sheet_name %in% c("直肠_作者明示", "膀胱_作者明示", "阴道_作者明示", "GI_作者明示")) "是否纳入SOP主表" else NULL
    style_sheet(wb, sheet_name, sheets[[sheet_name]], type_col)
  }

  out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Tables.xlsx")
  saveWorkbook(wb, out, overwrite = TRUE)
  out
}

create_sop_core_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  summary_df <- make_sop_summary_sheet()
  gaps_df <- make_gap_sheet()

  lines <- c(
    "# EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、适用范围",
    "本文件用于宫颈癌放疗中 EMBRACE 相关 OAR 晚期毒性证据整理，供科室 SOP 起草与审核使用。",
    "",
    "## 二、使用原则",
    "1. 主表仅采用作者明示值。",
    "2. 观察值、作者模型值、情景预测值与数字化数据不得混写。",
    "3. 缺失的年度风险不得由项目组自行插值补齐。",
    "",
    "## 三、主约束摘要"
  )

  for (i in seq_len(nrow(summary_df))) {
    row <- summary_df[i, ]
    lines <- c(lines, paste0("- ", row$器官, " | ", row$类型, " | ", row$建议或情景, " | ", row$终点, " | ", row$主数字))
  }

  lines <- c(lines, "", "## 四、当前证据缺口")
  for (i in seq_len(nrow(gaps_df))) {
    row <- gaps_df[i, ]
    lines <- c(lines, paste0("- ", row$器官, ": ", row$缺口, " 处理原则: ", row$SOP处理原则))
  }

  lines <- c(lines, "", "## 五、后续工作", "1. 对需补齐的端点执行曲线数字化。", "2. 数字化结果仅进入附录，不直接覆盖主表。", "3. 经科室审核后再形成最终中文版 SOP 条文。", "")

  out <- file.path(output_dir, "EMBRACE_SOP_Core_Text.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_clinical_standard_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  data <- load_data_for_clinical_tables()
  out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Guideline.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案", style = "heading 1")
  doc <- officer$body_add_par(doc, "版本：v0.0.2", style = "Normal")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "状态：工作草案", style = "Normal")

  add_paragraph_block <- function(doc, title, lines) {
    doc <- officer$body_add_par(doc, title, style = "heading 2")
    for (line in lines) {
      doc <- officer$body_add_par(doc, line, style = "Normal")
    }
    doc
  }

  add_table_block <- function(doc, title, subtitle = NULL, df) {
    doc <- officer$body_add_par(doc, title, style = "heading 2")
    if (!is.null(subtitle)) {
      doc <- officer$body_add_par(doc, subtitle, style = "Normal")
    }
    doc <- officer$body_add_table(doc, value = df)
    doc
  }

  doc <- add_paragraph_block(doc, "一、适用范围", c(
    "本草案用于宫颈癌放疗中 EMBRACE 相关 OAR 晚期毒性证据整理。",
    "现阶段目的为支撑科室 SOP 起草，不替代最终审核版制度文件。"
  ))

  doc <- add_paragraph_block(doc, "二、证据使用原则", c(
    "1. SOP 主表仅采用作者明示值。",
    "2. 不将观察值、作者模型值、情景预测值与项目数字化值混写为同一风险口径。",
    "3. 当文献未提供逐年表格时，不自行构造完整年度风险表。",
    "4. 曲线数字化结果仅进入附录，待复核后使用。"
  ))

  doc <- add_table_block(doc, "三、主约束摘要", "供科室讨论时快速查看的主锚点。", make_sop_summary_sheet())
  doc <- add_table_block(doc, "四、证据分层规则", "定义本工作簿中 author_observed / author_model / author_scenario 等标签。", make_evidence_rules_sheet())
  doc <- add_table_block(doc, "五、直肠", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$rectum))
  doc <- add_table_block(doc, "六、膀胱", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$bladder))
  doc <- add_table_block(doc, "七、阴道", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$vagina))
  doc <- add_table_block(doc, "八、胃肠道", "仅含作者明示情景预测和正文中明示的分层陈述。", make_authoritative_sheet(data$by_organ$gi))
  doc <- add_table_block(doc, "九、终点定义", "当前仅保留本文献中直接可用的阴道狭窄分级定义。", make_endpoint_definition_sheet())
  doc <- add_table_block(doc, "十、证据缺口", "以下内容不建议直接写入主表。", make_gap_sheet())

  if (nrow(data$digitization_queue) > 0) {
    doc <- add_table_block(doc, "十一、数字化附录任务", "供后续补齐曲线数据时使用。", make_digitization_summary_sheet(data$digitization_queue))
  }

  doc <- add_table_block(doc, "十二、参考文献信息", NULL, data$literature)

  print(doc, target = out)
  out
}

main_generate_clinical_tables <- function() {
  excel_file <- create_clinical_standard_excel()
  word_file <- create_clinical_standard_word()
  markdown_file <- create_sop_core_markdown()
  list(excel_file = excel_file, word_file = word_file, markdown_file = markdown_file)
}

if (!interactive()) {
  main_generate_clinical_tables()
}
