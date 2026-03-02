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

format_gi_scenario_label <- function(label) {
  dplyr::case_when(
    label == "Low intensity" ~ "Low intensity (EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy)",
    label == "High intensity" ~ "High intensity (EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy)",
    label == "Low intensity / LN negative" ~ "Low intensity / LN negative (EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy)",
    label == "High intensity / LN negative" ~ "High intensity / LN negative (EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy)",
    label == "High intensity / LN positive" ~ "High intensity / LN positive (EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy)",
    label == "Very high intensity / LN positive" ~ "Very high intensity / LN positive (author-defined intensified LN positive scenario; see original Table 4)",
    TRUE ~ label
  )
}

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

make_responsibility_sheet <- function() {
  tibble(
    角色 = c("主治医师", "物理师", "计划执行人员", "科主任/质控负责人"),
    职责 = c(
      "确认临床适应证、肿瘤控制优先级和例外情形的医学依据，主持病例讨论结论。",
      "核对剂量指标、证据口径和计划取舍依据，提示超阈值或高风险情形。",
      "完成计划实现、记录关键剂量参数，并在需要时补充调整说明。",
      "审定 SOP 措辞、例外处理规则和最终签发前版本。"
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
      "Low intensity (EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy)",
      "High intensity (EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy)"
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

make_review_template_sheet <- function() {
  tibble(
    字段 = c(
      "病例编号", "计划日期", "主治医师", "物理师", "计划执行人员",
      "FIGO分期/病变范围", "靶区覆盖是否达标", "直肠D2cm3", "膀胱D2cm3",
      "RV-RP", "GI情景引用", "是否存在例外情形", "未满足项或高风险项",
      "取舍依据", "替代控制措施", "审核结论", "复核人", "复核日期", "备注"
    ),
    填写说明 = c(
      "填写院内唯一病例标识。",
      "记录本次进入审核的计划日期。",
      "填写负责临床决策的医师姓名。",
      "填写负责剂量核对的物理师姓名。",
      "填写实际执行计划的人员姓名。",
      "简要说明肿瘤范围、受侵情况或影响约束的解剖特点。",
      "按科内靶区覆盖标准填写“是/否”。",
      "记录 EQD2 数值，并标注是否接近或超过建议阈值。",
      "记录 EQD2 数值，并说明是否需要单独审查。",
      "记录 EQD2 数值，供阴道狭窄风险讨论使用。",
      "如引用 GI low/high intensity 情景，需写明情景名称及其对应的 EBRT 与 OAR 组合条件。",
      "填写“是/否”。",
      "列出未满足的器官、指标和终点风险提示。",
      "说明为何接受当前计划，尤其是肿瘤控制与器官风险之间的取舍。",
      "记录替代控制手段，如优化摆位、分次调整、强化随访等。",
      "填写“通过/附条件通过/退回优化”。",
      "填写参加复核人员姓名。",
      "记录复核完成日期。",
      "补充未覆盖的审核信息。"
    )
  )
}

make_review_form_sheet <- function() {
  tibble(
    模块 = c(
      "基本信息", "基本信息", "基本信息", "基本信息",
      "肿瘤与靶区", "肿瘤与靶区",
      "OAR关键指标", "OAR关键指标", "OAR关键指标", "OAR关键指标",
      "审核判断", "审核判断", "审核判断", "审核判断", "审核判断",
      "签署", "签署", "签署"
    ),
    字段 = c(
      "病例编号", "计划日期", "主治医师", "物理师",
      "FIGO分期/病变范围", "靶区覆盖是否达标",
      "直肠D2cm3", "膀胱D2cm3", "RV-RP", "GI情景引用",
      "是否存在例外情形", "未满足项或高风险项", "取舍依据", "替代控制措施", "审核结论",
      "计划执行人员", "复核人", "复核日期"
    ),
    记录值 = rep("", 18),
    填写提示 = c(
      "填写院内唯一病例标识",
      "YYYY-MM-DD",
      "签名/姓名",
      "签名/姓名",
      "概述病变范围及影响约束的关键因素",
      "是/否",
      "记录EQD2数值并标注是否接近建议阈值",
      "记录EQD2数值并说明是否需单独审查",
      "记录EQD2数值",
      "Low intensity（EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy）/ High intensity（EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy）/ 不适用",
      "是/否",
      "列出受影响器官、指标与终点",
      "说明肿瘤控制与器官风险的取舍",
      "如优化摆位、分次调整、强化随访等",
      "通过/附条件通过/退回优化",
      "签名/姓名",
      "签名/姓名",
      "YYYY-MM-DD"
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

make_term_sheet <- function() {
  tibble(
    术语 = c(
      "RV-RP",
      "GI low intensity",
      "GI high intensity",
      "GI specific toxicity risk",
      "GI pooled G>=2",
      "GI pooled G>=3",
      "GI very high intensity / LN positive",
      "author_scenario"
    ),
    说明 = c(
      "Recto-vaginal reference point，源于参考点报告体系。在本文献引用中保留其原始定义与可比性，不宜直接等同于现代体积参数。",
      "作者情景预测中的低强度示例条件：EBRT 45 Gy，Rectum D2cm3 60 Gy，Bowel D2cm3 50 Gy。",
      "作者情景预测中的高强度示例条件：EBRT 50 Gy，Rectum D2cm3 70 Gy，Bowel D2cm3 70 Gy。",
      "作者报告的单一终点风险，针对某一个明确症状或终点分别报告，如 diarrhea、proctitis、bleeding、flatulence。在 GI 文献中应与 pooled/composite 终点区分阅读。",
      "作者报告的 pooled/composite GI 终点，反映 G>=2 下消化道相关毒性的总体风险，不等于单项症状风险的算术相加。当前项目中与 diarrhea、proctitis、bleeding、flatulence 并列保存。",
      "作者报告的 pooled/composite severe GI 终点，反映 G>=3 GI 毒性的总体风险，不应解释为单一解剖部位事件，也不等于单项严重毒性的算术相加。",
      "作者表中用于 LN positive 更高强度情景的标签，应按原表理解，不宜在无原始说明时自行改写为单一剂量阈值。",
      "作者论文中直接给出的情景预测值。GI low/high intensity 属于此类，不能写成单一 hard constraint。"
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

make_gi_specific_vs_pooled_definition_sheet <- function() {
  tibble(
    类别 = c(
      "Specific toxicity risk",
      "Pooled toxicity risk",
      "解释规则",
      "解释规则",
      "参考文献",
      "参考文献"
    ),
    定义或内容 = c(
      "作者针对单一明确终点分别报告的风险，如 diarrhea G>=2、proctitis G>=2、bleeding G>=2、flatulence G>=2。",
      "作者定义的 pooled/composite 终点风险，如 pooled G>=2、pooled G>=3，反映总体 GI 风险，不等于单项终点风险的算术和。",
      "报告单一终点时，按 specific toxicity risk 解释，不用 pooled 风险替代。",
      "报告 pooled G>=2 或 pooled G>=3 时，按总体风险解释，不用单项终点之和替代。",
      "Spampinato S, Fokdal LU, Potter R, et al. Int J Radiat Oncol Biol Phys. 2022;112:178-188.",
      "National Cancer Institute. Common Terminology Criteria for Adverse Events (CTCAE) v3.0. Published August 9, 2006."
    )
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
        organ == "GI" & !is.na(dose_group) ~ format_gi_scenario_label(dose_group),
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

style_review_form_sheet <- function(wb, sheet_name, data) {
  title_style <- createStyle(fontSize = 13, textDecoration = "Bold", halign = "center", valign = "center")
  header_style <- createStyle(fontSize = 11, fontColour = "#FFFFFF", fgFill = "#1F4E78", textDecoration = "Bold", border = "TopBottomLeftRight", halign = "center", valign = "center", wrapText = TRUE)
  body_style <- createStyle(border = "TopBottomLeftRight", valign = "top", wrapText = TRUE)
  value_style <- createStyle(border = "TopBottomLeftRight", fgFill = "#FFF8E1", valign = "top", wrapText = TRUE)

  addWorksheet(wb, sheet_name, gridLines = FALSE)
  mergeCells(wb, sheet_name, cols = 1:4, rows = 1)
  writeData(wb, sheet_name, x = "EMBRACE 宫颈放疗计划审核记录单", startCol = 1, startRow = 1)
  addStyle(wb, sheet_name, title_style, rows = 1, cols = 1, gridExpand = TRUE, stack = TRUE)
  writeData(wb, sheet_name, data, startRow = 3, headerStyle = header_style)
  addStyle(wb, sheet_name, body_style, rows = 4:(nrow(data) + 3), cols = 1:4, gridExpand = TRUE, stack = TRUE)
  addStyle(wb, sheet_name, value_style, rows = 4:(nrow(data) + 3), cols = 3, gridExpand = TRUE, stack = TRUE)
  setColWidths(wb, sheet_name, cols = 1, widths = 12)
  setColWidths(wb, sheet_name, cols = 2, widths = 20)
  setColWidths(wb, sheet_name, cols = 3, widths = 26)
  setColWidths(wb, sheet_name, cols = 4, widths = 38)
  setRowHeights(wb, sheet_name, rows = 1, heights = 24)
  freezePane(wb, sheet_name, firstActiveRow = 4)
  pageSetup(wb, sheet = sheet_name, orientation = "portrait", paperSize = 9, fitToWidth = 1, fitToHeight = 1)
}

create_clinical_standard_excel <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  data <- load_data_for_clinical_tables()

  wb <- createWorkbook(creator = "Codex GPT-5")

  sheets <- list(
    "封面" = make_cover_sheet(),
    "职责分工" = make_responsibility_sheet(),
    "术语说明" = make_term_sheet(),
    "SOP主表_摘要" = make_sop_summary_sheet(),
    "计划审核记录模板" = make_review_template_sheet(),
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

  style_review_form_sheet(wb, "计划审核记录单_打印版", make_review_form_sheet())

  out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Tables.xlsx")
  saveWorkbook(wb, out, overwrite = TRUE)
  out
}

create_gi_briefing_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE GI 科室汇报摘要",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、汇报目的",
    "本摘要用于科室讨论 EMBRACE 胃肠道晚期毒性情景预测结果在本中心 SOP 中的使用边界。",
    "",
    "## 二、核心结论",
    "1. GI 部分宜按作者情景预测引用，不宜改写成单一 hard constraint。",
    "2. 引用 low/high intensity 时，必须同时写明其组成条件，避免误读为单独阈值标签。",
    "3. pooled G>=2 与 pooled G>=3 为作者定义的 pooled/composite 终点，反映总体 GI 风险，不等于单项毒性的算术相加。",
    "4. LN positive 的更高强度情景应按原表标签保留，不宜在无原始说明时自行简化。",
    "",
    "## 三、建议在汇报中直接展示的情景",
    "- Low intensity: EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy; 5y pooled G>=3 1.6%, pooled G>=2 17.3%",
    "- High intensity: EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy; 5y pooled G>=3 10.1%, pooled G>=2 28.0%",
    "",
    "## 四、风险边界提醒",
    "1. pooled G>=2 与 pooled G>=3 均按作者原始 pooled/composite 终点理解，不拆解成单项终点求和。",
    "2. 当前主数字为 5 年情景预测值，分级口径采用 CTCAE v3.0。",
    "",
    "## 五、建议科室确认的点",
    "1. 是否接受在正式 SOP 中将 GI 保留为情景化风险提示，而非硬阈值。",
    "2. 是否要求所有 low/high intensity 表述均附带 EBRT 与 OAR 组合条件。",
    "3. 是否接受 pooled G>=2 / pooled G>=3 作为总体风险表述，而不拆写成单项求和。",
    "4. 对 LN positive 情景，是否仅保留作者原表标签而不再做本中心二次细分。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_GI_Briefing.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_gi_meeting_outline_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE GI 会议提纲（一页版）",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 1. 会议结论建议",
    "- GI 部分按作者情景预测保留，不写成单一 hard constraint。",
    "- 所有 low/high intensity 表述必须带组成条件。",
    "",
    "## 2. 建议直接展示的两个情景",
    "- Low intensity: EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy; 5y pooled G>=3 1.6%, pooled G>=2 17.3%",
    "- High intensity: EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy; 5y pooled G>=3 10.1%, pooled G>=2 28.0%",
    "",
    "## 3. 风险边界提醒",
    "- 这是作者情景预测，不是单一剂量阈值。",
    "- pooled G>=2 / pooled G>=3 为作者 pooled/composite 终点，表示总体 GI 风险，不按单项终点求和解释。",
    "- LN positive 的更高强度情景按原表标签保留，不自行二次细分。",
    "",
    "## 4. 需要科室表决的事项",
    "- 是否接受 GI 仅作为情景化风险提示写入 SOP。",
    "- 是否要求所有 low/high intensity 在表格和文案中都带条件说明。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_GI_Meeting_Outline.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_vagina_briefing_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Vagina 科室汇报摘要",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、汇报目的",
    "本摘要用于科室讨论 EMBRACE 阴道狭窄剂量-效应结果在本中心 SOP 中的使用方式。",
    "",
    "## 二、核心结论",
    "1. RV-RP 不高于 65 Gy 可作为 planning aim，但不宜写成绝对禁止线。",
    "2. 汇报时建议同时说明 RV-RP 为 recto-vaginal reference point，源于参考点报告体系。",
    "3. 当前主量化点为全队列 2 年 actuarial estimate 21%，以及作者模型在 55/65/75/85/95 Gy 的风险点。",
    "",
    "## 三、建议在汇报中直接展示的数字",
    "- Whole cohort: 2y stenosis G>=2 = 21%",
    "- RV-RP 55 Gy -> 16%",
    "- RV-RP 65 Gy -> 20%",
    "- RV-RP 75 Gy -> 27%",
    "- RV-RP 85 Gy -> 34%",
    "- RV-RP 95 Gy -> 43%",
    "",
    "## 四、建议科室确认的点",
    "1. 是否接受将 RV-RP <=65 Gy 作为 planning aim 写入 SOP。",
    "2. 是否要求在所有 RV-RP 表述旁同步写明其参考点属性。",
    "3. 是否保留作者模型点作为风险告知依据，而不扩展为更多年度表。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Vagina_Briefing.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_vagina_meeting_outline_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Vagina 会议提纲（一页版）",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 1. 会议结论建议",
    "- RV-RP <=65 Gy 作为 planning aim 保留，不写成绝对禁止线。",
    "- 所有 RV-RP 表述建议同时注明其为 recto-vaginal reference point。",
    "",
    "## 2. 建议直接展示的数字",
    "- Whole cohort 2y stenosis G>=2: 21%",
    "- RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%",
    "",
    "## 3. 风险边界提醒",
    "- 现有主证据是 2 年 actuarial estimate 和作者模型点，不是完整 2-5 年年度表。",
    "- RV-RP 属参考点体系，不宜直接等同于现代体积参数。",
    "",
    "## 4. 需要科室表决的事项",
    "- 是否接受 RV-RP <=65 Gy 作为 planning aim 写入 SOP。",
    "- 是否在正式文案中固定加入 RV-RP 术语解释。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Vagina_Meeting_Outline.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_department_meeting_outline_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE 科室讨论总提纲",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 1. Rectum",
    "- 结论建议：D2cm3 >=75 Gy 原则上不建议作为常规计划目标；<65 Gy 可作为优选方向。",
    "- 核心数字：3y fistula G>=2 在 >=75 Gy 组为 12.5%；3y overall rectal morbidity 模型点 60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%。",
    "- 待确认：是否接受将 >=75 Gy 写成科内常规讨论触发线。",
    "",
    "## 2. Bladder",
    "- 结论建议：Bladder D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "- 核心数字：4y cystitis G>=2 = 8% at 75 Gy、13% at 80 Gy；4y bleeding G>=2 = 1.5% at 75 Gy、7.5% at 90 Gy；fistula 仅报告 grouped crude incidence。",
    "- 待确认：是否接受将 80 Gy 写成膀胱单独审查触发线。",
    "",
    "## 3. GI",
    "- 结论建议：GI 按作者情景预测保留，不写成单一 hard constraint。",
    "- 核心数字：Low intensity = EBRT 45 Gy + Rectum D2cm3 60 Gy + Bowel D2cm3 50 Gy，对应 5y pooled G>=3 1.6%、pooled G>=2 17.3%；High intensity = EBRT 50 Gy + Rectum D2cm3 70 Gy + Bowel D2cm3 70 Gy，对应 10.1% 和 28.0%。",
    "- 待确认：是否要求所有 low/high intensity 表述必须带条件说明，并接受 pooled 仅作为总体风险终点解释。",
    "",
    "## 4. Vagina",
    "- 结论建议：RV-RP <=65 Gy 作为 planning aim 保留，不写成绝对禁止线。",
    "- 核心数字：Whole cohort 2y stenosis G>=2 = 21%；RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%。",
    "- 待确认：是否在正式 SOP 中固定加入 RV-RP 术语解释。",
    "",
    "## 5. 建议会议结论",
    "- 主表继续仅使用作者明示值。",
    "- 数字化结果保留在附录，不进入主约束数字。",
    "- 先形成科室内部讨论版，再决定是否进入正式 SOP 签发流程。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Department_Meeting_Outline.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_department_briefing_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE 四器官科室总汇报版",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、汇报目的",
    "本汇报版用于科室集中讨论 EMBRACE 直肠、膀胱、阴道及胃肠道四个器官毒性证据在本中心 SOP 中的写法、适用边界与记录方式。",
    "",
    "## 二、总原则",
    "1. 主表仅使用作者明示值。",
    "2. 观察值、作者模型、情景预测与数字化附录不得混写。",
    "3. 若文献未给出逐年表格，不在主表内自行补齐。",
    "",
    "## 三、Rectum",
    "1. 结论建议：D2cm3 >=75 Gy 原则上不建议作为常规计划目标；<65 Gy 可作为优选方向。",
    "2. 核心数字：>=75 Gy 组 3y fistula G>=2 = 12.5%；3y overall rectal morbidity 模型点 60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%；whole cohort 3y KM G2-4 = 10.3%。",
    "3. 使用边界：2-5 年年度结果仅保留在数字化附录，不进入主表。",
    "",
    "## 四、Bladder",
    "1. 结论建议：Bladder D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "2. 核心数字：4y cystitis G>=2 = 8% at 75 Gy、13% at 80 Gy；4y bleeding G>=2 = 1.5% at 75 Gy、7.5% at 90 Gy；fistula grouped crude incidence = 0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)。",
    "3. 使用边界：fistula 未报告 KM，不与 4 年 actuarial 风险混写；PRO 作为补充决策信息展示。",
    "",
    "## 五、GI",
    "1. 结论建议：GI 按作者情景预测保留，不写成单一 hard constraint。",
    "2. 核心数字：Low intensity = EBRT 45 Gy + Rectum D2cm3 60 Gy + Bowel D2cm3 50 Gy，对应 5y pooled G>=3 1.6%、pooled G>=2 17.3%；High intensity = EBRT 50 Gy + Rectum D2cm3 70 Gy + Bowel D2cm3 70 Gy，对应 10.1% 和 28.0%。",
    "3. 使用边界：所有 low/high intensity 表述均应同时带出 EBRT 与 OAR 组合条件；pooled G>=2 / pooled G>=3 按作者 pooled/composite 终点理解，不按单项终点求和解释。",
    "",
    "## 六、Vagina",
    "1. 结论建议：RV-RP <=65 Gy 可作为 planning aim，不写成绝对禁止线。",
    "2. 核心数字：whole cohort 2y stenosis G>=2 = 21%；RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%。",
    "3. 使用边界：RV-RP 为 recto-vaginal reference point，源于参考点报告体系，不宜直接等同于现代体积参数。",
    "",
    "## 七、建议会议结论",
    "1. 主表继续仅使用作者明示值。",
    "2. 数字化结果继续保留在附录，不进入主约束数字。",
    "3. 先形成科室内部讨论版，再决定是否进入正式 SOP 签发流程。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Department_Briefing.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_rectum_briefing_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Rectum 科室汇报摘要",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、汇报目的",
    "本摘要用于科室讨论 EMBRACE 直肠晚期毒性证据在本中心 SOP 中的写法与使用边界。",
    "",
    "## 二、核心结论",
    "1. D2cm3 >=75 Gy 原则上不建议作为常规计划目标。",
    "2. D2cm3 <65 Gy 可作为优选方向，但仍需结合靶区覆盖与其他 OAR 约束综合判断。",
    "3. Rectum 当前最稳妥的主证据是 3 年 KM 和 3 年模型锚点；2-5 年年度表属于数字化附录，不进入主表。",
    "",
    "## 三、建议在汇报中直接展示的数字",
    "- >=75 Gy 组：3y fistula G>=2 = 12.5%",
    "- 3y overall rectal morbidity 模型点：60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%",
    "- Whole cohort 3y KM：overall rectal morbidity G2-4 = 10.3%，G3-4 = 2.3%",
    "",
    "## 四、建议科室确认的点",
    "1. 是否接受将 >=75 Gy 作为常规讨论触发线。",
    "2. 是否将 <65 Gy 明确写为优选方向，而不是硬约束。",
    "3. 是否允许 Rectum 2-5 年数字化结果仅留在附录，不进入主条款。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Rectum_Briefing.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_rectum_meeting_outline_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Rectum 会议提纲（一页版）",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 1. 会议结论建议",
    "- D2cm3 >=75 Gy 原则上不建议作为常规计划目标。",
    "- D2cm3 <65 Gy 可作为优选方向，但不写成硬约束。",
    "",
    "## 2. 建议直接展示的数字",
    "- >=75 Gy 组：3y fistula G>=2 = 12.5%",
    "- 3y overall rectal morbidity 模型点：60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%",
    "",
    "## 3. 风险边界提醒",
    "- 当前主表证据以 3 年 KM 和作者模型锚点为主。",
    "- 2-5 年数字化结果保留在附录，不直接进入主约束数字。",
    "",
    "## 4. 需要科室表决的事项",
    "- 是否接受将 >=75 Gy 作为科内常规讨论触发线。",
    "- 是否允许 <65 Gy 仅写成优选方向而非硬约束。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Rectum_Meeting_Outline.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_bladder_briefing_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Bladder 科室汇报摘要",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、汇报目的",
    "本摘要用于科室讨论 EMBRACE 膀胱晚期毒性证据在本中心 SOP 中的写法与使用边界。",
    "",
    "## 二、核心结论",
    "1. Bladder D2cm3 可先以 75 Gy 作为参考起点，不建议直接写成绝对硬阈值。",
    "2. 当 Bladder D2cm3 升至 80 Gy 或以上时，建议单独审查 cystitis、bleeding 与 PRO 风险变化。",
    "3. Fistula 在该文中仅报告 grouped crude incidence，未提供 KM；不宜与 4 年 actuarial 风险混写。",
    "",
    "## 三、建议在汇报中直接展示的数字",
    "- Cystitis G>=2：4y actuarial estimate = 8% at 75 Gy；13% at 80 Gy",
    "- Bleeding G>=2：4y actuarial estimate = 1.5% at 75 Gy；7.5% at 90 Gy",
    "- Fistula G>=2：grouped crude incidence = 0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)",
    "- PRO：very much pain = 5% at 75 Gy, 15% at >85 Gy；very much difficulty voiding = 3% at 75 Gy, 11% at >85 Gy",
    "",
    "## 四、建议科室确认的点",
    "1. 是否接受将 75 Gy 写为参考起点，而不是硬约束。",
    "2. 是否将 80 Gy 作为膀胱单独审查的触发线。",
    "3. 是否同意将 fistula 保留为 grouped crude incidence 描述，不与 cystitis/bleeding 的 4 年 actuarial 风险并列解释。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Bladder_Briefing.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_bladder_meeting_outline_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE Bladder 会议提纲（一页版）",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 1. 会议结论建议",
    "- Bladder D2cm3 可先以 75 Gy 作为参考起点，不写成绝对硬阈值。",
    "- 当 D2cm3 达 80 Gy 或以上时，建议单独审查膀胱相关毒性与 PRO。",
    "",
    "## 2. 建议直接展示的数字",
    "- Cystitis G>=2：4y = 8% at 75 Gy；13% at 80 Gy",
    "- Bleeding G>=2：4y = 1.5% at 75 Gy；7.5% at 90 Gy",
    "- Fistula G>=2：0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)，仅为 grouped crude incidence",
    "",
    "## 3. 风险边界提醒",
    "- 本文对 cystitis 和 bleeding 给的是 4 年 actuarial estimate。",
    "- Fistula 因事件稀少未报告 KM，不应与 actuarial 风险混写。",
    "",
    "## 4. 需要科室表决的事项",
    "- 是否接受将 75 Gy 作为参考起点。",
    "- 是否接受将 80 Gy 作为单独审查触发线。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_Bladder_Meeting_Outline.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_sop_simplified_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  summary_df <- make_sop_summary_sheet()

  lines <- c(
    "# EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案（简化版）",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、使用说明",
    "本简化版用于病例讨论、计划审核和快速沟通，仅保留当前 SOP 草案中的主锚点和记录要点。",
    "",
    "## 二、主约束摘要"
  )

  for (i in seq_len(nrow(summary_df))) {
    row <- summary_df[i, ]
    lines <- c(lines, paste0("- ", row$器官, " | ", row$建议或情景, " | ", row$终点, " | ", row$主数字))
  }

  lines <- c(
    lines,
    "",
    "## 三、审核要点",
    "1. 直肠 D2cm3 达到或超过 75 Gy 时，原则上不建议作为常规计划目标。",
    "2. 膀胱 D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "3. RV-RP 不高于 65 Gy 可作为 planning aim；建议注明其为 recto-vaginal reference point，源于参考点报告体系，不宜等同于现代体积参数。",
    "4. GI 部分采用情景化风险提示，不建议简化成单一硬阈值；引用 low/high intensity 时应同时交代对应的 EBRT 与 OAR 组合条件。",
    "",
    "## 四、记录要点",
    "1. 审核时至少记录病例编号、关键剂量指标、未满足项、取舍依据和审核结论。",
    "2. 如存在例外情形，应写明医学原因和替代控制措施。",
    "3. 数字化或二次提取结果不得直接替代作者原始证据。",
    "",
    "## 五、GI specific vs pooled 附注",
    "1. Specific toxicity risk 指作者针对单一终点分别报告的风险，如 diarrhea、proctitis、bleeding、flatulence。",
    "2. Pooled toxicity risk 指作者定义的 pooled/composite 终点风险，如 pooled G>=2、pooled G>=3。",
    "3. pooled 不等于单项终点风险的算术和。",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_SOP_Core_Text_简化版.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_sop_core_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)
  summary_df <- make_sop_summary_sheet()
  gaps_df <- make_gap_sheet()
  data <- load_data_for_clinical_tables()

  rectum_main <- make_authoritative_sheet(data$by_organ$rectum) %>% filter(`是否纳入SOP主表` == "Yes")
  bladder_main <- make_authoritative_sheet(data$by_organ$bladder) %>% filter(`是否纳入SOP主表` == "Yes")
  vagina_main <- make_authoritative_sheet(data$by_organ$vagina) %>% filter(`是否纳入SOP主表` == "Yes")
  gi_main <- make_authoritative_sheet(data$by_organ$gi) %>% filter(`是否纳入SOP主表` == "Yes")

  append_rows <- function(lines, df, organ_title) {
    lines <- c(lines, paste0("### ", organ_title))
    for (i in seq_len(nrow(df))) {
      row <- df[i, ]
      lines <- c(
        lines,
        paste0(
          "- 终点：", row$终点,
          "；分级：", row$分级,
          "；统计口径：", row$统计口径,
          "；剂量/分组：", row$`剂量或分组`,
          "；作者明示风险：", row$作者明示风险
        )
      )
      lines <- c(lines, paste0("  说明：", row$说明))
    }
    lines
  }

  lines <- c(
    "# EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、目的",
    "本文件用于宫颈癌放疗中 EMBRACE 相关 OAR 晚期毒性证据整理，供科室 SOP 起草、讨论、审核与版本更新使用。",
    "",
    "## 二、适用范围",
    "适用于本中心宫颈癌根治性放疗或放化疗计划制定、计划审核、病例讨论及随访复盘场景。",
    "本文件现阶段属于工作草案，不替代院内最终批准发布的制度文本。",
    "",
    "## 三、职责",
    "1. 主治医师负责确认临床适应证、肿瘤控制优先级和例外情形的医学依据。",
    "2. 物理师负责核对剂量指标、证据口径和计划取舍依据。",
    "3. 计划执行人员负责记录关键剂量参数，并补充必要的计划调整说明。",
    "4. 科主任或质控负责人负责审定关键措辞与最终签发前版本。",
    "",
    "## 四、术语与数据口径",
    "1. 本文件中 OAR 剂量统一按 EQD2（alpha/beta = 3 Gy）理解。",
    "2. `author_observed` 指作者正文或表格直接报告的观察值，如 KM、actuarial、粗发生率或 PRO。",
    "3. `author_model` 指作者论文中直接给出的模型预测点，不包含本项目外推。",
    "4. `author_scenario` 指作者论文中直接给出的情景预测值，如 GI Table 4。",
    "5. GI 中的 `pooled G>=2` 与 `pooled G>=3` 为作者定义的 pooled/composite 终点，表示总体毒性风险，不代表单项终点风险的算术和。",
    "",
    "## 五、证据使用原则",
    "1. SOP 主表仅采用作者明示值。",
    "2. 观察值、作者模型值、情景预测值与数字化数据不得混写。",
    "3. 当文献未提供逐年表格时，不得由项目组自行插值补齐。",
    "4. 数字化结果仅可先进入附录，不得直接覆盖作者原始表述。",
    "",
    "## 六、主约束摘要"
  )

  for (i in seq_len(nrow(summary_df))) {
    row <- summary_df[i, ]
    lines <- c(lines, paste0("- ", row$器官, " | ", row$类型, " | ", row$建议或情景, " | ", row$终点, " | ", row$主数字))
  }

  lines <- c(
    lines,
    "",
    "## 七、建议写入科室 SOP 的主条款草案",
    "1. 直肠",
    "直肠 D2cm3 达到或超过 75 Gy 时，原则上不建议作为常规计划目标；依据 Mazeron 2016，相关分层中 3 年直肠瘘 G>=2 风险为 12.5%。",
    "直肠 D2cm3 低于 65 Gy 可作为优选计划方向；作者报告该阈值以下直肠毒性相对更低，并给出 60/65/70/75 Gy 的 3 年模型锚点。",
    "",
    "2. 膀胱",
    "膀胱 D2cm3 可先以 75 Gy 作为参考起点；依据 Spampinato 2021，4 年膀胱炎 G>=2 风险为 8%。",
    "当膀胱 D2cm3 升至 80 Gy 时，4 年膀胱炎 G>=2 风险升至 13%；超过该范围后需按终点分别审查出血、瘘和 PRO。",
    "",
    "3. 阴道",
    "RV-RP 不高于 65 Gy 可作为 planning aim；建议注明 RV-RP 为 recto-vaginal reference point，源于参考点报告体系。依据 Kirchheiner 2016，作者模型在该点对应 2 年阴道狭窄 G>=2 风险 20%，全队列 2 年 actuarial estimate 为 21%。",
    "",
    "4. 胃肠道",
    "胃肠道部分不宜写成单一 hard constraint，应保留为情景预测管理方式。",
    "其中 pooled G>=2 与 pooled G>=3 应理解为作者定义的 pooled/composite GI 终点，反映总体风险，不应按单项终点简单相加解释。",
    "对 low intensity 情景，可引用 5 年 pooled G>=3 风险 1.6% 与 pooled G>=2 风险 17.3%；并建议同时注明示例条件为 EBRT 45 Gy、Rectum D2cm3 60 Gy、Bowel D2cm3 50 Gy。",
    "对 high intensity 情景，可引用 5 年 pooled G>=3 风险 10.1% 与 pooled G>=2 风险 28.0%；并建议同时注明示例条件为 EBRT 50 Gy、Rectum D2cm3 70 Gy、Bowel D2cm3 70 Gy。",
    "",
    "## 八、计划审核流程",
    "1. 首次形成计划后，应先核对靶区覆盖和四器官主约束摘要，再进入病例讨论。",
    "2. 当任一指标接近或超过本草案中的建议阈值时，应由主治医师、物理师和执行计划人员共同记录取舍依据。",
    "3. 对涉及肿瘤控制优先的情形，可保留例外计划，但不应省略剂量取舍记录。",
    "",
    "## 九、例外情形记录要求",
    "1. 如因肿瘤侵犯范围、退缩不足、解剖变异或既往治疗因素导致常规目标难以满足，应在计划审核单中单列说明。",
    "2. 例外记录至少包含受影响器官、对应剂量指标、未满足原因、替代控制措施和审核结论。",
    "3. 对 GI 情景风险的采用，应写明所引用的是作者情景预测，而非单一剂量阈值，并注明 low/high intensity 的组成条件。",
    "",
    "## 十、随访与复盘要求",
    "1. 随访记录应尽量区分 physician-assessed 与 patient-reported 终点，避免不同口径混记。",
    "2. 当出现与主表重点终点相关的晚期毒性时，建议纳入科内复盘，核对计划剂量、终点定义与随访时间点。",
    "3. 如后续完成曲线数字化或新增高质量证据，应按版本管理方式更新本草案，不直接覆盖既有条文。",
    "",
    "## 十一、各器官主表细项"
  )

  lines <- append_rows(lines, rectum_main, "直肠")
  lines <- c(lines, "")
  lines <- append_rows(lines, bladder_main, "膀胱")
  lines <- c(lines, "")
  lines <- append_rows(lines, vagina_main, "阴道")
  lines <- c(lines, "")
  lines <- append_rows(lines, gi_main, "胃肠道")

  lines <- c(lines, "", "## 十二、当前证据缺口")
  for (i in seq_len(nrow(gaps_df))) {
    row <- gaps_df[i, ]
    lines <- c(lines, paste0("- ", row$器官, ": ", row$缺口, " 处理原则: ", row$SOP处理原则))
  }

  lines <- c(
    lines,
    "",
    "## 十三、记录表单与数字化附录使用规则",
    "1. 计划审核应优先使用《计划审核记录模板》记录病例信息、阈值接近情况、取舍依据与审核结论。",
    "2. 对需补齐的端点执行曲线数字化时，必须记录图号、坐标轴校准方法、提取人和日期。",
    "3. 若原文给出的是阈值表述，如 <5%，则附录中应保留原表述，不强行转写为精确值。",
    "4. 数字化结果仅进入附录，不直接覆盖主表。",
    "",
    "## 十四、附则",
    "1. 本草案用于科室内部讨论与版本演进，未经理疗科或院内正式审定前，不作为外部发布文本。",
    "2. 新增文献、完成曲线数字化或调整本中心计划策略时，应以版本更新方式修订本文件。",
    "",
    "## 十五、附录：GI specific vs pooled toxicity risk 定义",
    "1. Specific toxicity risk：作者针对单一终点分别报告的风险，如 diarrhea G>=2、proctitis G>=2、bleeding G>=2、flatulence G>=2。",
    "2. Pooled toxicity risk：作者定义的 pooled/composite 终点风险，如 pooled G>=2、pooled G>=3，反映总体 GI 风险，不等于单项终点风险的算术和。",
    "3. 解释规则：报告单一终点时按 specific toxicity risk 解释；报告 pooled 终点时按总体风险解释，不互相替代。",
    "4. 参考文献：Spampinato S, Fokdal LU, Potter R, et al. Int J Radiat Oncol Biol Phys. 2022;112:178-188；National Cancer Institute. CTCAE v3.0. Published August 9, 2006.",
    "",
    "## 十六、审核与更新建议",
    "1. 先由物理师与放疗医师共同确认主条款摘要是否符合本中心计划习惯。",
    "2. 再决定是否启动 Rectum、Vagina 等曲线数字化补充工作。",
    "3. 经科室审核后，再形成最终中文版 SOP 条文与签发版文档。",
    ""
  )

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
  tmp_out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Guideline.tmp.docx")
  fallback_out <- file.path(
    output_dir,
    paste0("EMBRACE_Clinical_Standard_Guideline_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".docx")
  )

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案", style = "heading 1")
  doc <- officer$body_add_par(doc, "版本：v0.0.2", style = "Normal")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "状态：工作草案", style = "Normal")
  doc <- officer$body_add_par(doc, "批准：__________    审核：__________    起草：__________", style = "Normal")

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
    "适用于计划制定、计划审核、病例讨论和随访复盘场景。",
    "现阶段目的为支撑科室 SOP 起草，不替代最终审核版制度文件。"
  ))

  doc <- add_table_block(doc, "二、职责分工", "用于明确主治医师、物理师、计划执行人员和质控负责人的角色边界。", make_responsibility_sheet())

  doc <- add_paragraph_block(doc, "三、证据使用原则", c(
    "1. 本草案中的主表仅采用作者明示值。",
    "2. 不将观察值、作者模型值、情景预测值与项目数字化值混写为同一风险口径。",
    "3. 当文献未提供逐年表格时，不自行构造完整年度风险表。",
    "4. 曲线数字化结果仅进入附录，待复核后再决定是否引用。"
  ))

  doc <- add_table_block(doc, "四、主约束摘要", "供科室讨论时快速查看的主锚点。以下内容应理解为当前证据支持下的建议性表述。", make_sop_summary_sheet())
  doc <- add_table_block(doc, "五、计划审核记录模板", "建议在病例讨论或计划复核时使用本模板。", make_review_template_sheet())
  doc <- add_paragraph_block(doc, "六、建议写入科室 SOP 的条款表述示例", c(
    "1. 直肠 D2cm3 达到或超过 75 Gy 时，原则上不建议作为常规计划目标；如确因肿瘤控制需要接近或超过该范围，应在计划讨论中记录原因。",
    "2. 直肠 D2cm3 低于 65 Gy 可作为优选计划方向，但仍应结合靶区覆盖、肿瘤退缩情况和其他 OAR 约束综合判断。",
    "3. 膀胱 D2cm3 可先以 75 Gy 作为参考起点；当剂量升至 80 Gy 或以上时，建议单独审查膀胱炎、出血和 PRO 风险。",
    "4. RV-RP 不高于 65 Gy 可作为 planning aim，不宜直接写成绝对禁止线；建议同步注明其为 recto-vaginal reference point，源于参考点报告体系。",
    "5. 胃肠道部分建议采用情景化风险提示，不建议简单表述为单一 hard constraint；引用 low/high intensity 时应同时交代对应的 EBRT 与 OAR 组合条件。"
  ))
  doc <- add_paragraph_block(doc, "七、计划审核流程", c(
    "1. 首次形成计划后，应先核对靶区覆盖和四器官主约束摘要，再进入病例讨论。",
    "2. 当任一指标接近或超过本草案中的建议阈值时，应由主治医师、物理师和执行计划人员共同记录取舍依据。",
    "3. 对涉及肿瘤控制优先的情形，可保留例外计划，但不应省略剂量取舍记录。"
  ))
  doc <- add_paragraph_block(doc, "八、例外情形记录要求", c(
    "1. 如因肿瘤侵犯范围、退缩不足、解剖变异或既往治疗因素导致常规目标难以满足，应在计划审核单中单列说明。",
    "2. 例外记录至少包含受影响器官、对应剂量指标、未满足原因、替代控制措施和审核结论。",
    "3. 对 GI 情景风险的采用，应写明所引用的是作者情景预测，而非单一剂量阈值，并注明 low/high intensity 的组成条件。"
  ))
  doc <- add_paragraph_block(doc, "九、随访与复盘要求", c(
    "1. 随访记录应尽量区分 physician-assessed 与 patient-reported 终点，避免不同口径混记。",
    "2. 当出现与主表重点终点相关的晚期毒性时，建议纳入科内复盘，核对计划剂量、终点定义与随访时间点。",
    "3. 如后续完成曲线数字化或新增高质量证据，应按版本管理方式更新本草案，不直接覆盖既有条文。"
  ))
  doc <- add_table_block(doc, "十、证据分层规则", "定义本工作簿中 author_observed / author_model / author_scenario 等标签。", make_evidence_rules_sheet())
  doc <- add_table_block(doc, "十一、直肠", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$rectum))
  doc <- add_table_block(doc, "十二、膀胱", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$bladder))
  doc <- add_table_block(doc, "十三、阴道", "仅含作者明示证据。", make_authoritative_sheet(data$by_organ$vagina))
  doc <- add_table_block(doc, "十四、胃肠道", "仅含作者明示情景预测和正文中明示的分层陈述。", make_authoritative_sheet(data$by_organ$gi))
  doc <- add_table_block(doc, "十五、终点定义", "当前仅保留本文献中直接可用的阴道狭窄分级定义。", make_endpoint_definition_sheet())
  doc <- add_table_block(doc, "十六、证据缺口", "以下内容不建议直接写入主表。", make_gap_sheet())

  if (nrow(data$digitization_queue) > 0) {
    doc <- add_table_block(doc, "十七、数字化附录任务", "供后续补齐曲线数据时使用。数字化结果应单列管理，不直接替代主表。", make_digitization_summary_sheet(data$digitization_queue))
  }

  doc <- add_table_block(doc, "十八、附录：GI specific vs pooled toxicity risk 定义", "用于区分 GI 单项终点风险与 pooled/composite 总体风险。", make_gi_specific_vs_pooled_definition_sheet())

  doc <- add_paragraph_block(doc, "十九、附则与审核建议", c(
    "1. 本草案用于科室内部讨论与版本演进，未经理疗科或院内正式审定前，不作为外部发布文本。",
    "2. 先由物理师与放疗医师共同确认主条款摘要是否符合本中心计划习惯。",
    "3. 对拟采用的“原则上不建议”“可作为 planning aim”“建议单独审查”等措辞，需由科主任或质控负责人最后审定。",
    "4. 完成审核后，再形成签发版制度文本。"
  ))

  doc <- add_table_block(doc, "二十、参考文献信息", NULL, data$literature)

  if (file.exists(tmp_out)) {
    unlink(tmp_out)
  }
  print(doc, target = tmp_out)
  if (file.exists(out)) {
    unlink(out)
  }
  renamed <- file.rename(tmp_out, out)
  if (isTRUE(renamed)) {
    return(out)
  }

  file.copy(tmp_out, fallback_out, overwrite = TRUE)
  unlink(tmp_out)
  warning("Primary Word output was locked. Wrote fallback file instead: ", fallback_out)
  fallback_out
}

create_clinical_standard_word_simplified <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Guideline_简化版.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Clinical_Standard_Guideline_简化版.tmp.docx")
  fallback_out <- file.path(
    output_dir,
    paste0("EMBRACE_Clinical_Standard_Guideline_简化版_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".docx")
  )

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE 宫颈放疗 OAR 晚期毒性科室规范草案（简化版）", style = "heading 1")
  doc <- officer$body_add_par(doc, "版本：v0.0.2", style = "Normal")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "批准：__________    审核：__________    起草：__________", style = "Normal")
  doc <- officer$body_add_par(doc, "用途：用于病例讨论、计划审核和快速沟通。", style = "Normal")
  doc <- officer$body_add_par(doc, "一、主约束摘要", style = "heading 2")
  doc <- officer$body_add_table(doc, value = make_sop_summary_sheet())
  doc <- officer$body_add_par(doc, "二、审核要点", style = "heading 2")
  for (line in c(
    "1. 直肠 D2cm3 达到或超过 75 Gy 时，原则上不建议作为常规计划目标。",
    "2. 膀胱 D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "3. RV-RP 不高于 65 Gy 可作为 planning aim；建议注明其为 recto-vaginal reference point，源于参考点报告体系，不宜等同于现代体积参数。",
    "4. GI 部分采用情景化风险提示，不建议简化成单一硬阈值；引用 low/high intensity 时应同时交代对应的 EBRT 与 OAR 组合条件。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "三、记录要点", style = "heading 2")
  for (line in c(
    "1. 审核时至少记录病例编号、关键剂量指标、未满足项、取舍依据和审核结论。",
    "2. 如存在例外情形，应写明医学原因和替代控制措施。",
    "3. 数字化或二次提取结果不得直接替代作者原始证据。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "四、GI specific vs pooled 附注", style = "heading 2")
  for (line in c(
    "1. Specific toxicity risk 指作者针对单一终点分别报告的风险，如 diarrhea、proctitis、bleeding、flatulence。",
    "2. Pooled toxicity risk 指作者定义的 pooled/composite 终点风险，如 pooled G>=2、pooled G>=3。",
    "3. pooled 不等于单项终点风险的算术和。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "五、计划审核记录模板", style = "heading 2")
  doc <- officer$body_add_table(doc, value = make_review_template_sheet())

  if (file.exists(tmp_out)) {
    unlink(tmp_out)
  }
  print(doc, target = tmp_out)
  if (file.exists(out)) {
    unlink(out)
  }
  renamed <- file.rename(tmp_out, out)
  if (isTRUE(renamed)) {
    return(out)
  }

  file.copy(tmp_out, fallback_out, overwrite = TRUE)
  unlink(tmp_out)
  warning("Primary simplified Word output was locked. Wrote fallback file instead: ", fallback_out)
  fallback_out
}

create_gi_briefing_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_GI_Briefing.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_GI_Briefing.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE GI 科室汇报摘要", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "用途：用于科室讨论 GI 情景预测结果在 SOP 中的引用方式。", style = "Normal")
  doc <- officer$body_add_par(doc, "一、核心结论", style = "heading 2")
  for (line in c(
    "1. GI 部分宜按作者情景预测引用，不宜改写成单一 hard constraint。",
    "2. 引用 low/high intensity 时，必须同时写明其组成条件，避免误读为单独阈值标签。",
    "3. pooled G>=2 与 pooled G>=3 为作者定义的 pooled/composite 终点，反映总体 GI 风险，不等于单项毒性的算术相加。",
    "4. LN positive 的更高强度情景应按原表标签保留，不宜在无原始说明时自行简化。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "二、建议在汇报中直接展示的情景", style = "heading 2")
  for (line in c(
    "Low intensity: EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy; 5y pooled G>=3 1.6%, pooled G>=2 17.3%",
    "High intensity: EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy; 5y pooled G>=3 10.1%, pooled G>=2 28.0%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "三、风险边界提醒", style = "heading 2")
  for (line in c(
    "1. pooled G>=2 与 pooled G>=3 均按作者原始 pooled/composite 终点理解，不拆解成单项终点求和。",
    "2. 当前主数字为 5 年情景预测值，分级口径采用 CTCAE v3.0。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "四、建议科室确认的点", style = "heading 2")
  for (line in c(
    "1. 是否接受在正式 SOP 中将 GI 保留为情景化风险提示，而非硬阈值。",
    "2. 是否要求所有 low/high intensity 表述均附带 EBRT 与 OAR 组合条件。",
    "3. 是否接受 pooled G>=2 / pooled G>=3 作为总体风险表述，而不拆写成单项求和。",
    "4. 对 LN positive 情景，是否仅保留作者原表标签而不再做本中心二次细分。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) {
    unlink(tmp_out)
  }
  print(doc, target = tmp_out)
  if (file.exists(out)) {
    unlink(out)
  }
  file.rename(tmp_out, out)
  out
}

create_gi_meeting_outline_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_GI_Meeting_Outline.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_GI_Meeting_Outline.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE GI 会议提纲（一页版）", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "1. 会议结论建议", style = "heading 2")
  for (line in c(
    "GI 部分按作者情景预测保留，不写成单一 hard constraint。",
    "所有 low/high intensity 表述必须带组成条件。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "2. 建议直接展示的两个情景", style = "heading 2")
  for (line in c(
    "Low intensity: EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy; 5y pooled G>=3 1.6%, pooled G>=2 17.3%",
    "High intensity: EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy; 5y pooled G>=3 10.1%, pooled G>=2 28.0%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "3. 风险边界提醒", style = "heading 2")
  for (line in c(
    "这是作者情景预测，不是单一剂量阈值。",
    "pooled G>=2 / pooled G>=3 为作者 pooled/composite 终点，表示总体 GI 风险，不按单项终点求和解释。",
    "LN positive 的更高强度情景按原表标签保留，不自行二次细分。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "4. 需要科室表决的事项", style = "heading 2")
  for (line in c(
    "是否接受 GI 仅作为情景化风险提示写入 SOP。",
    "是否要求所有 low/high intensity 在表格和文案中都带条件说明。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) {
    unlink(tmp_out)
  }
  print(doc, target = tmp_out)
  if (file.exists(out)) {
    unlink(out)
  }
  file.rename(tmp_out, out)
  out
}

create_vagina_briefing_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Vagina_Briefing.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Vagina_Briefing.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Vagina 科室汇报摘要", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "一、核心结论", style = "heading 2")
  for (line in c(
    "1. RV-RP 不高于 65 Gy 可作为 planning aim，但不宜写成绝对禁止线。",
    "2. 汇报时建议同时说明 RV-RP 为 recto-vaginal reference point，源于参考点报告体系。",
    "3. 当前主量化点为全队列 2 年 actuarial estimate 21%，以及作者模型在 55/65/75/85/95 Gy 的风险点。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "二、建议在汇报中直接展示的数字", style = "heading 2")
  for (line in c(
    "Whole cohort: 2y stenosis G>=2 = 21%",
    "RV-RP 55 Gy -> 16%",
    "RV-RP 65 Gy -> 20%",
    "RV-RP 75 Gy -> 27%",
    "RV-RP 85 Gy -> 34%",
    "RV-RP 95 Gy -> 43%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "三、建议科室确认的点", style = "heading 2")
  for (line in c(
    "1. 是否接受将 RV-RP <=65 Gy 作为 planning aim 写入 SOP。",
    "2. 是否要求在所有 RV-RP 表述旁同步写明其参考点属性。",
    "3. 是否保留作者模型点作为风险告知依据，而不扩展为更多年度表。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_vagina_meeting_outline_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Vagina_Meeting_Outline.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Vagina_Meeting_Outline.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Vagina 会议提纲（一页版）", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "1. 会议结论建议", style = "heading 2")
  for (line in c(
    "RV-RP <=65 Gy 作为 planning aim 保留，不写成绝对禁止线。",
    "所有 RV-RP 表述建议同时注明其为 recto-vaginal reference point。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "2. 建议直接展示的数字", style = "heading 2")
  for (line in c(
    "Whole cohort 2y stenosis G>=2: 21%",
    "RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "3. 风险边界提醒", style = "heading 2")
  for (line in c(
    "现有主证据是 2 年 actuarial estimate 和作者模型点，不是完整 2-5 年年度表。",
    "RV-RP 属参考点体系，不宜直接等同于现代体积参数。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "4. 需要科室表决的事项", style = "heading 2")
  for (line in c(
    "是否接受 RV-RP <=65 Gy 作为 planning aim 写入 SOP。",
    "是否在正式文案中固定加入 RV-RP 术语解释。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_department_meeting_outline_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Department_Meeting_Outline.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Department_Meeting_Outline.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE 科室讨论总提纲", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")

  add_block <- function(title, lines) {
    doc <<- officer$body_add_par(doc, title, style = "heading 2")
    for (line in lines) {
      doc <<- officer$body_add_par(doc, line, style = "Normal")
    }
  }

  add_block("1. Rectum", c(
    "结论建议：D2cm3 >=75 Gy 原则上不建议作为常规计划目标；<65 Gy 可作为优选方向。",
    "核心数字：3y fistula G>=2 在 >=75 Gy 组为 12.5%；3y overall rectal morbidity 模型点 60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%。",
    "待确认：是否接受将 >=75 Gy 写成科内常规讨论触发线。"
  ))
  add_block("2. Bladder", c(
    "结论建议：Bladder D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "核心数字：4y cystitis G>=2 = 8% at 75 Gy、13% at 80 Gy；4y bleeding G>=2 = 1.5% at 75 Gy、7.5% at 90 Gy；fistula 仅报告 grouped crude incidence。",
    "待确认：是否接受将 80 Gy 写成膀胱单独审查触发线。"
  ))
  add_block("3. GI", c(
    "结论建议：GI 按作者情景预测保留，不写成单一 hard constraint。",
    "核心数字：Low intensity = EBRT 45 Gy + Rectum D2cm3 60 Gy + Bowel D2cm3 50 Gy，对应 5y pooled G>=3 1.6%、pooled G>=2 17.3%；High intensity = EBRT 50 Gy + Rectum D2cm3 70 Gy + Bowel D2cm3 70 Gy，对应 10.1% 和 28.0%。",
    "待确认：是否要求所有 low/high intensity 表述必须带条件说明。"
  ))
  add_block("4. Vagina", c(
    "结论建议：RV-RP <=65 Gy 作为 planning aim 保留，不写成绝对禁止线。",
    "核心数字：Whole cohort 2y stenosis G>=2 = 21%；RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%。",
    "待确认：是否在正式 SOP 中固定加入 RV-RP 术语解释。"
  ))
  add_block("5. 建议会议结论", c(
    "主表继续仅使用作者明示值。",
    "数字化结果保留在附录，不进入主约束数字。",
    "先形成科室内部讨论版，再决定是否进入正式 SOP 签发流程。"
  ))

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_department_briefing_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Department_Briefing.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Department_Briefing.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE 四器官科室总汇报版", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")

  add_block <- function(title, lines) {
    doc <<- officer$body_add_par(doc, title, style = "heading 2")
    for (line in lines) {
      doc <<- officer$body_add_par(doc, line, style = "Normal")
    }
  }

  add_block("一、汇报目的", c(
    "本汇报版用于科室集中讨论 EMBRACE 直肠、膀胱、阴道及胃肠道四个器官毒性证据在本中心 SOP 中的写法、适用边界与记录方式。"
  ))
  add_block("二、总原则", c(
    "1. 主表仅使用作者明示值。",
    "2. 观察值、作者模型、情景预测与数字化附录不得混写。",
    "3. 若文献未给出逐年表格，不在主表内自行补齐。"
  ))
  add_block("三、Rectum", c(
    "1. 结论建议：D2cm3 >=75 Gy 原则上不建议作为常规计划目标；<65 Gy 可作为优选方向。",
    "2. 核心数字：>=75 Gy 组 3y fistula G>=2 = 12.5%；3y overall rectal morbidity 模型点 60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%；whole cohort 3y KM G2-4 = 10.3%。",
    "3. 使用边界：2-5 年年度结果仅保留在数字化附录，不进入主表。"
  ))
  add_block("四、Bladder", c(
    "1. 结论建议：Bladder D2cm3 可先以 75 Gy 作为参考起点；达到 80 Gy 或以上时建议单独审查。",
    "2. 核心数字：4y cystitis G>=2 = 8% at 75 Gy、13% at 80 Gy；4y bleeding G>=2 = 1.5% at 75 Gy、7.5% at 90 Gy；fistula grouped crude incidence = 0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)。",
    "3. 使用边界：fistula 未报告 KM，不与 4 年 actuarial 风险混写；PRO 作为补充决策信息展示。"
  ))
  add_block("五、GI", c(
    "1. 结论建议：GI 按作者情景预测保留，不写成单一 hard constraint。",
    "2. 核心数字：Low intensity = EBRT 45 Gy + Rectum D2cm3 60 Gy + Bowel D2cm3 50 Gy，对应 5y pooled G>=3 1.6%、pooled G>=2 17.3%；High intensity = EBRT 50 Gy + Rectum D2cm3 70 Gy + Bowel D2cm3 70 Gy，对应 10.1% 和 28.0%。",
    "3. 使用边界：所有 low/high intensity 表述均应同时带出 EBRT 与 OAR 组合条件；pooled G>=2 / pooled G>=3 按作者 pooled/composite 终点理解，不按单项终点求和解释。"
  ))
  add_block("六、Vagina", c(
    "1. 结论建议：RV-RP <=65 Gy 可作为 planning aim，不写成绝对禁止线。",
    "2. 核心数字：whole cohort 2y stenosis G>=2 = 21%；RV-RP 55/65/75/85/95 Gy -> 16/20/27/34/43%。",
    "3. 使用边界：RV-RP 为 recto-vaginal reference point，源于参考点报告体系，不宜直接等同于现代体积参数。"
  ))
  add_block("七、建议会议结论", c(
    "1. 主表继续仅使用作者明示值。",
    "2. 数字化结果继续保留在附录，不进入主约束数字。",
    "3. 先形成科室内部讨论版，再决定是否进入正式 SOP 签发流程。"
  ))

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_gi_specific_vs_pooled_definition_markdown <- function(output_dir = here::here("output", "tables")) {
  fs::dir_create(output_dir, recurse = TRUE)

  lines <- c(
    "# EMBRACE GI Specific vs Pooled Toxicity Risk 定义",
    "",
    paste0("生成时间: ", Sys.time()),
    "",
    "## 一、审核结论",
    "1. 现有项目已明确 pooled G>=2 / pooled G>=3 不是单项终点算术相加，这一点在 SOP 正文和 GI briefing 中已成立。",
    "2. 现有项目此前缺少与 pooled 对应的 `specific toxicity risk` 成对定义，容易导致读者只看到 pooled 边界，看不到单项终点的定位。",
    "3. README / QUICK_START 此前也未把该术语边界单独写明，项目说明层存在解释缺口。",
    "",
    "## 二、定义",
    "### 1. Specific toxicity risk",
    "指作者针对某一个明确症状或终点单独报告的风险，如 diarrhea G>=2、proctitis G>=2、bleeding G>=2、flatulence G>=2。",
    "它反映的是单一终点在指定分级阈值下的风险，不能直接代表总体 GI 风险。",
    "",
    "### 2. Pooled toxicity risk",
    "指作者定义的 pooled/composite 终点风险，如 pooled G>=2 或 pooled G>=3。",
    "它反映的是总体 GI 毒性风险，用于描述综合风险水平，不等于多个单项 specific toxicity risk 的算术相加。",
    "",
    "## 三、推荐解释规则",
    "1. 当报告 diarrhea、proctitis、bleeding、flatulence 时，应标注为 specific toxicity risk。",
    "2. 当报告 pooled G>=2 或 pooled G>=3 时，应标注为 pooled/composite toxicity risk。",
    "3. 不应用 pooled 风险替代单项终点解释，也不应用单项终点之和替代 pooled 风险。",
    "4. 对 low/high intensity 情景，应同时交代 EBRT 与 OAR 组成条件。",
    "",
    "## 四、本项目中对应示例",
    "- Specific toxicity risk: Low intensity 下 diarrhea G>=2 5y = 6.9%，proctitis G>=2 5y = 3.9%，bleeding G>=2 5y = 4.1%，flatulence G>=2 5y = 4.6%。",
    "- Pooled toxicity risk: Low intensity 下 pooled G>=2 5y = 17.3%，pooled G>=3 5y = 1.6%。",
    "- High intensity 下同理：specific 终点单列，pooled 终点单列。",
    "",
    "## 五、参考文献",
    "1. Spampinato S, Fokdal LU, Pötter R, et al. Severity and Persistency of Late Gastrointestinal Morbidity in Patients with Locally Advanced Cervical Cancer: An EMBRACE Analysis. Int J Radiat Oncol Biol Phys. 2022;112:178-188.",
    "2. National Cancer Institute. Common Terminology Criteria for Adverse Events (CTCAE) v3.0. Published August 9, 2006.",
    ""
  )

  out <- file.path(output_dir, "EMBRACE_GI_Specific_vs_Pooled_Definition.md")
  writeLines(lines, out, useBytes = TRUE)
  out
}

create_gi_specific_vs_pooled_definition_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_GI_Specific_vs_Pooled_Definition.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_GI_Specific_vs_Pooled_Definition.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE GI Specific vs Pooled Toxicity Risk 定义", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")

  add_block <- function(title, lines) {
    doc <<- officer$body_add_par(doc, title, style = "heading 2")
    for (line in lines) {
      doc <<- officer$body_add_par(doc, line, style = "Normal")
    }
  }

  add_block("一、审核结论", c(
    "1. 现有项目已明确 pooled G>=2 / pooled G>=3 不是单项终点算术相加，这一点在 SOP 正文和 GI briefing 中已成立。",
    "2. 现有项目此前缺少与 pooled 对应的 specific toxicity risk 成对定义，容易导致读者只看到 pooled 边界，看不到单项终点的定位。",
    "3. README / QUICK_START 此前也未把该术语边界单独写明，项目说明层存在解释缺口。"
  ))
  add_block("二、定义", c(
    "1. Specific toxicity risk：作者针对某一个明确症状或终点单独报告的风险，如 diarrhea G>=2、proctitis G>=2、bleeding G>=2、flatulence G>=2。",
    "2. Pooled toxicity risk：作者定义的 pooled/composite 终点风险，如 pooled G>=2 或 pooled G>=3，反映总体 GI 毒性风险，不等于多个单项风险的算术相加。"
  ))
  add_block("三、推荐解释规则", c(
    "1. diarrhea、proctitis、bleeding、flatulence 等单列终点按 specific toxicity risk 解释。",
    "2. pooled G>=2、pooled G>=3 按 pooled/composite toxicity risk 解释。",
    "3. 不用 pooled 风险替代单项终点解释，也不用单项终点之和替代 pooled 风险。",
    "4. low/high intensity 情景需同时交代 EBRT 与 OAR 组成条件。"
  ))
  add_block("四、本项目中对应示例", c(
    "Specific toxicity risk：Low intensity 下 diarrhea G>=2 5y = 6.9%，proctitis G>=2 5y = 3.9%，bleeding G>=2 5y = 4.1%，flatulence G>=2 5y = 4.6%。",
    "Pooled toxicity risk：Low intensity 下 pooled G>=2 5y = 17.3%，pooled G>=3 5y = 1.6%。",
    "High intensity 下同理：specific 终点单列，pooled 终点单列。"
  ))
  add_block("五、参考文献", c(
    "1. Spampinato S, Fokdal LU, Pötter R, et al. Int J Radiat Oncol Biol Phys. 2022;112:178-188.",
    "2. National Cancer Institute. Common Terminology Criteria for Adverse Events (CTCAE) v3.0. Published August 9, 2006."
  ))

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_rectum_briefing_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Rectum_Briefing.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Rectum_Briefing.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Rectum 科室汇报摘要", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "一、核心结论", style = "heading 2")
  for (line in c(
    "1. D2cm3 >=75 Gy 原则上不建议作为常规计划目标。",
    "2. D2cm3 <65 Gy 可作为优选方向，但仍需结合靶区覆盖与其他 OAR 约束综合判断。",
    "3. Rectum 当前最稳妥的主证据是 3 年 KM 和 3 年模型锚点；2-5 年年度表属于数字化附录，不进入主表。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "二、建议在汇报中直接展示的数字", style = "heading 2")
  for (line in c(
    ">=75 Gy 组：3y fistula G>=2 = 12.5%",
    "3y overall rectal morbidity 模型点：60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%",
    "Whole cohort 3y KM：overall rectal morbidity G2-4 = 10.3%，G3-4 = 2.3%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "三、建议科室确认的点", style = "heading 2")
  for (line in c(
    "1. 是否接受将 >=75 Gy 作为常规讨论触发线。",
    "2. 是否将 <65 Gy 明确写为优选方向，而不是硬约束。",
    "3. 是否允许 Rectum 2-5 年数字化结果仅留在附录，不进入主条款。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_rectum_meeting_outline_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Rectum_Meeting_Outline.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Rectum_Meeting_Outline.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Rectum 会议提纲（一页版）", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "1. 会议结论建议", style = "heading 2")
  for (line in c(
    "D2cm3 >=75 Gy 原则上不建议作为常规计划目标。",
    "D2cm3 <65 Gy 可作为优选方向，但不写成硬约束。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "2. 建议直接展示的数字", style = "heading 2")
  for (line in c(
    ">=75 Gy 组：3y fistula G>=2 = 12.5%",
    "3y overall rectal morbidity 模型点：60/65/70/75 Gy -> 6.0/7.9/10.2/13.1%"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "3. 风险边界提醒", style = "heading 2")
  for (line in c(
    "当前主表证据以 3 年 KM 和作者模型锚点为主。",
    "2-5 年数字化结果保留在附录，不直接进入主约束数字。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "4. 需要科室表决的事项", style = "heading 2")
  for (line in c(
    "是否接受将 >=75 Gy 作为科内常规讨论触发线。",
    "是否允许 <65 Gy 仅写成优选方向而非硬约束。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_bladder_briefing_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Bladder_Briefing.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Bladder_Briefing.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Bladder 科室汇报摘要", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "一、核心结论", style = "heading 2")
  for (line in c(
    "1. Bladder D2cm3 可先以 75 Gy 作为参考起点，不建议直接写成绝对硬阈值。",
    "2. 当 Bladder D2cm3 升至 80 Gy 或以上时，建议单独审查 cystitis、bleeding 与 PRO 风险变化。",
    "3. Fistula 在该文中仅报告 grouped crude incidence，未提供 KM；不宜与 4 年 actuarial 风险混写。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "二、建议在汇报中直接展示的数字", style = "heading 2")
  for (line in c(
    "Cystitis G>=2：4y actuarial estimate = 8% at 75 Gy；13% at 80 Gy",
    "Bleeding G>=2：4y actuarial estimate = 1.5% at 75 Gy；7.5% at 90 Gy",
    "Fistula G>=2：grouped crude incidence = 0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)",
    "PRO：very much pain = 5% at 75 Gy, 15% at >85 Gy；very much difficulty voiding = 3% at 75 Gy, 11% at >85 Gy"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "三、建议科室确认的点", style = "heading 2")
  for (line in c(
    "1. 是否接受将 75 Gy 写为参考起点，而不是硬约束。",
    "2. 是否将 80 Gy 作为膀胱单独审查的触发线。",
    "3. 是否同意将 fistula 保留为 grouped crude incidence 描述，不与 cystitis/bleeding 的 4 年 actuarial 风险并列解释。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

create_bladder_meeting_outline_word <- function(output_dir = here::here("output", "tables")) {
  if (!has_officer) {
    return(NULL)
  }

  officer <- asNamespace("officer")
  out <- file.path(output_dir, "EMBRACE_Bladder_Meeting_Outline.docx")
  tmp_out <- file.path(output_dir, "EMBRACE_Bladder_Meeting_Outline.tmp.docx")

  doc <- officer$read_docx()
  doc <- officer$body_add_par(doc, "EMBRACE Bladder 会议提纲（一页版）", style = "heading 1")
  doc <- officer$body_add_par(doc, paste("生成时间：", Sys.time()), style = "Normal")
  doc <- officer$body_add_par(doc, "1. 会议结论建议", style = "heading 2")
  for (line in c(
    "Bladder D2cm3 可先以 75 Gy 作为参考起点，不写成绝对硬阈值。",
    "当 D2cm3 达 80 Gy 或以上时，建议单独审查膀胱相关毒性与 PRO。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "2. 建议直接展示的数字", style = "heading 2")
  for (line in c(
    "Cystitis G>=2：4y = 8% at 75 Gy；13% at 80 Gy",
    "Bleeding G>=2：4y = 1.5% at 75 Gy；7.5% at 90 Gy",
    "Fistula G>=2：0.3% (<80 Gy), 2.0% (80-85 Gy), 1.4% (>85 Gy)，仅为 grouped crude incidence"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "3. 风险边界提醒", style = "heading 2")
  for (line in c(
    "本文对 cystitis 和 bleeding 给的是 4 年 actuarial estimate。",
    "Fistula 因事件稀少未报告 KM，不应与 actuarial 风险混写。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }
  doc <- officer$body_add_par(doc, "4. 需要科室表决的事项", style = "heading 2")
  for (line in c(
    "是否接受将 75 Gy 作为参考起点。",
    "是否接受将 80 Gy 作为单独审查触发线。"
  )) {
    doc <- officer$body_add_par(doc, line, style = "Normal")
  }

  if (file.exists(tmp_out)) unlink(tmp_out)
  print(doc, target = tmp_out)
  if (file.exists(out)) unlink(out)
  file.rename(tmp_out, out)
  out
}

main_generate_clinical_tables <- function() {
  excel_file <- create_clinical_standard_excel()
  word_file <- create_clinical_standard_word()
  markdown_file <- create_sop_core_markdown()
  simplified_word_file <- create_clinical_standard_word_simplified()
  simplified_markdown_file <- create_sop_simplified_markdown()
  gi_briefing_word_file <- create_gi_briefing_word()
  gi_briefing_markdown_file <- create_gi_briefing_markdown()
  gi_meeting_outline_word_file <- create_gi_meeting_outline_word()
  gi_meeting_outline_markdown_file <- create_gi_meeting_outline_markdown()
  vagina_briefing_word_file <- create_vagina_briefing_word()
  vagina_briefing_markdown_file <- create_vagina_briefing_markdown()
  vagina_meeting_outline_word_file <- create_vagina_meeting_outline_word()
  vagina_meeting_outline_markdown_file <- create_vagina_meeting_outline_markdown()
  department_meeting_outline_word_file <- create_department_meeting_outline_word()
  department_meeting_outline_markdown_file <- create_department_meeting_outline_markdown()
  department_briefing_word_file <- create_department_briefing_word()
  department_briefing_markdown_file <- create_department_briefing_markdown()
  gi_specific_vs_pooled_word_file <- create_gi_specific_vs_pooled_definition_word()
  gi_specific_vs_pooled_markdown_file <- create_gi_specific_vs_pooled_definition_markdown()
  rectum_briefing_word_file <- create_rectum_briefing_word()
  rectum_briefing_markdown_file <- create_rectum_briefing_markdown()
  rectum_meeting_outline_word_file <- create_rectum_meeting_outline_word()
  rectum_meeting_outline_markdown_file <- create_rectum_meeting_outline_markdown()
  bladder_briefing_word_file <- create_bladder_briefing_word()
  bladder_briefing_markdown_file <- create_bladder_briefing_markdown()
  bladder_meeting_outline_word_file <- create_bladder_meeting_outline_word()
  bladder_meeting_outline_markdown_file <- create_bladder_meeting_outline_markdown()
  list(
    excel_file = excel_file,
    word_file = word_file,
    markdown_file = markdown_file,
    simplified_word_file = simplified_word_file,
    simplified_markdown_file = simplified_markdown_file,
    gi_briefing_word_file = gi_briefing_word_file,
    gi_briefing_markdown_file = gi_briefing_markdown_file,
    gi_meeting_outline_word_file = gi_meeting_outline_word_file,
    gi_meeting_outline_markdown_file = gi_meeting_outline_markdown_file,
    vagina_briefing_word_file = vagina_briefing_word_file,
    vagina_briefing_markdown_file = vagina_briefing_markdown_file,
    vagina_meeting_outline_word_file = vagina_meeting_outline_word_file,
    vagina_meeting_outline_markdown_file = vagina_meeting_outline_markdown_file,
    department_meeting_outline_word_file = department_meeting_outline_word_file,
    department_meeting_outline_markdown_file = department_meeting_outline_markdown_file,
    department_briefing_word_file = department_briefing_word_file,
    department_briefing_markdown_file = department_briefing_markdown_file,
    gi_specific_vs_pooled_word_file = gi_specific_vs_pooled_word_file,
    gi_specific_vs_pooled_markdown_file = gi_specific_vs_pooled_markdown_file,
    rectum_briefing_word_file = rectum_briefing_word_file,
    rectum_briefing_markdown_file = rectum_briefing_markdown_file,
    rectum_meeting_outline_word_file = rectum_meeting_outline_word_file,
    rectum_meeting_outline_markdown_file = rectum_meeting_outline_markdown_file,
    bladder_briefing_word_file = bladder_briefing_word_file,
    bladder_briefing_markdown_file = bladder_briefing_markdown_file,
    bladder_meeting_outline_word_file = bladder_meeting_outline_word_file,
    bladder_meeting_outline_markdown_file = bladder_meeting_outline_markdown_file
  )
}

if (!interactive()) {
  main_generate_clinical_tables()
}
