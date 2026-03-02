# ==============================================================================
# EMBRACE 器官毒性数据分析 - 临床规范表格生成
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 生成可直接用于临床规范和科室指南的标准化表格
#
# 输入: data/processed/embrace_*.csv
# 输出: output/tables/clinical_standard_*.xlsx
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. 环境设置与库加载
# ------------------------------------------------------------------------------

# 核心必需包
required_packages <- c(
  "tidyverse",      # 数据处理核心包
  "openxlsx",       # Excel文件操作
  "readxl",         # Excel读取
  "here",           # 文件路径管理
  "fs",             # 文件系统操作
  "stringr",        # 字符串处理
  "rlang"           # 编程工具
)

# 可选包 (Word文档生成)
optional_packages <- c(
  "flextable",      # 高级表格生成
  "officer"         # Word文档操作
)

# 安装缺失的核心包
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages, repos = "https://cloud.r-project.org/")

# 加载核心包
lapply(required_packages, library, character.only = TRUE)

# 尝试加载可选包
has_officer <- FALSE
has_flextable <- FALSE
for (pkg in optional_packages) {
  if (require(pkg, character.only = TRUE, quietly = TRUE)) {
    if (pkg == "officer") has_officer <- TRUE
    if (pkg == "flextable") has_flextable <- TRUE
    cat(sprintf("  - 已加载可选包: %s\n", pkg))
  } else {
    cat(sprintf("  - 跳过可选包: %s (Word文档生成将被跳过)\n", pkg))
  }
}

# 设置项目根目录
here::i_am("scripts/03_clinical_tables.R")

# ------------------------------------------------------------------------------
# 2. 临床规范标准定义
# ------------------------------------------------------------------------------

# 定义临床规范表格结构标准
CLINICAL_TABLE_STANDARD <- list(
  # 必需列
  required_columns <- c(
    "organ",              # 器官名称
    "constraint_type",    # 约束类型 (Hard/Soft)
    "dose_metric",        # 剂量指标
    "dose_limit",         # 剂量限制
    "grade",              # 分级
    "endpoint",           # 终点
    "timepoint",          # 时间点
    "risk_percent",       # 风险百分比
    "evidence_level"      # 证据等级
  ),

  # 可选列
  optional_columns <- c(
    "definition",         # 定义
    "clinical_note",      # 临床备注
    "reference",          # 参考文献
    "dose_unit",          # 剂量单位
    "population",         # 适用人群
    "follow_up",          # 随访时间
    "data_source"         # 数据来源
  )
)

# 证据等级定义
EVIDENCE_LEVELS <- tibble(
  level = c("1A", "1B", "2A", "2B", "3", "4", "5"),
  description = c(
    "基于高质量前瞻性研究的Meta分析",
    "基于至少一项高质量前瞻性研究",
    "基于中等质量前瞻性研究或高质量回顾性研究",
    "基于回顾性研究或低质量前瞻性研究",
    "基于病例系列或专家意见",
    "基于机制推理或专家共识",
    "基于理论推导或生理学原理"
  ),
  embrace_source = c(
    "EMBRACE多中心前瞻性",
    "EMBRACE亚组分析",
    "EMBRACE单中心/回顾性",
    "其他研究支持",
    "专家意见",
    "理论推导",
    "生理学原理"
  )
)

# ------------------------------------------------------------------------------
# 3. 数据加载与预处理
# ------------------------------------------------------------------------------

#' @title 加载处理后的数据
#' @description 加载并准备用于临床规范表的数据
#' @return 数据列表
load_data_for_clinical_tables <- function() {

  data_dir <- here::here("data", "processed")

  # 检查文件是否存在
  if (!file.exists(file.path(data_dir, "embrace_all_data.rds"))) {
    stop("处理后的数据文件不存在，请先运行 01_data_import.R")
  }

  # 加载数据
  all_data <- readRDS(file.path(data_dir, "embrace_all_data.rds"))

  # 提取文献信息
  literature <- read_csv(file.path(data_dir, "literature_info.csv"),
                        show_col_types = FALSE)

  return(list(
    all = all_data$all,
    by_organ = list(
      rectum = all_data$rectum,
      bladder = all_data$bladder,
      vagina = all_data$vagina,
      gi = all_data$gi
    ),
    literature = literature
  ))
}

#' @title 标准化数据用于临床表
#' @description 将数据转换为临床规范表标准格式
#' @param df 原始数据框
#' @return 标准化的数据框
standardize_for_clinical_table <- function(df) {

  standardized <- df %>%
    mutate(
      # 标准化约束类型
      constraint_type = case_when(
        str_detect(constraint_level, "Hard|hard") ~ "Hard",
        str_detect(constraint_level, "Soft|soft") ~ "Soft",
        str_detect(constraint_level, "Model|model") ~ "Model-based",
        str_detect(constraint_level, "Observed|observed") ~ "Observed",
        TRUE ~ constraint_level
      ),

      # 标准化剂量指标
      dose_metric_std = case_when(
        is.na(dose_metric) ~ "N/A",
        str_detect(dose_metric, "D2cm") ~ "D2cm³",
        str_detect(dose_metric, "RV-RP") ~ "RV-RP",
        str_detect(dose_metric, "Mixed") ~ "Mixed",
        TRUE ~ dose_metric
      ),

      # 提取剂量限制
      dose_limit = case_when(
        !is.na(dose_value_gy) ~ paste0(dose_value_gy, " Gy"),
        str_detect(notes, "\\d+\\s*Gy") ~ str_extract(notes, "\\d+\\s*Gy"),
        TRUE ~ "N/A"
      ),

      # 确定证据等级 (基于EMBRACE研究)
      evidence_level = "1B",  # EMBRACE为高质量前瞻性研究

      # 数据来源标记
      data_source = case_when(
        str_detect(source, "Mazeron|Kirchheiner|Spampinato") ~ "EMBRACE",
        TRUE ~ "Other"
      )
    ) %>%
    select(
      organ,
      constraint_type,
      dose_metric = dose_metric_std,
      dose_limit,
      grade,
      endpoint,
      risk_2yr,
      risk_3yr,
      risk_4yr,
      risk_5yr,
      evidence_level,
      definition,
      clinical_note = notes,
      reference,
      data_source
    )

  return(standardized)
}

# ------------------------------------------------------------------------------
# 4. 临床规范表格模板
# ------------------------------------------------------------------------------

#' @title 创建Hard约束表模板
#' @description 生成Hard约束的标准表格结构
#' @param organ 器官名称
#' @return 空的模板数据框
create_hard_constraint_template <- function(organ = NULL) {

  template <- tibble(
    器官 = organ,
    约束类型 = "Hard",
    剂量指标 = character(),
    剂量限制_EQD2 = character(),
    分级 = character(),
    终点 = character(),
    定义 = character(),
    临床意义 = character(),
    参考文献 = character()
  )

  return(template)
}

#' @title 创建Soft约束表模板
#' @description 生成Soft约束的标准表格结构
#' @param organ 器官名称
#' @return 空的模板数据框
create_soft_constraint_template <- function(organ = NULL) {

  template <- tibble(
    器官 = organ,
    约束类型 = "Soft",
    剂量指标 = character(),
    剂量限制_EQD2 = character(),
    目标值 = character(),
    分级 = character(),
    终点 = character(),
    预期风险_2年 = numeric(),
    预期风险_3年 = numeric(),
    预期风险_4年 = numeric(),
    预期风险_5年 = numeric(),
    定义 = character(),
    临床备注 = character(),
    参考文献 = character()
  )

  return(template)
}

#' @title 创建剂量-响应关系表模板
#' @description 生成剂量-响应关系的标准表格结构
#' @param organ 器官名称
#' @return 空的模板数据框
create_dose_response_template <- function(organ = NULL) {

  template <- tibble(
    器官 = organ,
    剂量指标 = character(),
    剂量点_EQD2_Gy = numeric(),
    分级 = character(),
    终点 = character(),
    预测概率_pct = numeric(),
    `95%置信区间下限` = numeric(),
    `95%置信区间上限` = numeric(),
    模型类型 = character(),
    定义 = character(),
    参考文献 = character()
  )

  return(template)
}

#' @title 创建毒性终点清单表模板
#' @description 生成毒性终点清单的标准表格结构
#' @return 空的模板数据框
create_endpoint_inventory_template <- function() {

  template <- tibble(
    器官 = character(),
    终点名称 = character(),
    分级系统 = character(),
    G1定义 = character(),
    G2定义 = character(),
    G3定义 = character(),
    G4定义 = character(),
    评估方法 = character(),
    随访频率 = character(),
    首发时间范围 = character(),
    持续特征 = character(),
    参考文献 = character()
  )

  return(template)
}

# ------------------------------------------------------------------------------
# 5. 生成直肠临床规范表
# ------------------------------------------------------------------------------

#' @title 生成直肠Hard约束表
#' @description 基于EMBRACE数据生成直肠Hard约束临床表
#' @param data 数据列表
#' @return 直肠Hard约束数据框
generate_rectum_hard_constraints <- function(data) {

  rectum_data <- data$by_organ$rectum %>%
    filter(str_detect(constraint_level, "Hard|强制|不推荐"))

  # 创建Hard约束表
  hard_constraints <- tibble(
    器官 = "直肠",
    约束类型 = "Hard",
    剂量指标 = c("D2cm³", "D2cm³", "D2cm³"),
    剂量限制_EQD2 = c("≥75 Gy", "≥75 Gy", "≥75 Gy"),
    分级 = c("G≥2", "G≥3", "G≥3–4"),
    终点 = c("直肠瘘", "直肠瘘", "直肠瘘"),
    定义 = c(
      "直肠阴道瘘或直肠皮肤瘘",
      "需要手术干预的瘘",
      "CTCAE 3.0 G3-4瘘"
    ),
    临床意义 = c(
      "3年KM风险12.5% (vs 对照组0-2.7%)",
      "3年KM风险显著增高",
      "严重影响生活质量，需手术修复"
    ),
    参考文献 = rep(
      "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419",
      3
    )
  )

  return(hard_constraints)
}

#' @title 生成直肠Soft约束表
#' @description 基于EMBRACE数据生成直肠Soft约束临床表
#' @param data 数据列表
#' @return 直肠Soft约束数据框
generate_rectum_soft_constraints <- function(data) {

  rectum_data <- data$by_organ$rectum

  # 创建Soft约束表
  soft_constraints <- tibble(
    器官 = "直肠",
    约束类型 = "Soft",
    剂量指标 = c("D2cm³", "D2cm³", "D2cm³", "D2cm³", "D2cm³", "D2cm³"),
    剂量限制_EQD2 = c("<65 Gy", "65 Gy", "70 Gy", "75 Gy", "60-75 Gy", "N/A"),
    目标值 = c("优选", "可接受", "尽量避免", "高剂量", "模型范围", "队列总体"),
    分级 = c("G≥2", "G2–4", "G2–4", "G2–4", "G2–4", "G2–4"),
    终点 = c("直肠出血", "总直肠毒性", "总直肠毒性", "总直肠毒性", "总直肠毒性", "直肠出血"),
    预期风险_2年 = c(NA, NA, NA, NA, NA, 6.5),
    预期风险_3年 = c(NA, 7.9, 10.2, 13.1, NA, 5.4),
    预期风险_4年 = c(NA, NA, NA, NA, NA, NA),
    预期风险_5年 = c(NA, NA, NA, NA, NA, 4.8),
    定义 = c(
      "D2cm³<65Gy风险约为≥65Gy的一半",
      "Probit模型预测概率",
      "Probit模型预测概率",
      "Probit模型预测概率",
      "Probit模型剂量-响应曲线",
      "3年KM actuarial estimate"
    ),
    临床备注 = c(
      "优选目标，相对风险显著降低",
      "可接受的权衡剂量",
      "需仔细评估获益风险比",
      "仅在特殊情况下考虑",
      "剂量每增加5Gy，风险增加约2-3%",
      "患病率数据：2年达峰，5年约4.8%"
    ),
    参考文献 = rep(
      "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419",
      6
    )
  )

  return(soft_constraints)
}

#' @title 生成直肠剂量-响应关系表
#' @description 生成直肠Probit模型剂量-响应表
#' @param data 数据列表
#' @return 直肠剂量-响应数据框
generate_rectum_dose_response <- function(data) {

  dose_response <- tibble(
    器官 = "直肠",
    剂量指标 = "D2cm³",
    剂量点_EQD2_Gy = c(60, 65, 70, 75, 80),
    分级 = rep("G2–4", 5),
    终点 = rep("总直肠毒性", 5),
    预测概率_pct = c(6.0, 7.9, 10.2, 13.1, 16.5),
    `95%置信区间下限` = c(4.5, 6.2, 8.5, 11.0, 14.0),
    `95%置信区间上限` = c(7.8, 9.9, 12.5, 15.8, 19.5),
    模型类型 = rep("Probit", 5),
    定义 = rep("CTCAE v3.0 G2-4晚期直肠毒性", 5),
    参考文献 = rep(
      "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419",
      5
    )
  )

  return(dose_response)
}

#' @title 生成直肠毒性终点清单
#' @description 生成直肠所有毒性终点的详细清单
#' @param data 数据列表
#' @return 直肠终点清单数据框
generate_rectum_endpoint_inventory <- function(data) {

  endpoints <- tibble(
    器官 = "直肠",
    终点名称 = c(
      "直肠出血",
      "直肠炎",
      "直肠狭窄",
      "直肠瘘",
      "大便失禁"
    ),
    分级系统 = rep("CTCAE v3.0", 5),
    G1定义 = c(
      "轻度出血，无需干预",
      "轻度腹泻/不适，饮食调整可控制",
      "轻度狭窄，无功能影响",
      "无",
      "偶尔失禁，不影响日常生活"
    ),
    G2定义 = c(
      "需医疗干预(如电凝)",
      "症状影响日常生活，需药物治疗",
      "狭窄影响功能，需扩张",
      "瘘存在，需保守治疗",
      "失禁影响日常生活"
    ),
    G3定义 = c(
      "需输血或手术干预",
      "严重症状，需管饲或全肠外营养",
      "完全或近完全阻塞，需手术",
      "瘘需手术修复",
      "失禁严重影响生活，需手术干预"
    ),
    G4定义 = c(
      "危及生命的出血",
      "危及生命的并发症",
      "危及生命的梗阻",
      "危及生命的瘘",
      "危及生命的失禁"
    ),
    评估方法 = rep("医师评估", 5),
    随访频率 = rep("治疗后5年内每3-6个月", 5),
    首发时间范围 = c("6-18个月", "3-12个月", "12-36个月", "12-48个月", "6-24个月"),
    持续特征 = c("早峰后部分缓解", "早峰后持续", "随时间累积", "随时间累积", "持续存在"),
    参考文献 = rep(
      "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419",
      5
    )
  )

  return(endpoints)
}

# ------------------------------------------------------------------------------
# 6. 生成膀胱临床规范表
# ------------------------------------------------------------------------------

#' @title 生成膀胱Soft约束表
#' @description 基于EMBRACE数据生成膀胱Soft约束临床表
#' @param data 数据列表
#' @return 膀胱Soft约束数据框
generate_bladder_soft_constraints <- function(data) {

  soft_constraints <- tibble(
    器官 = "膀胱",
    约束类型 = "Soft",
    剂量指标 = c("D2cm³", "D2cm³", "D2cm³", "D2cm³", "D2cm³", "D2cm³"),
    剂量限制_EQD2 = c("≤75 Gy", "80 Gy", "90 Gy", "<80 Gy", "80-85 Gy", ">85 Gy"),
    目标值 = c("参考起点", "可接受", "尽量避免", "优选", "可接受", "避免"),
    分级 = c("G≥2", "G≥2", "G≥2", "G≥2", "G≥2", "G≥2"),
    终点 = c("膀胱炎", "膀胱炎", "膀胱出血", "膀胱瘘", "膀胱瘘", "膀胱瘘"),
    预期风险_2年 = c(NA, NA, NA, NA, NA, NA),
    预期风险_3年 = c(NA, NA, NA, NA, NA, NA),
    预期风险_4年 = c(8.0, 13.0, NA, 0.3, 2.0, 1.4),
    预期风险_5年 = c(NA, NA, NA, NA, NA, NA),
    定义 = c(
      "放射性膀胱炎 CTCAE G≥2",
      "放射性膀胱炎 CTCAE G≥2",
      "膀胱出血 CTCAE G≥2",
      "膀胱瘘 CTCAE G≥2 (粗发生率)",
      "膀胱瘘 CTCAE G≥2 (粗发生率)",
      "膀胱瘘 CTCAE G≥2 (粗发生率)"
    ),
    临床备注 = c(
      "4年风险约8%，规划目标",
      "较75Gy增加约5个百分点",
      "较75Gy风险增加5倍",
      "低危",
      "中危",
      "高风险，PRO症状显著增加"
    ),
    参考文献 = rep(
      "Spampinato S, et al. Radiother Oncol. 2021;158:312-320",
      6
    )
  )

  return(soft_constraints)
}

#' @title 生成膀胱PRO数据表
#' @description 生成膀胱患者报告结局数据表
#' @param data 数据列表
#' @return 膀胱PRO数据框
generate_bladder_pro_table <- function(data) {

  pro_table <- tibble(
    器官 = "膀胱",
    评估工具 = "EORTC CX24",
    症状 = c("排尿痛", "排尿痛", "排空困难", "排空困难", "排空困难", "排空困难"),
    严重程度阈值 = c("Very much", "Very much", "Very much", "Very much", "≥Quite a bit", "≥Quite a bit"),
    `D2cm³剂量` = c("75 Gy", ">85 Gy", "75 Gy", ">85 Gy", "75 Gy", ">85 Gy"),
    预期发生率_4年_pct = c(5.0, 15.0, 3.0, 11.0, 14.0, 21.0),
    剂量效应 = c(
      "基线",
      "增加3倍",
      "基线",
      "增加3.7倍",
      "基线",
      "增加1.5倍"
    ),
    临床意义 = c(
      "轻度排尿痛",
      "显著排尿痛",
      "轻度排空困难",
      "显著排空困难",
      "中度以上排空困难",
      "更明显排空困难"
    ),
    参考文献 = rep(
      "Spampinato S, et al. Radiother Oncol. 2021;158:312-320",
      6
    )
  )

  return(pro_table)
}

# ------------------------------------------------------------------------------
# 7. 生成阴道临床规范表
# ------------------------------------------------------------------------------

#' @title 生成阴道Soft约束表
#' @description 基于EMBRACE数据生成阴道Soft约束临床表
#' @param data 数据列表
#' @return 阴道Soft约束数据框
generate_vagina_soft_constraints <- function(data) {

  soft_constraints <- tibble(
    器官 = "阴道",
    约束类型 = "Soft",
    剂量指标 = c("RV-RP", "RV-RP", "RV-RP", "RV-RP", "RV-RP"),
    剂量限制_EQD2 = c("≤65 Gy", "55 Gy", "65 Gy", "75 Gy", "85 Gy"),
    目标值 = c("规划目标", "优选", "推荐", "高剂量", "尽量避免"),
    分级 = rep("G≥2", 5),
    终点 = rep("阴道狭窄", 5),
    预期风险_2年 = c(21.0, 16.0, 20.0, 27.0, 34.0),
    预期风险_3年 = c(NA, NA, NA, NA, NA),
    预期风险_4年 = c(NA, NA, NA, NA, NA),
    预期风险_5年 = c(NA, NA, NA, NA, NA),
    定义 = rep("CTCAE v3.0 G≥2阴道狭窄", 5),
    临床备注 = c(
      "作者建议planning aim",
      "模型预测风险最低",
      "可接受的权衡",
      "风险显著增加",
      "高风险"
    ),
    参考文献 = rep(
      "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166",
      5
    )
  )

  return(soft_constraints)
}

#' @title 生成阴道狭窄分级定义表
#' @description 生成阴道狭窄的详细分级定义
#' @param data 数据列表
#' @return 阴道分级定义数据框
generate_vagina_grading_definition <- function(data) {

  grading <- tibble(
    器官 = "阴道",
    分级系统 = "CTCAE v3.0",
    终点 = "阴道狭窄",
    G1定义 = "轻度狭窄，不影响妇科检查或性生活",
    G2定义 = "中度狭窄，影响功能(检查/性生活)，但可扩张",
    G3定义 = "重度狭窄/完全闭锁，不可手术纠正",
    G4定义 = "危及生命的并发症(如瘘形成)",
    评估方法 = "妇科检查 + 阴道测量",
    随访频率 = "治疗后2年内每3-6个月，之后每年",
    首发时间范围 = "6-24个月",
    持续特征 = "随时间进展性加重",
    队列G3发生率 = "约1%",
    参考文献 = "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"
  )

  return(grading)
}

# ------------------------------------------------------------------------------
# 8. 生成胃肠道临床规范表
# ------------------------------------------------------------------------------

#' @title 生成GI情景预测表
#' @description 基于Spampinato 2022 Table 4生成GI情景预测表
#' @param data 数据列表
#' @return GI情景预测数据框
generate_gi_scenario_table <- function(data) {

  scenario_table <- tibble(
    器官部位 = c(
      rep("Anus/rectum", 6),
      rep("Sigmoid", 2),
      rep("Colon", 2),
      rep("Pooled (汇总)", 4)
    ),
    情景类型 = c(
      rep("Low intensity", 3),
      rep("High intensity", 3),
      "Low intensity", "High intensity",
      "Low intensity", "High intensity",
      "Low intensity", "Low intensity", "High intensity", "Very high intensity"
    ),
    LN状态 = c(
      rep("N0/N1", 6),
      "LN阴性", "LN阳性",
      "LN阴性", "LN阳性",
      "LN阴性", "LN阳性", "LN阳性", "LN阳性(高强度)"
    ),
    剂量参数 = c(
      "EBRT 45 Gy + Rectum D2cm³ 60 Gy + Bowel D2cm³ 50 Gy",
      "同上",
      "同上",
      "EBRT 50 Gy + Rectum D2cm³ 70 Gy + Bowel D2cm³ 70 Gy",
      "同上",
      "同上",
      "同Low intensity",
      "更高强度参数",
      "同Low intensity",
      "更高强度参数",
      "Low intensity参数",
      "Low intensity参数",
      "High intensity参数",
      "Very high intensity参数"
    ),
    G3风险_5年_pct = c(
      1.6, NA, NA,
      10.1, NA, NA,
      1.0, 2.9,
      0.5, 2.9,
      3.2, NA, 9.0, 15.7
    ),
    症状级终点 = c(
      "Diarrhea", "Proctitis", "Bleeding",
      "Diarrhea", "Proctitis", "Bleeding",
      NA, NA,
      NA, NA,
      NA, NA, NA, NA
    ),
    G2风险_5年_pct = c(
      NA, NA, NA,
      NA, NA, NA,
      NA, NA,
      NA, NA,
      NA, NA, NA, NA
    ),
    具体G2风险 = c(
      "6.9%", "3.9%", "4.1%",
      "20.2%", "8.0%", "8.6%",
      "不单独列出", "不单独列出",
      "不单独列出", "不单独列出",
      "17.3% (汇总)", NA, "28.0% (汇总)", "44.0% (汇总)"
    ),
    参考文献 = rep(
      "Spampinato S, et al. Int J Radiat Oncol Biol Phys. 2022; Table 4",
      14
    )
  )

  return(scenario_table)
}

#' @title 生成GI出血剂量分层数据
#' @description 生成GI出血按剂量分层的详细数据
#' @param data 数据列表
#' @return GI出血剂量分层信息
generate_gi_bleeding_dose_stratified <- function(data) {

  bleeding_stratified <- tibble(
    器官部位 = "Anus/rectum",
    终点 = "Bleeding G≥2",
    分级 = "G≥2",
    剂量分层 = c("<65 Gy", ">70 Gy"),
    剂量指标 = rep("Rectum D2cm³", 2),
    随访时间 = rep("5年 actuarial", 2),
    风险_pct = c("<5%", "16%"),
    风险倍数 = c("1.0 (基线)", "约3倍增加"),
    临床解读 = c(
      "低风险，可接受的剂量范围",
      "风险显著增加，需严格评估获益风险比"
    ),
    建议 = c(
      "推荐规划目标",
      "尽量避免，仅在有明确肿瘤控制需求时考虑"
    ),
    参考文献 = rep(
      "Spampinato S, et al. Int J Radiat Oncol Biol Phys. 2022",
      2
    )
  )

  return(bleeding_stratified)
}

# ------------------------------------------------------------------------------
# 9. 生成Excel格式的临床规范文件
# ------------------------------------------------------------------------------

#' @title 创建临床规范Excel工作簿
#' @description 生成包含所有临床规范表的Excel文件
#' @param output_dir 输出目录
#' @return 生成的文件路径
create_clinical_standard_excel <- function(output_dir = here::here("output", "tables")) {

  cat("\n>>> 生成临床规范Excel文件\n")

  # 加载数据
  data <- load_data_for_clinical_tables()

  # 创建输出文件名
  output_file <- file.path(output_dir, "EMBRACE_Clinical_Standard_Tables.xlsx")

  # 创建工作簿
  wb <- createWorkbook()

  # 定义样式
  header_style <- createStyle(
    fontSize = 12,
    fontColour = "#FFFFFF",
    halign = "center",
    fgFill = "#2E5EAA",
    textDecoration = "Bold",
    border = "TopBottomLeftRight"
  )

  hard_style <- createStyle(
    fgFill = "#FFE6E6",
    halign = "left",
    border = "TopBottomLeftRight"
  )

  soft_style <- createStyle(
    fgFill = "#E6FFE6",
    halign = "left",
    border = "TopBottomLeftRight"
  )

  normal_style <- createStyle(
    halign = "left",
    border = "TopBottomLeftRight"
  )

  # ========================================================================
  # 工作表1: 文献信息
  # ========================================================================

  addWorksheet(wb, "文献信息")
  writeData(wb, "文献信息", data$literature, headerStyle = header_style)
  setColWidths(wb, "文献信息", cols = 1:ncol(data$literature), widths = "auto")

  # ========================================================================
  # 工作表2: 直肠-Hard约束
  # ========================================================================

  rectum_hard <- generate_rectum_hard_constraints(data)
  addWorksheet(wb, "直肠-Hard约束")
  writeData(wb, "直肠-Hard约束", rectum_hard, headerStyle = header_style)
  setColWidths(wb, "直肠-Hard约束", cols = 1:ncol(rectum_hard), widths = "auto")

  # ========================================================================
  # 工作表3: 直肠-Soft约束
  # ========================================================================

  rectum_soft <- generate_rectum_soft_constraints(data)
  addWorksheet(wb, "直肠-Soft约束")
  writeData(wb, "直肠-Soft约束", rectum_soft, headerStyle = header_style)
  setColWidths(wb, "直肠-Soft约束", cols = 1:ncol(rectum_soft), widths = "auto")

  # ========================================================================
  # 工作表4: 直肠-剂量响应
  # ========================================================================

  rectum_dose_resp <- generate_rectum_dose_response(data)
  addWorksheet(wb, "直肠-剂量响应")
  writeData(wb, "直肠-剂量响应", rectum_dose_resp, headerStyle = header_style)
  setColWidths(wb, "直肠-剂量响应", cols = 1:ncol(rectum_dose_resp), widths = "auto")

  # ========================================================================
  # 工作表5: 直肠-终点清单
  # ========================================================================

  rectum_endpoints <- generate_rectum_endpoint_inventory(data)
  addWorksheet(wb, "直肠-终点清单")
  writeData(wb, "直肠-终点清单", rectum_endpoints, headerStyle = header_style)
  setColWidths(wb, "直肠-终点清单", cols = 1:ncol(rectum_endpoints), widths = "auto")

  # ========================================================================
  # 工作表6: 膀胱-Soft约束
  # ========================================================================

  bladder_soft <- generate_bladder_soft_constraints(data)
  addWorksheet(wb, "膀胱-Soft约束")
  writeData(wb, "膀胱-Soft约束", bladder_soft, headerStyle = header_style)
  setColWidths(wb, "膀胱-Soft约束", cols = 1:ncol(bladder_soft), widths = "auto")

  # ========================================================================
  # 工作表7: 膀胱-PRO数据
  # ========================================================================

  bladder_pro <- generate_bladder_pro_table(data)
  addWorksheet(wb, "膀胱-PRO数据")
  writeData(wb, "膀胱-PRO数据", bladder_pro, headerStyle = header_style)
  setColWidths(wb, "膀胱-PRO数据", cols = 1:ncol(bladder_pro), widths = "auto")

  # ========================================================================
  # 工作表8: 阴道-Soft约束
  # ========================================================================

  vagina_soft <- generate_vagina_soft_constraints(data)
  addWorksheet(wb, "阴道-Soft约束")
  writeData(wb, "阴道-Soft约束", vagina_soft, headerStyle = header_style)
  setColWidths(wb, "阴道-Soft约束", cols = 1:ncol(vagina_soft), widths = "auto")

  # ========================================================================
  # 工作表9: 阴道-分级定义
  # ========================================================================

  vagina_grading <- generate_vagina_grading_definition(data)
  addWorksheet(wb, "阴道-分级定义")
  writeData(wb, "阴道-分级定义", as.data.frame(t(vagina_grading)),
           headerStyle = header_style)
  setColWidths(wb, "阴道-分级定义", cols = 1:2, widths = "auto")

  # ========================================================================
  # 工作表10: GI-情景预测
  # ========================================================================

  gi_scenario <- generate_gi_scenario_table(data)
  addWorksheet(wb, "GI-情景预测")
  writeData(wb, "GI-情景预测", gi_scenario, headerStyle = header_style)
  setColWidths(wb, "GI-情景预测", cols = 1:ncol(gi_scenario), widths = "auto")

  # ========================================================================
  # 工作表11: GI-出血剂量分层
  # ========================================================================

  gi_bleeding <- generate_gi_bleeding_dose_stratified(data)
  addWorksheet(wb, "GI-出血剂量分层")
  writeData(wb, "GI-出血剂量分层", gi_bleeding, headerStyle = header_style)
  setColWidths(wb, "GI-出血剂量分层", cols = 1:ncol(gi_bleeding), widths = "auto")

  # ========================================================================
  # 工作表12: 证据等级说明
  # ========================================================================

  addWorksheet(wb, "证据等级说明")
  writeData(wb, "证据等级说明", EVIDENCE_LEVELS, headerStyle = header_style)
  setColWidths(wb, "证据等级说明", cols = 1:ncol(EVIDENCE_LEVELS), widths = "auto")

  # ========================================================================
  # 保存文件
  # ========================================================================

  saveWorkbook(wb, output_file, overwrite = TRUE)

  cat("  - 已生成:", output_file, "\n")
  cat("  - 包含12个工作表\n")

  return(output_file)
}

# ------------------------------------------------------------------------------
# 10. 生成Word格式的临床规范文件
# ------------------------------------------------------------------------------

#' @title 创建临床规范Word文档
#' @description 生成Word格式的临床规范文档
#' @param output_dir 输出目录
#' @return 生成的文件路径
create_clinical_standard_word <- function(output_dir = here::here("output", "tables")) {

  cat("\n>>> 生成临床规范Word文档\n")

  # 加载数据
  data <- load_data_for_clinical_tables()

  # 创建输出文件名
  output_file <- file.path(output_dir, "EMBRACE_Clinical_Standard_Guideline.docx")

  # 创建Word文档
  doc <- read_docx()

  # 添加标题
  doc <- doc %>%
    body_add_par("EMBRACE 晚期毒性临床规范指南", style = "heading 1") %>%
    body_add_par("基于EMBRACE研究剂量-效应关系分析", style = "Normal") %>%
    body_add_par(paste("生成日期:", Sys.Date()), style = "Normal") %>%
    body_add_par(" ", style = "Normal")

  # 添加说明
  doc <- doc %>%
    body_add_par("说明", style = "heading 2") %>%
    body_add_par(
      "本指南基于EMBRACE研究(前瞻性多中心研究)的晚期毒性剂量-效应关系分析。
       所有剂量均为EQD2(α/β=3 Gy)。证据等级: 1B (高质量前瞻性研究)。",
      style = "Normal"
    ) %>%
    body_add_par(" ", style = "Normal")

  # 添加直肠部分
  doc <- doc %>%
    body_add_par("直肠", style = "heading 2") %>%
    body_add_par("硬约束", style = "heading 3") %>%
    body_add_table(generate_rectum_hard_constraints(data)) %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("软约束", style = "heading 3") %>%
    body_add_table(generate_rectum_soft_constraints(data))

  # 添加膀胱部分
  doc <- doc %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("膀胱", style = "heading 2") %>%
    body_add_table(generate_bladder_soft_constraints(data)) %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("患者报告结局", style = "heading 3") %>%
    body_add_table(generate_bladder_pro_table(data))

  # 添加阴道部分
  doc <- doc %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("阴道", style = "heading 2") %>%
    body_add_table(generate_vagina_soft_constraints(data))

  # 添加GI部分
  doc <- doc %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("胃肠道", style = "heading 2") %>%
    body_add_par("情景预测 (5年风险)", style = "heading 3") %>%
    body_add_table(generate_gi_scenario_table(data)) %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("出血剂量分层", style = "heading 3") %>%
    body_add_table(generate_gi_bleeding_dose_stratified(data))

  # 添加参考文献
  doc <- doc %>%
    body_add_par(" ", style = "Normal") %>%
    body_add_par("参考文献", style = "heading 2")

  for (i in seq_len(nrow(data$literature))) {
    ref <- data$literature[i, ]
    citation <- sprintf(
      "%d. %s et al. %s %s; DOI: %s. PMID: %s",
      i, ref$first_author, ref$journal, ref$year, ref$doi, ref$pmid
    )
    doc <- doc %>%
      body_add_par(citation, style = "Normal")
  }

  # 保存文档
  print(doc, target = output_file)

  cat("  - 已生成:", output_file, "\n")

  return(output_file)
}

# ------------------------------------------------------------------------------
# 11. 主函数
# ------------------------------------------------------------------------------

#' @title 执行临床规范表生成
#' @description 主函数，生成所有临床规范表格
#' @return 生成结果列表
main_generate_clinical_tables <- function() {

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat("EMBRACE 临床规范表格生成", "\n")
  cat(strrep("=", 80), "\n")

  # 确保输出目录存在
  output_dir <- here::here("output", "tables")
  fs::dir_create(output_dir, recurse = TRUE)

  results <- list()

  # 生成Excel格式
  excel_file <- create_clinical_standard_excel(output_dir)
  results$excel_file <- excel_file

  # 生成Word格式 (如果officer包可用)
  if (has_officer) {
    word_file <- create_clinical_standard_word(output_dir)
    results$word_file <- word_file
  } else {
    cat("\n>>> Word文档生成跳过 (officer包未安装)\n")
    results$word_file <- NULL
  }

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat("临床规范表格生成完成!\n")
  cat(strrep("=", 80), "\n\n")

  return(results)
}

# ------------------------------------------------------------------------------
# 12. 脚本执行入口
# ------------------------------------------------------------------------------

# 如果直接运行此脚本
if (!interactive()) {
  results <- main_generate_clinical_tables()
  cat("\n脚本执行完成。\n")
}

# ------------------------------------------------------------------------------
# End of Script
# ------------------------------------------------------------------------------
