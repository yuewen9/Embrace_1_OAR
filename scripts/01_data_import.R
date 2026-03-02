# ==============================================================================
# EMBRACE 器官毒性数据分析 - 数据导入与预处理
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 从EMBRACE研究中导入和预处理直肠、膀胱、阴道、GI四个器官的
#       毒性剂量-效应关系数据
#
# 输入: 手动录入的文献数据 / data/raw/
# 输出: 处理后的数据集 (data/processed/)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. 环境设置与库加载
# ------------------------------------------------------------------------------

# 检查并安装必需的包
required_packages <- c(
  "tidyverse",      # 数据处理核心包
  "readxl",         # Excel文件读取
  "janitor",        # 数据清理
  "stringr",        # 字符串处理
  "lubridate",      # 日期处理
  "here",           # 文件路径管理
  "fs"              # 文件系统操作
)

# 安装缺失的包
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages, repos = "https://cloud.r-project.org/")

# 加载所有必需的包
lapply(required_packages, library, character.only = TRUE)

# 设置项目根目录
here::i_am("scripts/01_data_import.R")

# ------------------------------------------------------------------------------
# 2. 全局参数设置
# ------------------------------------------------------------------------------

# EMBRACE研究文献信息
literature_info <- tibble(
  organ = c("Rectum", "Bladder", "Vagina", "GI"),
  first_author = c("Mazeron", "Spampinato", "Kirchheiner", "Spampinato"),
  year = c(2016, 2021, 2016, 2022),
  journal = c("Radiother Oncol", "Radiother Oncol", "Radiother Oncol", "IJROBP"),
  doi = c(
    "10.1016/j.radonc.2016.06.006",
    "10.1016/j.radonc.2021.01.019",
    "10.1016/j.radonc.2015.12.025",
    "10.1016/j.ijrobp.2021.09.044"
  ),
  pmid = c(27396811, 33545254, 26780997, 34678431),
  max_follow_up_years = c(3, 4, 2, 5),  # 文中明示的最大随访年限
  dose_metric = c("D2cm³", "D2cm³", "RV-RP", "D2cmcm³"),
  grading_system = c("CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0"),
  pro_scale = c(NA, "EORTC CX24", NA, "EORTC QLQ-C30/CX24")
)

# 定义通用参数
GENERAL_PARAMS <- list(
  alpha_beta = 3,              # OAR的α/β比值 (Gy)
  dose_metric = "EQD2",        # 剂量指标类型
  grade_thresholds = c("G≥2", "G≥3", "G≥4"),
  time_points_years = c(2, 3, 4, 5),
  constraint_levels = c("Hard", "Soft")
)

# ------------------------------------------------------------------------------
# 3. 工具函数定义
# ------------------------------------------------------------------------------

#' @title 创建标准的EMBRACE数据框结构
#' @description 创建一个符合EMBRACE数据标准的数据框模板
#' @param organ_name 器官名称
#' @param n_rows 行数
#' @param include_suborgan 是否包含suborgan列（GI数据需要）
#' @return 标准化的空数据框
create_embrace_df <- function(organ_name, n_rows = 1, include_suborgan = FALSE) {

  if (include_suborgan) {
    df <- tibble(
      # 识别信息
      organ = rep(organ_name, n_rows),
      suborgan = rep(NA_character_, n_rows),
      source = rep(NA_character_, n_rows),

      # 剂量信息
      dose_metric = rep(NA_character_, n_rows),
      dose_value_gy = rep(NA_real_, n_rows),
      dose_unit = rep("EQD2", n_rows),

      # 约束层级
      constraint_level = rep(NA_character_, n_rows),
      constraint_type = rep(NA_character_, n_rows),

      # 风险信息
      grade = rep(NA_character_, n_rows),
      endpoint = rep(NA_character_, n_rows),

      # 时间点风险
      risk_2yr = rep(NA_real_, n_rows),
      risk_3yr = rep(NA_real_, n_rows),
      risk_4yr = rep(NA_real_, n_rows),
      risk_5yr = rep(NA_real_, n_rows),

      # 元数据
      definition = rep(NA_character_, n_rows),
      notes = rep(NA_character_, n_rows),
      reference = rep(NA_character_, n_rows)
    )
  } else {
    df <- tibble(
      # 识别信息
      organ = rep(organ_name, n_rows),
      source = rep(NA_character_, n_rows),

      # 剂量信息
      dose_metric = rep(NA_character_, n_rows),
      dose_value_gy = rep(NA_real_, n_rows),
      dose_unit = rep("EQD2", n_rows),

      # 约束层级
      constraint_level = rep(NA_character_, n_rows),
      constraint_type = rep(NA_character_, n_rows),

      # 风险信息
      grade = rep(NA_character_, n_rows),
      endpoint = rep(NA_character_, n_rows),

      # 时间点风险
      risk_2yr = rep(NA_real_, n_rows),
      risk_3yr = rep(NA_real_, n_rows),
      risk_4yr = rep(NA_real_, n_rows),
      risk_5yr = rep(NA_real_, n_rows),

      # 元数据
      definition = rep(NA_character_, n_rows),
      notes = rep(NA_character_, n_rows),
      reference = rep(NA_character_, n_rows)
    )
  }

  return(df)
}

#' @title 解析剂量-风险字符串
#' @description 从形如"D2cm³=75 Gy → G2–4 概率 13.1%"的字符串中提取信息
#' @param dose_string 剂量-风险字符串
#' @return 包含提取信息的列表
parse_dose_risk_string <- function(dose_string) {

  result <- list(
    dose_value = NA_real_,
    volume_metric = NA_character_,
    risk_percent = NA_real_,
    grade = NA_character_
  )

  # 提取剂量值
  dose_match <- str_extract(dose_string, "\\d+(?:\\.\\d+)?\\s*Gy")
  if (!is.na(dose_match)) {
    result$dose_value <- as.numeric(str_extract(dose_match, "\\d+(?:\\.\\d+)?"))
  }

  # 提取体积指标
  if (str_detect(dose_string, "D2cm³")) {
    result$volume_metric <- "D2cm³"
  } else if (str_detect(dose_string, "RV-RP")) {
    result$volume_metric <- "RV-RP"
  }

  # 提取风险百分比
  risk_match <- str_extract(dose_string, "\\d+(?:\\.\\d+)?%")
  if (!is.na(risk_match)) {
    result$risk_percent <- as.numeric(str_extract(risk_match, "\\d+(?:\\.\\d+)?"))
  }

  # 提取分级信息
  if (str_detect(dose_string, "G[23]–4")) {
    result$grade <- str_extract(dose_string, "G[23]–4")
  } else if (str_detect(dose_string, "G≥[23]")) {
    result$grade <- str_extract(dose_string, "G≥[23]")
  }

  return(result)
}

#' @title 标准化器官名称
#' @description 将各种器官名称变体统一为标准名称
#' @param organ_names 器官名称向量
#' @return 标准化的器官名称向量
standardize_organ_names <- function(organ_names) {

  name_mapping <- c(
    "rectum" = "Rectum",
    "Rectal" = "Rectum",
    "rectal" = "Rectum",
    "bladder" = "Bladder",
    "Bladder" = "Bladder",
    "vagina" = "Vagina",
    "vaginal" = "Vagina",
    "Vaginal" = "Vagina",
    "gi" = "GI",
    "GI" = "GI",
    "gastrointestinal" = "GI",
    "Gastrointestinal" = "GI",
    "bowel" = "GI",
    "Bowel" = "GI",
    "intestinal" = "GI",
    "Intestinal" = "GI"
  )

  standardized <- sapply(organ_names, function(x) {
    if (x %in% names(name_mapping)) {
      return(name_mapping[x])
    } else if (x %in% name_mapping) {
      return(x)
    } else {
      return(x)
    }
  }, USE.NAMES = FALSE)

  return(standardized)
}

#' @title 验证数据完整性
#' @description 检查数据集的完整性和一致性
#' @param df 待验证的数据框
#' @param organ 器官名称
#' @return 验证结果列表
validate_data <- function(df, organ = NULL) {

  issues <- list()

  # 检查必需列是否存在
  required_cols <- c("organ", "dose_value_gy", "endpoint")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    issues$missing_columns <- missing_cols
  }

  # 检查剂量值范围
  if ("dose_value_gy" %in% names(df)) {
    invalid_dose <- df$dose_value_gy[df$dose_value_gy < 0 | df$dose_value_gy > 150]
    if (length(invalid_dose) > 0) {
      issues$invalid_dose_values <- invalid_dose
    }
  }

  # 检查风险值范围
  risk_cols <- c("risk_2yr", "risk_3yr", "risk_4yr", "risk_5yr")
  existing_risk_cols <- intersect(risk_cols, names(df))
  for (col in existing_risk_cols) {
    invalid_risk <- df[[col]][df[[col]] < 0 | df[[col]] > 100 & !is.na(df[[col]])]
    if (length(invalid_risk) > 0) {
      issues[[paste0("invalid_", col)]] <- invalid_risk
    }
  }

  # 检查器官一致性
  if (!is.null(organ) && "organ" %in% names(df)) {
    inconsistent <- df$organ[df$organ != organ]
    if (length(inconsistent) > 0) {
      issues$inconsistent_organs <- inconsistent
    }
  }

  # 返回验证结果
  if (length(issues) == 0) {
    return(list(valid = TRUE, issues = NULL))
  } else {
    return(list(valid = FALSE, issues = issues))
  }
}

#' @title 打印数据摘要报告
#' @description 生成数据集的摘要报告
#' @param df 数据框
#' @param title 报告标题
print_data_summary <- function(df, title = "Data Summary") {

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat(title, "\n")
  cat(strrep("=", 80), "\n")

  # 基本统计
  cat(sprintf("总行数: %d\n", nrow(df)))
  cat(sprintf("总列数: %d\n", ncol(df)))

  # 按器官分组统计
  if ("organ" %in% names(df)) {
    cat("\n按器官统计:\n")
    print(df %>%
      group_by(organ) %>%
      summarise(
        n = n(),
        endpoints = n_distinct(endpoint),
        .groups = "drop"
      ))
  }

  # 按终点统计
  if ("endpoint" %in% names(df)) {
    cat("\n毒性终点列表:\n")
    endpoints <- unique(df$endpoint)
    for (ep in endpoints) {
      n <- sum(df$endpoint == ep, na.rm = TRUE)
      cat(sprintf("  - %s: %d 条记录\n", ep, n))
    }
  }

  # 剂量范围
  if ("dose_value_gy" %in% names(df)) {
    cat("\n剂量范围统计 (EQD2):\n")
    dose_summary <- df %>%
      filter(!is.na(dose_value_gy)) %>%
      group_by(organ) %>%
      summarise(
        min = min(dose_value_gy),
        max = max(dose_value_gy),
        median = median(dose_value_gy),
        .groups = "drop"
      )
    print(dose_summary)
  }

  cat(strrep("=", 80), "\n\n")
}

# ------------------------------------------------------------------------------
# 4. 直肠 (Rectum) 数据导入
# ------------------------------------------------------------------------------

#' @title 导入直肠毒性数据 (Mazeron 2016)
#' @description 从Mazeron 2016研究中导入直肠晚期毒性数据
#' @return 直肠毒性数据框
import_rectum_data <- function() {

  cat("\n>>> 导入直肠数据 (Mazeron 2016)\n")

  # 创建基础数据框
  df <- create_embrace_df("Rectum", n_rows = 30)

  # ============================================================================
  # A. Hard约束数据 (D2cm³ >= 75 Gy 不推荐)
  # ============================================================================

  df$organ[1] <- "Rectum"
  df$source[1] <- "Mazeron 2016"
  df$dose_metric[1] <- "D2cm³"
  df$dose_value_gy[1] <- 75
  df$constraint_level[1] <- "Hard"
  df$constraint_type[1] <- "强制避免"
  df$grade[1] <- "G≥2"
  df$endpoint[1] <- "Fistula"
  df$risk_3yr[1] <- 12.5
  df$definition[1] <- "直肠瘘 CTC-AE 3.0; D2cm³≥75Gy组显著高于低剂量组"
  df$notes[1] <- "3年KM actuarial estimate; 对照组0-2.7%"
  df$reference[1] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # ============================================================================
  # B. 优选约束 (D2cm³ < 65 Gy)
  # ============================================================================

  df$organ[2] <- "Rectum"
  df$source[2] <- "Mazeron 2016"
  df$dose_metric[2] <- "D2cm³"
  df$dose_value_gy[2] <- 65
  df$constraint_level[2] <- "Soft"
  df$constraint_type[2] <- "优选"
  df$grade[2] <- "G≥2"
  df$endpoint[2] <- "Proctitis"
  df$risk_3yr[2] <- 2.9  # 约为高剂量组的一半
  df$definition[2] <- "直肠炎 CTCAE 3.0 G≥2"
  df$notes[2] <- "D2cm³<65Gy风险约为D2cm³≥65Gy的一半"
  df$reference[2] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # ============================================================================
  # C. Probit模型数据 (不同剂量点的G2-4概率)
  # ============================================================================

  # D2cm³ = 60 Gy
  df$organ[3] <- "Rectum"
  df$source[3] <- "Mazeron 2016"
  df$dose_metric[3] <- "D2cm³"
  df$dose_value_gy[3] <- 60
  df$constraint_level[3] <- "Model"
  df$constraint_type[3] <- "Probit模型预测"
  df$grade[3] <- "G2–4"
  df$endpoint[3] <- "Overall rectal morbidity"
  df$risk_3yr[3] <- 6.0
  df$definition[3] <- "总直肠毒性 CTCAE 3.0 G2-4"
  df$notes[3] <- "Probit模型预测概率"
  df$reference[3] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # D2cm³ = 65 Gy
  df$organ[4] <- "Rectum"
  df$source[4] <- "Mazeron 2016"
  df$dose_metric[4] <- "D2cm³"
  df$dose_value_gy[4] <- 65
  df$constraint_level[4] <- "Model"
  df$constraint_type[4] <- "Probit模型预测"
  df$grade[4] <- "G2–4"
  df$endpoint[4] <- "Overall rectal morbidity"
  df$risk_3yr[4] <- 7.9
  df$definition[4] <- "总直肠毒性 CTCAE 3.0 G2-4"
  df$notes[4] <- "Probit模型预测概率"
  df$reference[4] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # D2cm³ = 70 Gy
  df$organ[5] <- "Rectum"
  df$source[5] <- "Mazeron 2016"
  df$dose_metric[5] <- "D2cm³"
  df$dose_value_gy[5] <- 70
  df$constraint_level[5] <- "Model"
  df$constraint_type[5] <- "Probit模型预测"
  df$grade[5] <- "G2–4"
  df$endpoint[5] <- "Overall rectal morbidity"
  df$risk_3yr[5] <- 10.2
  df$definition[5] <- "总直肠毒性 CTCAE 3.0 G2-4"
  df$notes[5] <- "Probit模型预测概率"
  df$reference[5] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # D2cm³ = 75 Gy
  df$organ[6] <- "Rectum"
  df$source[6] <- "Mazeron 2016"
  df$dose_metric[6] <- "D2cm³"
  df$dose_value_gy[6] <- 75
  df$constraint_level[6] <- "Model"
  df$constraint_type[6] <- "Probit模型预测"
  df$grade[6] <- "G2–4"
  df$endpoint[6] <- "Overall rectal morbidity"
  df$risk_3yr[6] <- 13.1
  df$definition[6] <- "总直肠毒性 CTCAE 3.0 G2-4"
  df$notes[6] <- "Probit模型预测概率"
  df$reference[6] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # ============================================================================
  # D. 3年KM actuarial数据 (各终点)
  # ============================================================================

  # Overall rectal morbidity G2-4
  df$organ[7] <- "Rectum"
  df$source[7] <- "Mazeron 2016"
  df$dose_metric[7] <- "D2cm³"
  df$dose_value_gy[7] <- NA
  df$constraint_level[7] <- "Observed"
  df$constraint_type[7] <- "KM actuarial"
  df$grade[7] <- "G2–4"
  df$endpoint[7] <- "Overall rectal morbidity"
  df$risk_3yr[7] <- 10.3
  df$definition[7] <- "总直肠毒性 3年KM actuarial estimate"
  df$notes[7] <- "全队列数据"
  df$reference[7] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Overall rectal morbidity G3-4
  df$organ[8] <- "Rectum"
  df$source[8] <- "Mazeron 2016"
  df$dose_metric[8] <- "D2cm³"
  df$dose_value_gy[8] <- NA
  df$constraint_level[8] <- "Observed"
  df$constraint_type[8] <- "KM actuarial"
  df$grade[8] <- "G3–4"
  df$endpoint[8] <- "Overall rectal morbidity"
  df$risk_3yr[8] <- 2.3
  df$definition[8] <- "总直肠毒性 G3-4"
  df$notes[8] <- "全队列3年KM actuarial estimate"
  df$reference[8] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Bleeding G2-4
  df$organ[9] <- "Rectum"
  df$source[9] <- "Mazeron 2016"
  df$dose_metric[9] <- "D2cm³"
  df$dose_value_gy[9] <- NA
  df$constraint_level[9] <- "Observed"
  df$constraint_type[9] <- "KM actuarial"
  df$grade[9] <- "G2–4"
  df$endpoint[9] <- "Bleeding"
  df$risk_3yr[9] <- 5.4
  df$definition[9] <- "直肠出血 G2-4"
  df$notes[9] <- "3年KM actuarial estimate; 早高峰"
  df$reference[9] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Bleeding G3-4
  df$organ[10] <- "Rectum"
  df$source[10] <- "Mazeron 2016"
  df$dose_metric[10] <- "D2cm³"
  df$dose_value_gy[10] <- NA
  df$constraint_level[10] <- "Observed"
  df$constraint_type[10] <- "KM actuarial"
  df$grade[10] <- "G3–4"
  df$endpoint[10] <- "Bleeding"
  df$risk_3yr[10] <- 1.4
  df$definition[10] <- "直肠出血 G3-4"
  df$notes[10] <- "3年KM actuarial estimate"
  df$reference[10] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Proctitis G2-4
  df$organ[11] <- "Rectum"
  df$source[11] <- "Mazeron 2016"
  df$dose_metric[11] <- "D2cm³"
  df$dose_value_gy[11] <- NA
  df$constraint_level[11] <- "Observed"
  df$constraint_type[11] <- "KM actuarial"
  df$grade[11] <- "G2–4"
  df$endpoint[11] <- "Proctitis"
  df$risk_3yr[11] <- 5.8
  df$definition[11] <- "直肠炎 G2-4"
  df$notes[11] <- "3年KM actuarial estimate"
  df$reference[11] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Proctitis G3-4
  df$organ[12] <- "Rectum"
  df$source[12] <- "Mazeron 2016"
  df$dose_metric[12] <- "D2cm³"
  df$dose_value_gy[12] <- NA
  df$constraint_level[12] <- "Observed"
  df$constraint_type[12] <- "KM actuarial"
  df$grade[12] <- "G3–4"
  df$endpoint[12] <- "Proctitis"
  df$risk_3yr[12] <- 0.6
  df$definition[12] <- "直肠炎 G3-4"
  df$notes[12] <- "3年KM actuarial estimate"
  df$reference[12] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Fistula G2-4
  df$organ[13] <- "Rectum"
  df$source[13] <- "Mazeron 2016"
  df$dose_metric[13] <- "D2cm³"
  df$dose_value_gy[13] <- NA
  df$constraint_level[13] <- "Observed"
  df$constraint_type[13] <- "KM actuarial"
  df$grade[13] <- "G2–4"
  df$endpoint[13] <- "Fistula"
  df$risk_3yr[13] <- 1.4
  df$definition[13] <- "直肠瘘 G2-4"
  df$notes[13] <- "3年KM actuarial estimate; 随时间累积"
  df$reference[13] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Fistula G3-4
  df$organ[14] <- "Rectum"
  df$source[14] <- "Mazeron 2016"
  df$dose_metric[14] <- "D2cm³"
  df$dose_value_gy[14] <- NA
  df$constraint_level[14] <- "Observed"
  df$constraint_type[14] <- "KM actuarial"
  df$grade[14] <- "G3–4"
  df$endpoint[14] <- "Fistula"
  df$risk_3yr[14] <- 0.6
  df$definition[14] <- "直肠瘘 G3-4"
  df$notes[14] <- "3年KM actuarial estimate"
  df$reference[14] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Stenosis G2-4
  df$organ[15] <- "Rectum"
  df$source[15] <- "Mazeron 2016"
  df$dose_metric[15] <- "D2cm³"
  df$dose_value_gy[15] <- NA
  df$constraint_level[15] <- "Observed"
  df$constraint_type[15] <- "KM actuarial"
  df$grade[15] <- "G2–4"
  df$endpoint[15] <- "Stenosis"
  df$risk_3yr[15] <- 0.8
  df$definition[15] <- "直肠狭窄 G2-4"
  df$notes[15] <- "3年KM actuarial estimate; 随时间累积"
  df$reference[15] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # ============================================================================
  # E. Prevalence数据 (2年和5年)
  # ============================================================================

  # Bleeding prevalence at 2 years (peak)
  df$organ[16] <- "Rectum"
  df$source[16] <- "Mazeron 2016"
  df$dose_metric[16] <- NA
  df$dose_value_gy[16] <- NA
  df$constraint_level[16] <- "Observed"
  df$constraint_type[16] <- "Prevalence"
  df$grade[16] <- "G≥2"
  df$endpoint[16] <- "Bleeding"
  df$risk_2yr[16] <- 6.5  # 近似值，从图估计峰值
  df$definition[16] <- "直肠出血患病率"
  df$notes[16] <- "Prevalence峰值在2年前后"
  df$reference[16] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # Bleeding prevalence at 5 years
  df$organ[17] <- "Rectum"
  df$source[17] <- "Mazeron 2016"
  df$dose_metric[17] <- NA
  df$dose_value_gy[17] <- NA
  df$constraint_level[17] <- "Observed"
  df$constraint_type[17] <- "Prevalence"
  df$grade[17] <- "G≥2"
  df$endpoint[17] <- "Bleeding"
  df$risk_5yr[17] <- 4.8
  df$definition[17] <- "直肠出血5年患病率"
  df$notes[17] <- "Prevalence数据"
  df$reference[17] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # ============================================================================
  # F. 剂量分层风险数据
  # ============================================================================

  # D2cm³ < 65 Gy vs >= 65 Gy for bleeding
  df$organ[18] <- "Rectum"
  df$source[18] <- "Mazeron 2016"
  df$dose_metric[18] <- "D2cm³"
  df$dose_value_gy[18] <- 65
  df$constraint_level[18] <- "Soft"
  df$constraint_type[18] <- "剂量分层阈值"
  df$grade[18] <- "G≥2"
  df$endpoint[18] <- "Bleeding"
  df$risk_3yr[18] <- NA
  df$definition[18] <- "D2cm³<65Gy比≥65Gy出血风险显著降低"
  df$notes[18] <- "相对风险约为一半"
  df$reference[18] <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  # 验证数据
  validation <- validate_data(df, "Rectum")
  if (!validation$valid) {
    warning("直肠数据验证发现问题:")
    print(validation$issues)
  }

  # 打印摘要
  print_data_summary(df, "直肠数据导入摘要 (Mazeron 2016)")

  return(df)
}

# ------------------------------------------------------------------------------
# 5. 膀胱 (Bladder) 数据导入
# ------------------------------------------------------------------------------

#' @title 导入膀胱毒性数据 (Spampinato 2021)
#' @description 从Spampinato 2021研究中导入膀胱晚期毒性数据
#' @return 膀胱毒性数据框
import_bladder_data <- function() {

  cat("\n>>> 导入膀胱数据 (Spampinato 2021)\n")

  # 创建基础数据框
  df <- create_embrace_df("Bladder", n_rows = 25)

  # ============================================================================
  # A. Soft约束基础数据 (D2cm³ = 75 Gy)
  # ============================================================================

  # Cystitis G≥2 at 75 Gy
  df$organ[1] <- "Bladder"
  df$source[1] <- "Spampinato 2021"
  df$dose_metric[1] <- "D2cm³"
  df$dose_value_gy[1] <- 75
  df$constraint_level[1] <- "Soft"
  df$constraint_type[1] <- "优化目标-参考起点"
  df$grade[1] <- "G≥2"
  df$endpoint[1] <- "Cystitis"
  df$risk_4yr[1] <- 8.0
  df$definition[1] <- "放射性膀胱炎 CTCAE G≥2; 4年actuarial estimate"
  df$notes[1] <- "参考起点剂量"
  df$reference[1] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # ============================================================================
  # B. 剂量递增数据 (80 Gy)
  # ============================================================================

  # Cystitis at 80 Gy
  df$organ[2] <- "Bladder"
  df$source[2] <- "Spampinato 2021"
  df$dose_metric[2] <- "D2cm³"
  df$dose_value_gy[2] <- 80
  df$constraint_level[2] <- "Soft"
  df$constraint_type[2] <- "剂量递增"
  df$grade[2] <- "G≥2"
  df$endpoint[2] <- "Cystitis"
  df$risk_4yr[2] <- 13.0
  df$definition[2] <- "放射性膀胱炎 G≥2; 75→80 Gy风险上升"
  df$notes[2] <- "较75Gy增加约5个百分点"
  df$reference[2] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # ============================================================================
  # C. Bleeding数据 (75 → 90 Gy)
  # ============================================================================

  # Bleeding at 75 Gy
  df$organ[3] <- "Bladder"
  df$source[3] <- "Spampinato 2021"
  df$dose_metric[3] <- "D2cm³"
  df$dose_value_gy[3] <- 75
  df$constraint_level[3] <- "Soft"
  df$constraint_type[3] <- "优化目标"
  df$grade[3] <- "G≥2"
  df$endpoint[3] <- "Bleeding"
  df$risk_4yr[3] <- 1.5
  df$definition[3] <- "膀胱出血 G≥2"
  df$notes[3] <- "4年actuarial estimate"
  df$reference[3] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Bleeding at 90 Gy
  df$organ[4] <- "Bladder"
  df$source[4] <- "Spampinato 2021"
  df$dose_metric[4] <- "D2cm³"
  df$dose_value_gy[4] <- 90
  df$constraint_level[4] <- "Soft"
  df$constraint_type[4] <- "高剂量"
  df$grade[4] <- "G≥2"
  df$endpoint[4] <- "Bleeding"
  df$risk_4yr[4] <- 7.5
  df$definition[4] <- "膀胱出血 G≥2"
  df$notes[4] <- "75→90 Gy风险增加5倍"
  df$reference[4] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # ============================================================================
  # D. Fistula数据 (粗发生率，因事件少)
  # ============================================================================

  # Fistula at D2cm³ < 80 Gy
  df$organ[5] <- "Bladder"
  df$source[5] <- "Spampinato 2021"
  df$dose_metric[5] <- "D2cm³"
  df$dose_value_gy[5] <- 80
  df$constraint_level[5] <- "Soft"
  df$constraint_type[5] <- "Fistula低危"
  df$grade[5] <- "G≥2"
  df$endpoint[5] <- "Fistula"
  df$risk_4yr[5] <- 0.3
  df$definition[5] <- "膀胱瘘 G≥2"
  df$notes[5] <- "Crude incidence; 事件少仅给粗发生率"
  df$reference[5] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Fistula at D2cm³ 80-85 Gy
  df$organ[6] <- "Bladder"
  df$source[6] <- "Spampinato 2021"
  df$dose_metric[6] <- "D2cm³"
  df$dose_value_gy[6] <- 82.5
  df$constraint_level[6] <- "Soft"
  df$constraint_type[6] <- "Fistula中危"
  df$grade[6] <- "G≥2"
  df$endpoint[6] <- "Fistula"
  df$risk_4yr[6] <- 2.0
  df$definition[6] <- "膀胱瘘 G≥2"
  df$notes[6] <- "Crude incidence; 80-85Gy组"
  df$reference[6] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Fistula at D2cm³ > 85 Gy
  df$organ[7] <- "Bladder"
  df$source[7] <- "Spampinato 2021"
  df$dose_metric[7] <- "D2cm³"
  df$dose_value_gy[7] <- 85
  df$constraint_level[7] <- "Soft"
  df$constraint_type[7] <- "Fistula高剂量"
  df$grade[7] <- "G≥2"
  df$endpoint[7] <- "Fistula"
  df$risk_4yr[7] <- 1.4
  df$definition[7] <- "膀胱瘘 G≥2"
  df$notes[7] <- "Crude incidence; >85Gy组"
  df$reference[7] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # ============================================================================
  # E. EORTC PRO数据
  # ============================================================================

  # Pain "very much" at 75 Gy
  df$organ[8] <- "Bladder"
  df$source[8] <- "Spampinato 2021"
  df$dose_metric[8] <- "D2cm³"
  df$dose_value_gy[8] <- 75
  df$constraint_level[8] <- "PRO"
  df$constraint_type[8] <- "患者报告结局"
  df$grade[8] <- "Very much"
  df$endpoint[8] <- "Pain (EORTC CX24)"
  df$risk_4yr[8] <- 5.0
  df$definition[8] <- "排尿痛 EORTC CX24 'very much'"
  df$notes[8] <- "PRO数据; 阈值very much"
  df$reference[8] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Pain "very much" at >85 Gy
  df$organ[9] <- "Bladder"
  df$source[9] <- "Spampinato 2021"
  df$dose_metric[9] <- "D2cm³"
  df$dose_value_gy[9] <- 85
  df$constraint_level[9] <- "PRO"
  df$constraint_type[9] <- "患者报告结局-高剂量"
  df$grade[9] <- "Very much"
  df$endpoint[9] <- "Pain (EORTC CX24)"
  df$risk_4yr[9] <- 15.0
  df$definition[9] <- "排尿痛 EORTC CX24 'very much'"
  df$notes[9] <- "75→>85Gy: 5%→15%"
  df$reference[9] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Difficulty voiding "very much" at 75 Gy
  df$organ[10] <- "Bladder"
  df$source[10] <- "Spampinato 2021"
  df$dose_metric[10] <- "D2cm³"
  df$dose_value_gy[10] <- 75
  df$constraint_level[10] <- "PRO"
  df$constraint_type[10] <- "患者报告结局"
  df$grade[10] <- "Very much"
  df$endpoint[10] <- "Difficulty voiding (EORTC CX24)"
  df$risk_4yr[10] <- 3.0
  df$definition[10] <- "排空困难 EORTC CX24 'very much'"
  df$notes[10] <- "PRO数据"
  df$reference[10] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Difficulty voiding "very much" at >85 Gy
  df$organ[11] <- "Bladder"
  df$source[11] <- "Spampinato 2021"
  df$dose_metric[11] <- "D2cm³"
  df$dose_value_gy[11] <- 85
  df$constraint_level[11] <- "PRO"
  df$constraint_type[11] <- "患者报告结局-高剂量"
  df$grade[11] <- "Very much"
  df$endpoint[11] <- "Difficulty voiding (EORTC CX24)"
  df$risk_4yr[11] <- 11.0
  df$definition[11] <- "排空困难 EORTC CX24 'very much'"
  df$notes[11] <- "75→>85Gy: 3%→11%"
  df$reference[11] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Difficulty voiding ≥"quite a bit" at 75 Gy
  df$organ[12] <- "Bladder"
  df$source[12] <- "Spampinato 2021"
  df$dose_metric[12] <- "D2cm³"
  df$dose_value_gy[12] <- 75
  df$constraint_level[12] <- "PRO"
  df$constraint_type[12] <- "患者报告结局"
  df$grade[12] <- "≥Quite a bit"
  df$endpoint[12] <- "Difficulty voiding (EORTC CX24)"
  df$risk_4yr[12] <- 14.0
  df$definition[12] <- "排空困难 EORTC CX24 ≥'quite a bit'"
  df$notes[12] <- "PRO数据; 较低阈值"
  df$reference[12] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # Difficulty voiding ≥"quite a bit" at >85 Gy
  df$organ[13] <- "Bladder"
  df$source[13] <- "Spampinato 2021"
  df$dose_metric[13] <- "D2cm³"
  df$dose_value_gy[13] <- 85
  df$constraint_level[13] <- "PRO"
  df$constraint_type[13] <- "患者报告结局-高剂量"
  df$grade[13] <- "≥Quite a bit"
  df$endpoint[13] <- "Difficulty voiding (EORTC CX24)"
  df$risk_4yr[13] <- 21.0
  df$definition[13] <- "排空困难 EORTC CX24 ≥'quite a bit'"
  df$notes[13] <- "75→>85Gy: 14%→21%"
  df$reference[13] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # ============================================================================
  # F. 剂量分层汇总
  # ============================================================================

  # D2cm³ < 80 Gy组
  df$organ[14] <- "Bladder"
  df$source[14] <- "Spampinato 2021"
  df$dose_metric[14] <- "D2cm³"
  df$dose_value_gy[14] <- 80
  df$constraint_level[14] <- "Soft"
  df$constraint_type[14] <- "剂量分层"
  df$grade[14] <- "G≥2"
  df$endpoint[14] <- "Any bladder morbidity"
  df$risk_4yr[14] <- NA
  df$definition[14] <- "D2cm³<80Gy组: 相对低风险"
  df$notes[14] <- "建议规划目标"
  df$reference[14] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # D2cm³ 80-85 Gy组
  df$organ[15] <- "Bladder"
  df$source[15] <- "Spampinato 2021"
  df$dose_metric[15] <- "D2cm³"
  df$dose_value_gy[15] <- 82.5
  df$constraint_level[15] <- "Soft"
  df$constraint_type[15] <- "剂量分层-中剂量"
  df$grade[15] <- "G≥2"
  df$endpoint[15] <- "Any bladder morbidity"
  df$risk_4yr[15] <- NA
  df$definition[15] <- "D2cm³ 80-85Gy组: 中等风险"
  df$notes[15] <- "可接受但需权衡"
  df$reference[15] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # D2cm³ > 85 Gy组
  df$organ[16] <- "Bladder"
  df$source[16] <- "Spampinato 2021"
  df$dose_metric[16] <- "D2cm³"
  df$dose_value_gy[16] <- 85
  df$constraint_level[16] <- "Soft"
  df$constraint_type[16] <- "剂量分层-高剂量"
  df$grade[16] <- "G≥2"
  df$endpoint[16] <- "Any bladder morbidity"
  df$risk_4yr[16] <- NA
  df$definition[16] <- "D2cm³>85Gy组: 高风险"
  df$notes[16] <- "尽量避免"
  df$reference[16] <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  # 验证数据
  validation <- validate_data(df, "Bladder")
  if (!validation$valid) {
    warning("膀胱数据验证发现问题:")
    print(validation$issues)
  }

  # 打印摘要
  print_data_summary(df, "膀胱数据导入摘要 (Spampinato 2021)")

  return(df)
}

# ------------------------------------------------------------------------------
# 6. 阴道 (Vagina) 数据导入
# ------------------------------------------------------------------------------

#' @title 导入阴道毒性数据 (Kirchheiner 2016)
#' @description 从Kirchheiner 2016研究中导入阴道晚期毒性数据
#' @return 阴道毒性数据框
import_vagina_data <- function() {

  cat("\n>>> 导入阴道数据 (Kirchheiner 2016)\n")

  # 创建基础数据框
  df <- create_embrace_df("Vagina", n_rows = 15)

  # ============================================================================
  # A. Soft约束 - RV-RP参考点数据
  # ============================================================================

  # RV-RP ≤ 65 Gy (推荐planning aim)
  df$organ[1] <- "Vagina"
  df$source[1] <- "Kirchheiner 2016"
  df$dose_metric[1] <- "RV-RP"
  df$dose_value_gy[1] <- 65
  df$constraint_level[1] <- "Soft"
  df$constraint_type[1] <- "规划目标"
  df$grade[1] <- "G≥2"
  df$endpoint[1] <- "Stenosis"
  df$risk_2yr[1] <- 21.0
  df$definition[1] <- "阴道狭窄 CTCAE v3.0 G≥2; RV-RP=直肠阴道参考点"
  df$notes[1] <- "作者建议planning aim; 模型预测65Gy→20%风险"
  df$reference[1] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # ============================================================================
  # B. 模型预测数据 (不同RV-RP剂量点)
  # ============================================================================

  # RV-RP = 55 Gy
  df$organ[2] <- "Vagina"
  df$source[2] <- "Kirchheiner 2016"
  df$dose_metric[2] <- "RV-RP"
  df$dose_value_gy[2] <- 55
  df$constraint_level[2] <- "Model"
  df$constraint_type[2] <- "模型预测-优选"
  df$grade[2] <- "G≥2"
  df$endpoint[2] <- "Stenosis"
  df$risk_2yr[2] <- 16.0
  df$definition[2] <- "阴道狭窄 G≥2模型预测概率"
  df$notes[2] <- "风险告知: 16%"
  df$reference[2] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # RV-RP = 65 Gy
  df$organ[3] <- "Vagina"
  df$source[3] <- "Kirchheiner 2016"
  df$dose_metric[3] <- "RV-RP"
  df$dose_value_gy[3] <- 65
  df$constraint_level[3] <- "Model"
  df$constraint_type[3] <- "模型预测"
  df$grade[3] <- "G≥2"
  df$endpoint[3] <- "Stenosis"
  df$risk_2yr[3] <- 20.0
  df$definition[3] <- "阴道狭窄 G≥2模型预测概率"
  df$notes[3] <- "风险告知: 20%"
  df$reference[3] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # RV-RP = 75 Gy
  df$organ[4] <- "Vagina"
  df$source[4] <- "Kirchheiner 2016"
  df$dose_metric[4] <- "RV-RP"
  df$dose_value_gy[4] <- 75
  df$constraint_level[4] <- "Model"
  df$constraint_type[4] <- "模型预测-高剂量"
  df$grade[4] <- "G≥2"
  df$endpoint[4] <- "Stenosis"
  df$risk_2yr[4] <- 27.0
  df$definition[4] <- "阴道狭窄 G≥2模型预测概率"
  df$notes[4] <- "风险告知: 27%"
  df$reference[4] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # RV-RP = 85 Gy
  df$organ[5] <- "Vagina"
  df$source[5] <- "Kirchheiner 2016"
  df$dose_metric[5] <- "RV-RP"
  df$dose_value_gy[5] <- 85
  df$constraint_level[5] <- "Model"
  df$constraint_type[5] <- "模型预测-高剂量"
  df$grade[5] <- "G≥2"
  df$endpoint[5] <- "Stenosis"
  df$risk_2yr[5] <- 34.0
  df$definition[5] <- "阴道狭窄 G≥2模型预测概率"
  df$notes[5] <- "风险告知: 34%"
  df$reference[5] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # RV-RP = 95 Gy
  df$organ[6] <- "Vagina"
  df$source[6] <- "Kirchheiner 2016"
  df$dose_metric[6] <- "RV-RP"
  df$dose_value_gy[6] <- 95
  df$constraint_level[6] <- "Model"
  df$constraint_type[6] <- "模型预测-极高剂量"
  df$grade[6] <- "G≥2"
  df$endpoint[6] <- "Stenosis"
  df$risk_2yr[6] <- 43.0
  df$definition[6] <- "阴道狭窄 G≥2模型预测概率"
  df$notes[6] <- "风险告知: 43%"
  df$reference[6] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # ============================================================================
  # C. 2年KM actuarial数据
  # ============================================================================

  # 2年actuarial estimate (全队列)
  df$organ[7] <- "Vagina"
  df$source[7] <- "Kirchheiner 2016"
  df$dose_metric[7] <- NA
  df$dose_value_gy[7] <- NA
  df$constraint_level[7] <- "Observed"
  df$constraint_type[7] <- "KM actuarial"
  df$grade[7] <- "G≥2"
  df$endpoint[7] <- "Stenosis"
  df$risk_2yr[7] <- 21.0
  df$definition[7] <- "阴道狭窄 G≥2; 2年KM actuarial estimate"
  df$notes[7] <- "全队列数据"
  df$reference[7] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # ============================================================================
  # D. 分级定义
  # ============================================================================

  # CTCAE分级说明
  df$organ[8] <- "Vagina"
  df$source[8] <- "Kirchheiner 2016"
  df$dose_metric[8] <- NA
  df$dose_value_gy[8] <- NA
  df$constraint_level[8] <- "Definition"
  df$constraint_type[8] <- "分级说明"
  df$grade[8] <- "G1"
  df$endpoint[8] <- "Stenosis"
  df$definition[8] <- "G1: 不影响功能"
  df$notes[8] <- "CTCAE v3.0定义"
  df$reference[8] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  df$organ[9] <- "Vagina"
  df$source[9] <- "Kirchheiner 2016"
  df$dose_metric[9] <- NA
  df$dose_value_gy[9] <- NA
  df$constraint_level[9] <- "Definition"
  df$constraint_type[9] <- "分级说明"
  df$grade[9] <- "G2"
  df$endpoint[9] <- "Stenosis"
  df$definition[9] <- "G2: 影响功能"
  df$notes[9] <- "CTCAE v3.0定义"
  df$reference[9] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  df$organ[10] <- "Vagina"
  df$source[10] <- "Kirchheiner 2016"
  df$dose_metric[10] <- NA
  df$dose_value_gy[10] <- NA
  df$constraint_level[10] <- "Definition"
  df$constraint_type[10] <- "分级说明"
  df$grade[10] <- "G3"
  df$endpoint[10] <- "Stenosis"
  df$definition[10] <- "G3: 完全闭锁且不可手术纠正"
  df$notes[10] <- "CTCAE v3.0定义; 队列中G3约1%"
  df$reference[10] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # ============================================================================
  # E. 剂量分层建议
  # ============================================================================

  # 优选目标: RV-RP ≤ 65 Gy
  df$organ[11] <- "Vagina"
  df$source[11] <- "Kirchheiner 2016"
  df$dose_metric[11] <- "RV-RP"
  df$dose_value_gy[11] <- 65
  df$constraint_level[11] <- "Soft"
  df$constraint_type[11] <- "优选目标"
  df$grade[11] <- "G≥2"
  df$endpoint[11] <- "Stenosis"
  df$risk_2yr[11] <- 20.0
  df$definition[11] <- "阴道狭窄风险控制目标"
  df$notes[11] <- "作者建议planning aim; 平衡肿瘤控制与毒性"
  df$reference[11] <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  # 验证数据
  validation <- validate_data(df, "Vagina")
  if (!validation$valid) {
    warning("阴道数据验证发现问题:")
    print(validation$issues)
  }

  # 打印摘要
  print_data_summary(df, "阴道数据导入摘要 (Kirchheiner 2016)")

  return(df)
}

# ------------------------------------------------------------------------------
# 7. 胃肠道 (GI) 数据导入
# ------------------------------------------------------------------------------

#' @title 导入胃肠道毒性数据 (Spampinato 2022)
#' @description 从Spampinato 2022研究中导入GI晚期毒性数据
#' @return GI毒性数据框
import_gi_data <- function() {

  cat("\n>>> 导入GI数据 (Spampinato 2022)\n")

  # 创建基础数据框 (GI数据需要suborgan列)
  df <- create_embrace_df("GI", n_rows = 40, include_suborgan = TRUE)

  # ============================================================================
  # A. Low intensity情景 (Table 4)
  # ============================================================================

  # Anus/rectum - Low intensity - G≥3
  df$organ[1] <- "GI"
  df$suborgan[1] <- "Anus/rectum"
  df$source[1] <- "Spampinato 2022"
  df$dose_metric[1] <- "Mixed"
  df$constraint_level[1] <- "Hard"
  df$constraint_type[1] <- "Low intensity"
  df$grade[1] <- "G≥3"
  df$endpoint[1] <- "Pooled G≥3"
  df$risk_5yr[1] <- 1.6
  df$definition[1] <- "5年预测风险 G≥3 (部位汇总)"
  df$notes[1] <- "EBRT 45Gy; Rectum D2cm³=60Gy; Bowel D2cm³=50Gy"
  df$reference[1] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - Low intensity - G≥2 (症状级)
  df$organ[2] <- "GI"
  df$suborgan[2] <- "Anus/rectum"
  df$source[2] <- "Spampinato 2022"
  df$dose_metric[2] <- "Mixed"
  df$constraint_level[2] <- "Soft"
  df$constraint_type[2] <- "Low intensity"
  df$grade[2] <- "G≥2"
  df$endpoint[2] <- "Diarrhea"
  df$risk_5yr[2] <- 6.9
  df$definition[2] <- "腹泻 G≥2"
  df$notes[2] <- "症状级终点"
  df$reference[2] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - Low intensity - G≥2 Proctitis
  df$organ[3] <- "GI"
  df$suborgan[3] <- "Anus/rectum"
  df$source[3] <- "Spampinato 2022"
  df$dose_metric[3] <- "Mixed"
  df$constraint_level[3] <- "Soft"
  df$constraint_type[3] <- "Low intensity"
  df$grade[3] <- "G≥2"
  df$endpoint[3] <- "Proctitis"
  df$risk_5yr[3] <- 3.9
  df$definition[3] <- "直肠炎 G≥2"
  df$notes[3] <- "症状级终点"
  df$reference[3] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - Low intensity - G≥2 Bleeding
  df$organ[4] <- "GI"
  df$suborgan[4] <- "Anus/rectum"
  df$source[4] <- "Spampinato 2022"
  df$dose_metric[4] <- "Mixed"
  df$constraint_level[4] <- "Soft"
  df$constraint_type[4] <- "Low intensity"
  df$grade[4] <- "G≥2"
  df$endpoint[4] <- "Bleeding"
  df$risk_5yr[4] <- 4.1
  df$definition[4] <- "出血 G≥2"
  df$notes[4] <- "症状级终点"
  df$reference[4] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - Low intensity - G≥2 Flatulence
  df$organ[5] <- "GI"
  df$suborgan[5] <- "Anus/rectum"
  df$source[5] <- "Spampinato 2022"
  df$dose_metric[5] <- "Mixed"
  df$constraint_level[5] <- "Soft"
  df$constraint_type[5] <- "Low intensity"
  df$grade[5] <- "G≥2"
  df$endpoint[5] <- "Flatulence"
  df$risk_5yr[5] <- 4.6
  df$definition[5] <- "排气增多 G≥2"
  df$notes[5] <- "症状级终点"
  df$reference[5] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - Low intensity - Pooled G≥2
  df$organ[6] <- "GI"
  df$suborgan[6] <- "Anus/rectum"
  df$source[6] <- "Spampinato 2022"
  df$dose_metric[6] <- "Mixed"
  df$constraint_level[6] <- "Soft"
  df$constraint_type[6] <- "Low intensity"
  df$grade[6] <- "G≥2"
  df$endpoint[6] <- "Pooled G≥2"
  df$risk_5yr[6] <- 17.3
  df$definition[6] <- "汇总G≥2风险"
  df$notes[6] <- "症状级汇总"
  df$reference[6] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # ============================================================================
  # B. High intensity情景 (Table 4)
  # ============================================================================

  # Anus/rectum - High intensity - G≥3
  df$organ[7] <- "GI"
  df$suborgan[7] <- "Anus/rectum"
  df$source[7] <- "Spampinato 2022"
  df$dose_metric[7] <- "Mixed"
  df$constraint_level[7] <- "Soft"
  df$constraint_type[7] <- "High intensity"
  df$grade[7] <- "G≥3"
  df$endpoint[7] <- "Pooled G≥3"
  df$risk_5yr[7] <- 10.1
  df$definition[7] <- "5年预测风险 G≥3 (部位汇总)"
  df$notes[7] <- "EBRT 50Gy; Rectum D2cm³=70Gy; Bowel D2cm³=70Gy"
  df$reference[7] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - High intensity - G≥2 Diarrhea
  df$organ[8] <- "GI"
  df$suborgan[8] <- "Anus/rectum"
  df$source[8] <- "Spampinato 2022"
  df$dose_metric[8] <- "Mixed"
  df$constraint_level[8] <- "Soft"
  df$constraint_type[8] <- "High intensity"
  df$grade[8] <- "G≥2"
  df$endpoint[8] <- "Diarrhea"
  df$risk_5yr[8] <- 20.2
  df$definition[8] <- "腹泻 G≥2"
  df$notes[8] <- "症状级终点"
  df$reference[8] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - High intensity - G≥2 Proctitis
  df$organ[9] <- "GI"
  df$suborgan[9] <- "Anus/rectum"
  df$source[9] <- "Spampinato 2022"
  df$dose_metric[9] <- "Mixed"
  df$constraint_level[9] <- "Soft"
  df$constraint_type[9] <- "High intensity"
  df$grade[9] <- "G≥2"
  df$endpoint[9] <- "Proctitis"
  df$risk_5yr[9] <- 8.0
  df$definition[9] <- "直肠炎 G≥2"
  df$notes[9] <- "症状级终点"
  df$reference[9] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - High intensity - G≥2 Bleeding
  df$organ[10] <- "GI"
  df$suborgan[10] <- "Anus/rectum"
  df$source[10] <- "Spampinato 2022"
  df$dose_metric[10] <- "Mixed"
  df$constraint_level[10] <- "Soft"
  df$constraint_type[10] <- "High intensity"
  df$grade[10] <- "G≥2"
  df$endpoint[10] <- "Bleeding"
  df$risk_5yr[10] <- 8.6
  df$definition[10] <- "出血 G≥2"
  df$notes[10] <- "症状级终点"
  df$reference[10] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Anus/rectum - High intensity - Pooled G≥2
  df$organ[11] <- "GI"
  df$suborgan[11] <- "Anus/rectum"
  df$source[11] <- "Spampinato 2022"
  df$dose_metric[11] <- "Mixed"
  df$constraint_level[11] <- "Soft"
  df$constraint_type[11] <- "High intensity"
  df$grade[11] <- "G≥2"
  df$endpoint[11] <- "Pooled G≥2"
  df$risk_5yr[11] <- 28.0
  df$definition[11] <- "汇总G≥2风险"
  df$notes[11] <- "症状级汇总"
  df$reference[11] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # ============================================================================
  # C. Sigmoid数据
  # ============================================================================

  # Sigmoid - LN阴性 - Low intensity
  df$organ[12] <- "GI"
  df$suborgan[12] <- "Sigmoid"
  df$source[12] <- "Spampinato 2022"
  df$dose_metric[12] <- "Mixed"
  df$constraint_level[12] <- "Soft"
  df$constraint_type[12] <- "Low intensity"
  df$grade[12] <- "G≥3"
  df$endpoint[12] <- "Sigmoid G≥3"
  df$risk_5yr[12] <- 1.0
  df$definition[12] <- "乙状结肠G≥3风险"
  df$notes[12] <- "LN阴性"
  df$reference[12] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Sigmoid - LN阳性 - High intensity
  df$organ[13] <- "GI"
  df$suborgan[13] <- "Sigmoid"
  df$source[13] <- "Spampinato 2022"
  df$dose_metric[13] <- "Mixed"
  df$constraint_level[13] <- "Soft"
  df$constraint_type[13] <- "High intensity"
  df$grade[13] <- "G≥3"
  df$endpoint[13] <- "Sigmoid G≥3"
  df$risk_5yr[13] <- 2.9
  df$definition[13] <- "乙状结肠G≥3风险"
  df$notes[13] <- "LN阳性"
  df$reference[13] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # ============================================================================
  # D. Colon数据
  # ============================================================================

  # Colon - LN阴性 - Low intensity
  df$organ[14] <- "GI"
  df$suborgan[14] <- "Colon"
  df$source[14] <- "Spampinato 2022"
  df$dose_metric[14] <- "Mixed"
  df$constraint_level[14] <- "Soft"
  df$constraint_type[14] <- "Low intensity"
  df$grade[14] <- "G≥3"
  df$endpoint[14] <- "Colon G≥3"
  df$risk_5yr[14] <- 0.5
  df$definition[14] <- "结肠G≥3风险"
  df$notes[14] <- "LN阴性"
  df$reference[14] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Colon - LN阳性 - High intensity
  df$organ[15] <- "GI"
  df$suborgan[15] <- "Colon"
  df$source[15] <- "Spampinato 2022"
  df$dose_metric[15] <- "Mixed"
  df$constraint_level[15] <- "Soft"
  df$constraint_type[15] <- "High intensity"
  df$grade[15] <- "G≥3"
  df$endpoint[15] <- "Colon G≥3"
  df$risk_5yr[15] <- 2.9
  df$definition[15] <- "结肠G≥3风险"
  df$notes[15] <- "LN阳性"
  df$reference[15] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # ============================================================================
  # E. 汇总数据
  # ============================================================================

  # Pooled G≥3 - LN阴性
  df$organ[16] <- "GI"
  df$suborgan[16] <- "All"
  df$source[16] <- "Spampinato 2022"
  df$dose_metric[16] <- "Mixed"
  df$constraint_level[16] <- "Soft"
  df$constraint_type[16] <- "Low intensity"
  df$grade[16] <- "G≥3"
  df$endpoint[16] <- "Pooled G≥3"
  df$risk_5yr[16] <- 3.2
  df$definition[16] <- "汇总G≥3风险"
  df$notes[16] <- "LN阴性"
  df$reference[16] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Pooled G≥3 - LN阳性
  df$organ[17] <- "GI"
  df$suborgan[17] <- "All"
  df$source[17] <- "Spampinato 2022"
  df$dose_metric[17] <- "Mixed"
  df$constraint_level[17] <- "Soft"
  df$constraint_type[17] <- "High intensity"
  df$grade[17] <- "G≥3"
  df$endpoint[17] <- "Pooled G≥3"
  df$risk_5yr[17] <- 9.0
  df$definition[17] <- "汇总G≥3风险"
  df$notes[17] <- "LN阳性"
  df$reference[17] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Pooled G≥3 - LN阳性 High intensity
  df$organ[18] <- "GI"
  df$suborgan[18] <- "All"
  df$source[18] <- "Spampinato 2022"
  df$dose_metric[18] <- "Mixed"
  df$constraint_level[18] <- "Soft"
  df$constraint_type[18] <- "Very high intensity"
  df$grade[18] <- "G≥3"
  df$endpoint[18] <- "Pooled G≥3"
  df$risk_5yr[18] <- 15.7
  df$definition[18] <- "汇总G≥3风险"
  df$notes[18] <- "LN阳性 高强度"
  df$reference[18] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Pooled G≥2 - LN阴性
  df$organ[19] <- "GI"
  df$suborgan[19] <- "All"
  df$source[19] <- "Spampinato 2022"
  df$dose_metric[19] <- "Mixed"
  df$constraint_level[19] <- "Soft"
  df$constraint_type[19] <- "Low intensity"
  df$grade[19] <- "G≥2"
  df$endpoint[19] <- "Pooled G≥2"
  df$risk_5yr[19] <- 17.3
  df$definition[19] <- "汇总G≥2风险"
  df$notes[19] <- "LN阴性"
  df$reference[19] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # Pooled G≥2 - LN阳性
  df$organ[20] <- "GI"
  df$suborgan[20] <- "All"
  df$source[20] <- "Spampinato 2022"
  df$dose_metric[20] <- "Mixed"
  df$constraint_level[20] <- "Soft"
  df$constraint_type[20] <- "High intensity"
  df$grade[20] <- "G≥2"
  df$endpoint[20] <- "Pooled G≥2"
  df$risk_5yr[20] <- 28.0
  df$definition[20] <- "汇总G≥2风险"
  df$notes[20] <- "LN阳性"
  df$reference[20] <- "Spampinato S, et al. IJROBP. 2022; Table 4"

  # ============================================================================
  # F. Bleeding剂量分层数据
  # ============================================================================

  # G≥2 Bleeding - <65 Gy
  df$organ[21] <- "GI"
  df$suborgan[21] <- "Anus/rectum"
  df$source[21] <- "Spampinato 2022"
  df$dose_metric[21] <- "D2cm³"
  df$dose_value_gy[21] <- 65
  df$constraint_level[21] <- "Soft"
  df$constraint_type[21] <- "Low dose"
  df$grade[21] <- "G≥2"
  df$endpoint[21] <- "Bleeding"
  df$risk_5yr[21] <- 5.0
  df$definition[21] <- "出血 G≥2"
  df$notes[21] <- "Rectum D2cm³<65Gy"
  df$reference[21] <- "Spampinato S, et al. IJROBP. 2022"

  # G≥2 Bleeding - >70 Gy
  df$organ[22] <- "GI"
  df$suborgan[22] <- "Anus/rectum"
  df$source[22] <- "Spampinato 2022"
  df$dose_metric[22] <- "D2cm³"
  df$dose_value_gy[22] <- 70
  df$constraint_level[22] <- "Soft"
  df$constraint_type[22] <- "High dose"
  df$grade[22] <- "G≥2"
  df$endpoint[22] <- "Bleeding"
  df$risk_5yr[22] <- 16.0
  df$definition[22] <- "出血 G≥2"
  df$notes[22] <- "Rectum D2cm³>70Gy; 5年KM"
  df$reference[22] <- "Spampinato S, et al. IJROBP. 2022"

  # 验证数据
  validation <- validate_data(df, "GI")
  if (!validation$valid) {
    warning("GI数据验证发现问题:")
    print(validation$issues)
  }

  # 打印摘要
  print_data_summary(df, "GI数据导入摘要 (Spampinato 2022)")

  return(df)
}

# ------------------------------------------------------------------------------
# 8. 主函数 - 执行所有数据导入
# ------------------------------------------------------------------------------

#' @title 执行所有器官数据导入
#' @description 导入所有四个器官的EMBRACE研究数据
#' @return 包含所有器官数据的列表
main_import_all <- function() {

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat("EMBRACE 器官毒性数据导入", "\n")
  cat(strrep("=", 80), "\n")

  # 导入各器官数据
  rectum_df <- import_rectum_data()
  bladder_df <- import_bladder_data()
  vagina_df <- import_vagina_data()
  gi_df <- import_gi_data()

  # 合并所有数据
  all_data <- bind_rows(rectum_df, bladder_df, vagina_df, gi_df)

  # 清理数据
  all_data <- all_data %>%
    mutate(
      organ = standardize_organ_names(organ),
      across(where(is.character), ~na_if(., ""))  # 仅对字符列应用na_if
    )

  # 打印总体摘要
  print_data_summary(all_data, "所有器官数据导入汇总")

  # 返回结果
  result <- list(
    rectum = rectum_df,
    bladder = bladder_df,
    vagina = vagina_df,
    gi = gi_df,
    all = all_data,
    literature = literature_info
  )

  cat("\n>>> 数据导入完成!\n")

  return(result)
}

# ------------------------------------------------------------------------------
# 9. 数据导出函数
# ------------------------------------------------------------------------------

#' @title 保存导入的数据
#' @description 将导入的数据保存为RDS和CSV格式
#' @param imported_data 导入的数据列表
#' @param output_dir 输出目录
save_imported_data <- function(imported_data, output_dir = here::here("data", "processed")) {

  # 确保输出目录存在
  fs::dir_create(output_dir, recurse = TRUE)

  cat("\n>>> 保存数据到:", output_dir, "\n")

  # 保存RDS格式
  saveRDS(imported_data, file.path(output_dir, "embrace_all_data.rds"))
  cat("  - embrace_all_data.rds\n")

  # 保存各器官数据为CSV
  for (organ in names(imported_data)[names(imported_data) != "literature"]) {
    df <- imported_data[[organ]]
    if (is.data.frame(df)) {
      filename <- file.path(output_dir, paste0("embrace_", tolower(organ), ".csv"))
      write_csv(df, filename)
      cat("  - embrace_", tolower(organ), ".csv\n", sep = "")
    }
  }

  # 保存文献信息
  write_csv(imported_data$literature, file.path(output_dir, "literature_info.csv"))
  cat("  - literature_info.csv\n")

  cat("\n>>> 数据保存完成!\n")
}

# ------------------------------------------------------------------------------
# 10. 脚本执行入口
# ------------------------------------------------------------------------------

# 如果直接运行此脚本，执行数据导入
if (!interactive()) {
  # 执行导入
  imported_data <- main_import_all()

  # 保存数据
  save_imported_data(imported_data)

  cat("\n脚本执行完成。\n")
}

# ------------------------------------------------------------------------------
# End of Script
# ------------------------------------------------------------------------------
