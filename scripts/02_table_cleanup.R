# ==============================================================================
# EMBRACE 器官毒性数据分析 - 表格清理与美化
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 清理和美化EMBRACE研究数据表格，生成多种格式的输出
#
# 输入: data/processed/embrace_*.csv
# 输出: output/tables/ (美化后的表格)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. 环境设置与库加载
# ------------------------------------------------------------------------------

# 检查并安装必需的包
required_packages <- c(
  "tidyverse",      # 数据处理核心包
  "knitr",          # 表格格式化
  "kableExtra",     # 高级表格美化
  "gt",             # gt表格包
  "readxl",         # Excel文件读取
  "writexl",        # Excel文件写入
  "here",           # 文件路径管理
  "fs",             # 文件系统操作
  "stringr"         # 字符串处理
)

# 可选包 (flextable - 需要系统库支持)
optional_packages <- c("flextable")

# 安装缺失的包
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages, repos = "https://cloud.r-project.org/")

# 加载所有必需的包
lapply(required_packages, library, character.only = TRUE)

# 尝试加载可选包
for (pkg in optional_packages) {
  if (require(pkg, character.only = TRUE, quietly = TRUE)) {
    message("已加载可选包: ", pkg)
  } else {
    message("可选包 ", pkg, " 未安装，将跳过相关功能")
  }
}

# 设置项目根目录
here::i_am("scripts/02_table_cleanup.R")

# ------------------------------------------------------------------------------
# 2. 全局配置与样式定义
# ------------------------------------------------------------------------------

# 定义表格主题颜色
TABLE_THEME <- list(
  header_fill = "#2E5EAA",           # 表头背景色
  header_text = "#FFFFFF",           # 表头文字色
  odd_row_fill = "#F8F9FA",          # 奇数行背景色
  even_row_fill = "#FFFFFF",         # 偶数行背景色
  hard_constraint = "#DC3545",       # Hard约束颜色
  soft_constraint = "#28A745",       # Soft约束颜色
  model_constraint = "#17A2B8",      # 模型预测颜色
  observed_color = "#6C757D"         # 观察数据颜色
)

# 定义中文术语映射
TERM_MAPPING <- tibble(
  english = c(
    "Rectum", "Bladder", "Vagina", "GI",
    "Hard", "Soft", "Model", "Observed",
    "D2cm³", "RV-RP", "EQD2",
    "Fistula", "Stenosis", "Bleeding", "Proctitis", "Cystitis",
    "G≥2", "G≥3", "G≥4", "G2–4", "G3–4"
  ),
  chinese = c(
    "直肠", "膀胱", "阴道", "胃肠道",
    "硬约束", "软约束", "模型预测", "观察数据",
    "D2cm³", "RV-RP", "EQD2",
    "瘘", "狭窄", "出血", "直肠炎", "膀胱炎",
    "G≥2", "G≥3", "G≥4", "G2–4", "G3–4"
  )
)

# 定义参考书目格式
BIB_FORMAT <- "IvySpring"

# ------------------------------------------------------------------------------
# 3. 数据加载函数
# ------------------------------------------------------------------------------

#' @title 加载处理后的EMBRACE数据
#' @description 从processed目录加载所有器官数据
#' @return 数据列表
load_processed_data <- function(data_dir = here::here("data", "processed")) {

  cat("\n>>> 从", data_dir, "加载数据\n\n")

  # 检查文件是否存在
  required_files <- c(
    "embrace_rectum.csv",
    "embrace_bladder.csv",
    "embrace_vagina.csv",
    "embrace_gi.csv",
    "literature_info.csv"
  )

  missing_files <- required_files[!file.exists(file.path(data_dir, required_files))]
  if (length(missing_files) > 0) {
    stop("以下数据文件缺失: ", paste(missing_files, collapse = ", "))
  }

  # 加载数据
  data_list <- list(
    rectum = read_csv(file.path(data_dir, "embrace_rectum.csv"), show_col_types = FALSE),
    bladder = read_csv(file.path(data_dir, "embrace_bladder.csv"), show_col_types = FALSE),
    vagina = read_csv(file.path(data_dir, "embrace_vagina.csv"), show_col_types = FALSE),
    gi = read_csv(file.path(data_dir, "embrace_gi.csv"), show_col_types = FALSE),
    literature = read_csv(file.path(data_dir, "literature_info.csv"), show_col_types = FALSE)
  )

  # 合并所有数据
  data_list$all <- bind_rows(
    data_list$rectum,
    data_list$bladder,
    data_list$vagina,
    data_list$gi
  )

  cat("数据加载完成:\n")
  cat(sprintf("  - 直肠: %d 行\n", nrow(data_list$rectum)))
  cat(sprintf("  - 膀胱: %d 行\n", nrow(data_list$bladder)))
  cat(sprintf("  - 阴道: %d 行\n", nrow(data_list$vagina)))
  cat(sprintf("  - GI: %d 行\n", nrow(data_list$gi)))
  cat(sprintf("  - 总计: %d 行\n\n", nrow(data_list$all)))

  return(data_list)
}

# ------------------------------------------------------------------------------
# 4. 辅助函数定义
# ------------------------------------------------------------------------------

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

# ------------------------------------------------------------------------------
# 5. 数据清理函数
# ------------------------------------------------------------------------------

#' @title 清理数据框
#' @description 执行标准的数据清理操作
#' @param df 数据框
#' @return 清理后的数据框
clean_dataframe <- function(df) {

  df_clean <- df %>%
    # 移除完全空的行
    filter(if_any(everything(), ~ !is.na(.))) %>%
    # 移除完全空的列
    select(where(~ !all(is.na(.)))) %>%
    # 清理字符串列
    mutate(across(where(is.character), ~ str_squish(.) %>% na_if(""))) %>%
    # 标准化器官名称
    mutate(organ = standardize_organ_names(organ)) %>%
    # 移除重复行
    distinct()

  return(df_clean)
}

#' @title 标准化约束层级
#' @description 将约束层级标准化为统一的格式
#' @param df 数据框
#' @return 标准化后的数据框
standardize_constraint_levels <- function(df) {

  df <- df %>%
    mutate(
      constraint_level_std = case_when(
        str_detect(constraint_level, "Hard|hard|强制|禁止") ~ "Hard",
        str_detect(constraint_level, "Soft|soft|优化|目标|推荐") ~ "Soft",
        str_detect(constraint_level, "Model|model|模型|预测") ~ "Model",
        str_detect(constraint_level, "Observed|observed|观察|实际") ~ "Observed",
        str_detect(constraint_level, "PRO|pro|患者报告") ~ "PRO",
        str_detect(constraint_level, "Definition|定义|说明") ~ "Definition",
        TRUE ~ constraint_level
      )
    )

  return(df)
}

#' @title 标准化分级信息
#' @description 将各种分级格式统一为标准格式
#' @param df 数据框
#' @return 标准化后的数据框
standardize_grades <- function(df) {

  df <- df %>%
    mutate(
      grade_std = case_when(
        str_detect(grade, "G[234]–4|G[234]-4") ~ grade,
        str_detect(grade, "G≥2|G2\\+") ~ "G≥2",
        str_detect(grade, "G≥3|G3\\+") ~ "G≥3",
        str_detect(grade, "G≥4|G4\\+") ~ "G≥4",
        str_detect(grade, "G1") ~ "G1",
        TRUE ~ grade
      )
    )

  return(df)
}

#' @title 提取剂量数值
#' @description 从剂量字符串中提取数值
#' @param df 数据框
#' @return 添加剂量数值列的数据框
extract_dose_values <- function(df) {

  df <- df %>%
    mutate(
      dose_numeric = case_when(
        !is.na(dose_value_gy) ~ as.numeric(dose_value_gy),
        str_detect(notes, "\\d+\\s*Gy") ~ as.numeric(str_extract(notes, "\\d+(?:\\.\\d+)?(?=\\s*Gy)")),
        TRUE ~ NA_real_
      )
    )

  return(df)
}

#' @title 添加缺失的时间点数据
#' @description 对于只给出部分时间点数据的情况，标记为NA
#' @param df 数据框
#' @return 添加完整时间点结构的数据框
add_missing_timepoints <- function(df) {

  # 确保所有时间点列都存在
  required_timepoint_cols <- c("risk_2yr", "risk_3yr", "risk_4yr", "risk_5yr")

  for (col in required_timepoint_cols) {
    if (!col %in% names(df)) {
      df[[col]] <- NA_real_
    }
  }

  # 添加数据来源标记列
  df <- df %>%
    mutate(
      timepoint_data_source = case_when(
        !is.na(risk_2yr) & !is.na(risk_3yr) & !is.na(risk_4yr) & !is.na(risk_5yr) ~ "完整2-5年数据",
        !is.na(risk_2yr) & is.na(risk_3yr) & is.na(risk_4yr) & is.na(risk_5yr) ~ "仅2年数据",
        is.na(risk_2yr) & !is.na(risk_3yr) & is.na(risk_4yr) & is.na(risk_5yr) ~ "仅3年数据",
        is.na(risk_2yr) & is.na(risk_3yr) & !is.na(risk_4yr) & is.na(risk_5yr) ~ "仅4年数据",
        is.na(risk_2yr) & is.na(risk_3yr) & is.na(risk_4yr) & !is.na(risk_5yr) ~ "仅5年数据",
        # 组合情况
        !is.na(risk_3yr) & !is.na(risk_5yr) & is.na(risk_4yr) ~ "3年和5年数据",
        !is.na(risk_4yr) & is.na(risk_5yr) ~ "2-4年数据(估计)",
        TRUE ~ "部分数据"
      )
    )

  return(df)
}

#' @title 执行完整的数据清理流程
#' @description 按顺序执行所有清理步骤
#' @param df 原始数据框
#' @return 清理后的数据框
full_cleanup_pipeline <- function(df) {

  cat("\n>>> 执行数据清理流程\n")

  # 1. 基础清理
  df <- clean_dataframe(df)
  cat("  - 基础清理完成\n")

  # 2. 标准化约束层级
  df <- standardize_constraint_levels(df)
  cat("  - 约束层级标准化完成\n")

  # 3. 标准化分级
  df <- standardize_grades(df)
  cat("  - 分级标准化完成\n")

  # 4. 提取剂量数值
  df <- extract_dose_values(df)
  cat("  - 剂量数值提取完成\n")

  # 5. 添加时间点标记
  df <- add_missing_timepoints(df)
  cat("  - 时间点标记完成\n")

  cat(sprintf("  - 清理后: %d 行 x %d 列\n", nrow(df), ncol(df)))

  return(df)
}

# ------------------------------------------------------------------------------
# 5. 表格格式化函数 (kableExtra)
# ------------------------------------------------------------------------------

#' @title 创建临床规范用表格
#' @description 生成适合临床规范的标准格式表格
#' @param df 数据框
#' @param organ 器官名称
#' @return kableExtra表格对象
create_clinical_table <- function(df, organ = NULL) {

  # 筛选器官
  if (!is.null(organ)) {
    df <- df %>%
      filter(organ == !!organ) %>%
      select(
        organ,
        constraint_level_std,
        dose_metric,
        dose_value_gy,
        grade_std,
        endpoint,
        risk_2yr,
        risk_3yr,
        risk_4yr,
        risk_5yr,
        definition,
        reference
      )
  } else {
    df <- df %>%
      select(
        organ,
        constraint_level_std,
        dose_metric,
        dose_value_gy,
        grade_std,
        endpoint,
        risk_2yr,
        risk_3yr,
        risk_4yr,
        risk_5yr,
        definition,
        reference
      )
  }

  # 创建列名映射
  col_names_map <- c(
    "organ" = "器官",
    "constraint_level_std" = "约束层级",
    "dose_metric" = "剂量指标",
    "dose_value_gy" = "剂量(Gy EQD2)",
    "grade_std" = "分级",
    "endpoint" = "毒性终点",
    "risk_2yr" = "2年风险(%)",
    "risk_3yr" = "3年风险(%)",
    "risk_4yr" = "4年风险(%)",
    "risk_5yr" = "5年风险(%)",
    "definition" = "定义",
    "reference" = "文献"
  )

  # 重命名列
  colnames(df) <- col_names_map[colnames(df)]

  # 创建表格
  tbl <- df %>%
    kbl(
      caption = paste("EMBRACE", organ, "临床规范表"),
      format = "html",
      digits = 1,
      align = c("l", "c", "c", "c", "c", "l", "c", "c", "c", "c", "l", "l"),
      escape = FALSE
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed", "responsive"),
      font_size = 12,
      position = "left",
      fixed_thead = TRUE
    ) %>%
    column_spec(1, bold = TRUE) %>%
    column_spec(2, background = TABLE_THEME$header_fill, color = "white") %>%
    row_spec(0, background = TABLE_THEME$header_fill, color = TABLE_THEME$header_text)

  return(tbl)
}

#' @title 创建约束层级汇总表
#' @description 按约束层级汇总的表格
#' @param df 数据框
#' @return kableExtra表格对象
create_constraint_summary_table <- function(df) {

  # 按器官和约束层级汇总
  summary_df <- df %>%
    group_by(organ, constraint_level_std, dose_metric) %>%
    summarise(
      n_endpoints = n_distinct(endpoint),
      min_dose = min(dose_value_gy, na.rm = TRUE),
      max_dose = max(dose_value_gy, na.rm = TRUE),
      avg_risk_3yr = mean(risk_3yr, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(organ, constraint_level_std)

  # 创建列名映射
  col_names_map <- c(
    "organ" = "器官",
    "constraint_level_std" = "约束层级",
    "dose_metric" = "剂量指标",
    "n_endpoints" = "终点数",
    "min_dose" = "最小剂量(Gy)",
    "max_dose" = "最大剂量(Gy)",
    "avg_risk_3yr" = "平均3年风险(%)"
  )

  # 重命名列
  colnames(summary_df) <- col_names_map[colnames(summary_df)]

  # 创建表格
  tbl <- summary_df %>%
    kbl(
      caption = "EMBRACE 约束层级汇总表",
      format = "html",
      digits = 1,
      escape = FALSE
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed"),
      font_size = 12
    ) %>%
    collapse_rows(columns = 1, valign = "top")

  return(tbl)
}

#' @title 创建剂量-风险关系表
#' @description 展示不同剂量下的风险变化
#' @param df 数据框
#' @param endpoint 毒性终点
#' @return kableExtra表格对象
create_dose_risk_table <- function(df, endpoint = "Overall morbidity") {

  # 筛选特定终点
  dose_risk_df <- df %>%
    filter(endpoint == !!endpoint) %>%
    select(organ, dose_metric, dose_value_gy, grade_std, endpoint,
           risk_2yr, risk_3yr, risk_4yr, risk_5yr, source) %>%
    arrange(organ, dose_value_gy)

  # 创建列名映射
  col_names_map <- c(
    "organ" = "器官",
    "dose_metric" = "剂量指标",
    "dose_value_gy" = "剂量(Gy EQD2)",
    "grade_std" = "分级",
    "endpoint" = "终点",
    "risk_2yr" = "2年风险(%)",
    "risk_3yr" = "3年风险(%)",
    "risk_4yr" = "4年风险(%)",
    "risk_5yr" = "5年风险(%)",
    "source" = "来源"
  )

  # 重命名列
  colnames(dose_risk_df) <- col_names_map[colnames(dose_risk_df)]

  # 创建表格
  tbl <- dose_risk_df %>%
    kbl(
      caption = paste(endpoint, "剂量-风险关系表"),
      format = "html",
      digits = 1,
      escape = FALSE,
      caption.spec = paste0("<b>", endpoint, " 剂量-风险关系表</b>")
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed"),
      font_size = 11
    )

  return(tbl)
}

#' @title 创建时间趋势表
#' @description 展示毒性随时间的变化趋势
#' @param df 数据框
#' @param organ 器官名称
#' @return kableExtra表格对象
create_time_trend_table <- function(df, organ = "Rectum") {

  # 筛选和转换数据
  trend_df <- df %>%
    filter(organ == !!organ) %>%
    select(grade_std, endpoint, risk_2yr, risk_3yr, risk_4yr, risk_5yr) %>%
    pivot_longer(
      cols = starts_with("risk_"),
      names_to = "timepoint",
      values_to = "risk",
      names_prefix = "risk_",
      names_transform = list(timepoint = function(x) {
        sub("yr", "年", x)
      })
    ) %>%
    filter(!is.na(risk)) %>%
    arrange(grade_std, endpoint, timepoint)

  # 创建列名映射
  col_names_map <- c(
    "grade_std" = "分级",
    "endpoint" = "终点",
    "timepoint" = "时间点",
    "risk" = "风险(%)"
  )

  # 重命名列
  colnames(trend_df) <- col_names_map[colnames(trend_df)]

  # 创建表格
  tbl <- trend_df %>%
    kbl(
      caption = paste(organ, "毒性时间趋势表"),
      format = "html",
      digits = 1,
      escape = FALSE
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover", "condensed"),
      font_size = 11
    ) %>%
    collapse_rows(columns = c(1, 2), valign = "top")

  return(tbl)
}

# ------------------------------------------------------------------------------
# 6. 文献引用格式化函数
# ------------------------------------------------------------------------------

#' @title 格式化IvySpring风格参考文献
#' @description 将文献信息格式化为IvySpring期刊格式
#' @param literature_df 文献信息数据框
#' @return 格式化的参考文献向量
format_ivyspring_citation <- function(literature_df) {

  citations <- character(nrow(literature_df))

  for (i in seq_len(nrow(literature_df))) {
    row <- literature_df[i, ]

    # 作者格式
    authors <- paste(row$first_author, "et al.")

    # 标题 (使用默认格式)
    title <- ""  # 文献信息中未包含完整标题

    # 期刊格式
    journal_abbr <- case_when(
      row$journal == "Radiother Oncol" ~ "*Radiother Oncol*",
      row$journal == "IJROBP" ~ "*Int J Radiat Oncol Biol Phys*",
      TRUE ~ paste0("*", row$journal, "*")
    )

    # 组合引用
    citations[i] <- sprintf(
      "%s. %s %s;%s. doi:%s. PMID: %s",
      authors,
      journal_abbr,
      row$year,
      "",  # 卷期信息需要从原始文献获取
      row$doi,
      row$pmid
    )
  }

  return(citations)
}

#' @title 创建参考文献表
#' @description 生成标准格式的参考文献表
#' @param literature_df 文献信息数据框
#' @return kableExtra表格对象
create_reference_table <- function(literature_df) {

  # 格式化引用
  literature_df$citation <- format_ivyspring_citation(literature_df)

  # 选择输出列 (使用实际列名)
  ref_df <- literature_df %>%
    select(
      organ,
      first_author,
      year,
      citation
    )

  # 创建表格
  tbl <- ref_df %>%
    kbl(
      caption = "EMBRACE 研究参考文献",
      format = "html",
      escape = FALSE,
      col.names = c("器官", "第一作者", "年份", "引用")
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "hover"),
      font_size = 11
    )

  return(tbl)
}

# ------------------------------------------------------------------------------
# 7. Excel格式表格生成
# ------------------------------------------------------------------------------

#' @title 生成Excel格式的完整报告
#' @description 创建包含多个工作表的Excel报告
#' @param data_list 数据列表
#' @param output_file 输出文件路径
create_excel_report <- function(data_list, output_file) {

  cat("\n>>> 生成Excel报告:", output_file, "\n")

  # 创建一个列表来存储所有工作表数据
  sheets <- list()

  # 添加文献信息
  sheets[["文献信息"]] <- data_list$literature

  # 为每个器官创建工作表
  for (organ in c("rectum", "bladder", "vagina", "gi")) {
    sheet_name <- case_when(
      organ == "rectum" ~ "直肠",
      organ == "bladder" ~ "膀胱",
      organ == "vagina" ~ "阴道",
      organ == "gi" ~ "胃肠道"
    )

    # 获取数据并清理
    df <- data_list[[organ]] %>%
      full_cleanup_pipeline() %>%
      select(
        organ,
        约束层级 = constraint_level_std,
        剂量指标 = dose_metric,
        剂量EQD2 = dose_value_gy,
        分级 = grade_std,
        终点 = endpoint,
        风险2年 = risk_2yr,
        风险3年 = risk_3yr,
        风险4年 = risk_4yr,
        风险5年 = risk_5yr,
        定义 = definition,
        备注 = notes,
        来源 = source
      )

    sheets[[sheet_name]] <- df
  }

  # 添加汇总工作表
  summary_df <- data_list$all %>%
    full_cleanup_pipeline() %>%
    group_by(organ, constraint_level_std) %>%
    summarise(
      终点数 = n_distinct(endpoint),
      最小剂量 = min(dose_value_gy, na.rm = TRUE),
      最大剂量 = max(dose_value_gy, na.rm = TRUE),
      平均风险3年 = mean(risk_3yr, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(organ)

  sheets[["汇总"]] <- summary_df

  # 使用writexl包保存为Excel文件
  write_xlsx(sheets, output_file)

  cat("  Excel报告生成完成\n")
}

# ------------------------------------------------------------------------------
# 8. 简化版临床规范表生成
# ------------------------------------------------------------------------------

#' @title 生成简化版临床规范表
#' @description 创建适合临床快速查阅的简化表格
#' @param data_list 数据列表
#' @return 简化表数据框列表
create_simplified_clinical_tables <- function(data_list) {

  cat("\n>>> 生成简化版临床规范表\n")

  results <- list()

  # 为每个器官创建简化表
  for (organ_name in c("Rectum", "Bladder", "Vagina", "GI")) {

    organ_data <- data_list$all %>%
      filter(organ == !!organ_name) %>%
      full_cleanup_pipeline()

    # 创建简化表结构
    simplified <- organ_data %>%
      filter(!is.na(dose_value_gy) | !is.na(risk_3yr) | !is.na(risk_4yr) | !is.na(risk_5yr)) %>%
      select(
        约束层级 = constraint_level_std,
        剂量指标 = dose_metric,
        剂量EQD2_Gy = dose_value_gy,
        分级 = grade_std,
        终点 = endpoint,
        风险2年_pct = risk_2yr,
        风险3年_pct = risk_3yr,
        风险4年_pct = risk_4yr,
        风险5年_pct = risk_5yr
      ) %>%
      arrange(约束层级, 剂量EQD2_Gy)

    # 添加格式化
    simplified <- simplified %>%
      mutate(
        剂量信息 = case_when(
          !is.na(剂量EQD2_Gy) & !is.na(剂量指标) ~
            paste0(剂量指标, " = ", 剂量EQD2_Gy, " Gy"),
          !is.na(剂量EQD2_Gy) ~ paste0(剂量EQD2_Gy, " Gy"),
          TRUE ~ "见备注"
        ),
        风险信息 = case_when(
          !is.na(风险5年_pct) ~ paste0("5年: ", 风险5年_pct, "%"),
          !is.na(风险4年_pct) ~ paste0("4年: ", 风险4年_pct, "%"),
          !is.na(风险3年_pct) ~ paste0("3年: ", 风险3年_pct, "%"),
          !is.na(风险2年_pct) ~ paste0("2年: ", 风险2年_pct, "%"),
          TRUE ~ "NA"
        )
      )

    results[[tolower(organ_name)]] <- simplified

    cat(sprintf("  - %s: %d 条约束\n", organ_name, nrow(simplified)))
  }

  return(results)
}

#' @title 创建快速参考卡片
#' @description 生成单页快速参考卡片
#' @param simplified_tables 简化表列表
#' @return HTML格式的快速参考卡片
create_quick_reference_card <- function(simplified_tables) {

  html_content <- "
  <style>
    .quick-ref-card {
      font-family: Arial, sans-serif;
      border: 2px solid #2E5EAA;
      padding: 20px;
      margin: 10px;
      border-radius: 8px;
      max-width: 800px;
    }
    .card-header {
      background-color: #2E5EAA;
      color: white;
      padding: 10px;
      text-align: center;
      font-weight: bold;
      font-size: 18px;
      border-radius: 5px 5px 0 0;
      margin: -20px -20px 15px -20px;
    }
    .constraint-hard {
      background-color: #FFE6E6;
      border-left: 4px solid #DC3545;
      padding: 8px;
      margin: 5px 0;
    }
    .constraint-soft {
      background-color: #E6FFE6;
      border-left: 4px solid #28A745;
      padding: 8px;
      margin: 5px 0;
    }
    .constraint-model {
      background-color: #E6F7FF;
      border-left: 4px solid #17A2B8;
      padding: 8px;
      margin: 5px 0;
    }
    .organ-section {
      margin: 20px 0;
      border-top: 1px solid #ddd;
      padding-top: 15px;
    }
    .organ-title {
      font-size: 16px;
      font-weight: bold;
      color: #2E5EAA;
      margin-bottom: 10px;
    }
  </style>
  "

  for (organ in names(simplified_tables)) {
    df <- simplified_tables[[organ]]

    organ_cn <- case_when(
      organ == "rectum" ~ "直肠",
      organ == "bladder" ~ "膀胱",
      organ == "vagina" ~ "阴道",
      organ == "gi" ~ "胃肠道"
    )

    html_content <- paste0(html_content,
      '<div class="organ-section">',
      '<div class="organ-title">', organ_cn, '</div>'
    )

    for (i in seq_len(nrow(df))) {
      row <- df[i, ]

      constraint_class <- case_when(
        row$约束层级 == "Hard" ~ "constraint-hard",
        row$约束层级 == "Soft" ~ "constraint-soft",
        row$约束层级 == "Model" ~ "constraint-model",
        TRUE ~ ""
      )

      html_content <- paste0(html_content,
        '<div class="', constraint_class, '">',
        '<strong>', row$约束层级, '</strong> | ',
        row$剂量信息, ' | ',
        row$分级, ' ', row$终点, ' | ',
        row$风险信息,
        '</div>'
      )
    }

    html_content <- paste0(html_content, '</div>')
  }

  # 添加页眉页脚
  html_content <- paste0(
    '<div class="quick-ref-card">',
    '<div class="card-header">EMBRACE 晚期毒性快速参考卡</div>',
    html_content,
    '<div style="text-align:center; font-size:11px; color:#666; margin-top:20px;">',
    '数据来源: EMBRACE研究 | 剂量单位: EQD2 (α/β=3 Gy)',
    '</div>',
    '</div>'
  )

  return(html_content)
}

# ------------------------------------------------------------------------------
# 9. 主函数
# ------------------------------------------------------------------------------

#' @title 执行表格清理与美化
#' @description 主函数，执行所有表格处理任务
#' @param output_dir 输出目录
#' @return 处理结果列表
main_cleanup_and_beautify <- function(output_dir = here::here("output", "tables")) {

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat("EMBRACE 表格清理与美化", "\n")
  cat(strrep("=", 80), "\n")

  # 创建输出目录
  fs::dir_create(output_dir, recurse = TRUE)

  # 加载数据
  data_list <- load_processed_data()

  # 结果列表
  results <- list()

  # -----------------------------------------------------------------------
  # A. 清理所有数据
  # -----------------------------------------------------------------------

  cat("\n>>> 清理所有器官数据\n")

  cleaned_data <- list()
  for (organ in c("rectum", "bladder", "vagina", "gi")) {
    cleaned_data[[organ]] <- full_cleanup_pipeline(data_list[[organ]])
  }
  cleaned_data$all <- full_cleanup_pipeline(data_list$all)

  results$cleaned_data <- cleaned_data

  # -----------------------------------------------------------------------
  # B. 生成各器官临床规范表 (HTML)
  # -----------------------------------------------------------------------

  cat("\n>>> 生成临床规范表 (HTML)\n")

  for (organ in c("Rectum", "Bladder", "Vagina", "GI")) {
    tbl <- create_clinical_table(cleaned_data$all, organ)

    output_file <- file.path(output_dir, paste0("clinical_", tolower(organ), ".html"))
    save_kable(tbl, file = output_file)

    cat(sprintf("  - %s: %s\n", organ, output_file))
    results[[paste0("clinical_table_", tolower(organ))]] <- tbl
  }

  # -----------------------------------------------------------------------
  # C. 生成约束层级汇总表
  # -----------------------------------------------------------------------

  cat("\n>>> 生成约束层级汇总表\n")

  constraint_summary <- create_constraint_summary_table(cleaned_data$all)
  output_file <- file.path(output_dir, "constraint_summary.html")
  save_kable(constraint_summary, file = output_file)

  cat("  - 约束层级汇总表:", output_file, "\n")
  results$constraint_summary <- constraint_summary

  # -----------------------------------------------------------------------
  # D. 生成剂量-风险关系表
  # -----------------------------------------------------------------------

  cat("\n>>> 生成剂量-风险关系表\n")

  endpoints_to_plot <- c("Overall rectal morbidity", "Cystitis", "Stenosis")

  for (endpoint in endpoints_to_plot) {
    tbl <- create_dose_risk_table(cleaned_data$all, endpoint)

    safe_name <- str_replace_all(endpoint, "[^[:alnum:]]", "_")
    output_file <- file.path(output_dir, paste0("dose_risk_", safe_name, ".html"))
    save_kable(tbl, file = output_file)

    cat(sprintf("  - %s: %s\n", endpoint, output_file))
  }

  # -----------------------------------------------------------------------
  # E. 生成时间趋势表
  # -----------------------------------------------------------------------

  cat("\n>>> 生成时间趋势表\n")

  for (organ in c("Rectum", "Bladder")) {
    tbl <- create_time_trend_table(cleaned_data$all, organ)

    output_file <- file.path(output_dir, paste0("time_trend_", tolower(organ), ".html"))
    save_kable(tbl, file = output_file)

    cat(sprintf("  - %s: %s\n", organ, output_file))
  }

  # -----------------------------------------------------------------------
  # F. 生成参考文献表
  # -----------------------------------------------------------------------

  cat("\n>>> 生成参考文献表\n")

  ref_table <- create_reference_table(data_list$literature)
  output_file <- file.path(output_dir, "references.html")
  save_kable(ref_table, file = output_file)

  cat("  - 参考文献:", output_file, "\n")
  results$reference_table <- ref_table

  # -----------------------------------------------------------------------
  # G. 生成Excel报告
  # -----------------------------------------------------------------------

  cat("\n>>> 生成Excel报告\n")

  excel_file <- file.path(output_dir, "EMBRACE_clinical_tables.xlsx")
  create_excel_report(data_list, excel_file)

  # -----------------------------------------------------------------------
  # H. 生成简化版临床规范表
  # -----------------------------------------------------------------------

  cat("\n>>> 生成简化版临床规范表\n")

  simplified_tables <- create_simplified_clinical_tables(cleaned_data)
  results$simplified_tables <- simplified_tables

  # 保存简化表为CSV
  for (organ in names(simplified_tables)) {
    output_file <- file.path(output_dir, paste0("simplified_", organ, ".csv"))
    write_csv(simplified_tables[[organ]], output_file)
    cat(sprintf("  - %s简化表: %s\n", organ, output_file))
  }

  # -----------------------------------------------------------------------
  # I. 生成快速参考卡 (HTML)
  # -----------------------------------------------------------------------

  cat("\n>>> 生成快速参考卡\n")

  quick_ref_html <- create_quick_reference_card(simplified_tables)
  output_file <- file.path(output_dir, "quick_reference_card.html")
  writeLines(quick_ref_html, output_file)

  cat("  - 快速参考卡:", output_file, "\n")
  results$quick_reference <- quick_ref_html

  # -----------------------------------------------------------------------
  # 完成
  # -----------------------------------------------------------------------

  cat("\n")
  cat(strrep("=", 80), "\n")
  cat("表格清理与美化完成!\n")
  cat(strrep("=", 80), "\n\n")

  return(results)
}

# ------------------------------------------------------------------------------
# 10. 脚本执行入口
# ------------------------------------------------------------------------------

# 如果直接运行此脚本
if (!interactive()) {
  results <- main_cleanup_and_beautify()
  cat("\n脚本执行完成。\n")
}

# ------------------------------------------------------------------------------
# End of Script
# ------------------------------------------------------------------------------
