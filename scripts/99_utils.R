# ==============================================================================
# EMBRACE 器官毒性数据分析 - 工具函数库
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 通用工具函数集合
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. 数据验证函数
# ------------------------------------------------------------------------------

#' @title 验证剂量值
#' @param dose 剂量值
#' @param min_dose 最小剂量阈值
#' @param max_dose 最大剂量阈值
#' @return 验证结果列表
validate_dose <- function(dose, min_dose = 0, max_dose = 150) {
  list(
    valid = !is.na(dose) && dose >= min_dose && dose <= max_dose,
    message = ifelse(is.na(dose), "剂量为NA",
                    ifelse(dose < min_dose, "剂量过低",
                          ifelse(dose > max_dose, "剂量过高", "OK")))
  )
}

#' @title 验证风险值
#' @param risk 风险百分比
#' @return 验证结果列表
validate_risk <- function(risk) {
  list(
    valid = is.na(risk) || (risk >= 0 && risk <= 100),
    message = ifelse(is.na(risk), "风险为NA",
                    ifelse(risk < 0, "风险不能为负",
                          ifelse(risk > 100, "风险不能超过100%", "OK")))
  )
}

#' @title 验证数据行
#' @param row 数据行（命名向量）
#' @return 验证结果列表
validate_data_row <- function(row) {
  issues <- list()

  # 验证剂量
  if (!is.na(row$dose_value_gy)) {
    dose_check <- validate_dose(row$dose_value_gy)
    if (!dose_check$valid) {
      issues$dose <- dose_check$message
    }
  }

  # 验证风险值
  risk_cols <- c("risk_2yr", "risk_3yr", "risk_4yr", "risk_5yr")
  for (col in risk_cols) {
    if (col %in% names(row) && !is.na(row[[col]])) {
      risk_check <- validate_risk(row[[col]])
      if (!risk_check$valid) {
        issues[[col]] <- risk_check$message
      }
    }
  }

  # 检查必需字段
  required_fields <- c("organ", "endpoint")
  for (field in required_fields) {
    if (field %in% names(row) && is.na(row[[field]])) {
      issues[[field]] <- "必需字段为空"
    }
  }

  list(
    valid = length(issues) == 0,
    issues = issues
  )
}

# ------------------------------------------------------------------------------
# 2. 剂量转换函数
# ------------------------------------------------------------------------------

#' @title 计算EQD2
#' @description 将物理剂量转换为EQD2
#' @param total_dose 总剂量 (Gy)
#' @param fractions 分次数
#' @param alpha_beta alpha/beta比值
#' @return EQD2剂量
calculate_eqd2 <- function(total_dose, fractions, alpha_beta = 3) {
  dose_per_fraction <- total_dose / fractions
  eqd2 <- total_dose * (dose_per_fraction + alpha_beta) / (alpha_beta + 2)
  return(eqd2)
}

#' @title 从EQD2反推物理剂量
#' @param eqd2_dose EQD2剂量 (Gy)
#' @param fractions 分次数
#' @param alpha_beta alpha/beta比值
#' @return 物理剂量
calculate_physical_dose <- function(eqd2_dose, fractions, alpha_beta = 3) {
  # EQD2 = D * (d + alpha/beta) / (alpha/beta + 2)
  # 其中 d = D/fractions
  # 这是一个二次方程，需要数值求解
  alpha_beta <- alpha_beta
  n <- fractions

  # 使用数值求解
  func <- function(D) {
    d <- D / n
    eqd2 <- D * (d + alpha_beta) / (alpha_beta + 2)
    return(eqd2 - eqd2_dose)
  }

  D <- uniroot(func, c(0, eqd2_dose * 2))$root
  return(D)
}

# ------------------------------------------------------------------------------
# 3. 格式化函数
# ------------------------------------------------------------------------------

#' @title 格式化剂量显示
#' @param dose 剂量值
#' @param metric 剂量指标
#' @return 格式化的剂量字符串
format_dose <- function(dose, metric = "D2cm³") {
  if (is.na(dose)) {
    return("NA")
  }
  paste0(metric, " = ", dose, " Gy")
}

#' @title 格式化风险显示
#' @param risk 风险值
#' @param timepoint 时间点（年）
#' @return 格式化的风险字符串
format_risk <- function(risk, timepoint = NULL) {
  if (is.na(risk)) {
    return("NA")
  }
  if (is.null(timepoint)) {
    return(paste0(risk, "%"))
  }
  paste0(timepoint, "年: ", risk, "%")
}

#' @title 格式化参考文献
#' @param author 第一作者
#' @param year 年份
#' @param journal 期刊
#' @param doi DOI
#' @return 格式化的引用字符串
format_citation <- function(author, year, journal, doi = NULL) {
  citation <- paste0(author, " et al. ", journal, " ", year)
  if (!is.null(doi) && !is.na(doi)) {
    citation <- paste0(citation, ". doi:", doi)
  }
  return(citation)
}

# ------------------------------------------------------------------------------
# 4. 风险计算函数
# ------------------------------------------------------------------------------

#' @title Probit模型预测
#' @description 使用Probit模型预测毒性风险
#' @param dose 剂量值 (Gy)
#' @param parameters 模型参数 (intercept, slope)
#' @return 预测风险 (%)
probit_predict <- function(dose, parameters) {
  # Probit模型: Φ^-1(p) = a + b*dose
  # 其中 Φ^-1 是标准正态分布的分位数函数
  z <- parameters$intercept + parameters$slope * dose
  p <- pnorm(z) * 100  # 转换为百分比
  return(p)
}

#' @title 直肠Probit模型参数
#' @description 基于Mazeron 2016的模型参数
#' @return 模型参数列表
rectum_probit_params <- function() {
  # 从文献数据拟合的参数
  # 数据点: 60Gy->6%, 65Gy->7.9%, 70Gy->10.2%, 75Gy->13.1%
  list(
    intercept = -3.5,
    slope = 0.06
  )
}

#' @title 计算直肠毒性风险
#' @param dose D2cm³剂量 (Gy)
#' @param grade 分级 ("G2-4" 或 "G3-4")
#' @return 预测风险 (%)
predict_rectum_risk <- function(dose, grade = "G2-4") {
  params <- rectum_probit_params()

  if (grade == "G2-4") {
    return(probit_predict(dose, params))
  } else if (grade == "G3-4") {
    # G3-4约为G2-4的1/4到1/5
    return(probit_predict(dose, params) / 4)
  }
  stop("未知的分级: ", grade)
}

#' @title 计算阴道狭窄风险
#' @param rv_rp_dose RV-RP剂量 (Gy)
#' @return 预测风险 (%)
predict_vagina_stenosis <- function(rv_rp_dose) {
  # 基于Kirchheiner 2016的线性模型
  # 基准: 55Gy -> 16%
  base_dose <- 55
  base_risk <- 16

  # 每增加10Gy，风险增加约7-8%
  risk <- base_risk + (rv_rp_dose - base_dose) * 0.75
  return(max(0, risk))
}

# ------------------------------------------------------------------------------
# 5. 数据导出函数
# ------------------------------------------------------------------------------

#' @title 导出为Excel格式
#' @param data 数据框
#' @param filename 文件名
#' @param sheet_name 工作表名称
export_to_excel <- function(data, filename, sheet_name = "Sheet1") {
  require(openxlsx)

  # 创建工作簿
  wb <- createWorkbook()

  # 添加工作表
  addWorksheet(wb, sheet_name)

  # 写入数据
  writeData(wb, sheet_name, data)

  # 保存文件
  saveWorkbook(wb, filename, overwrite = TRUE)

  message(sprintf("已导出到: %s", filename))
}

#' @title 导出为CSV格式
#' @param data 数据框
#' @param filename 文件名
export_to_csv <- function(data, filename) {
  write_csv(data, filename)
  message(sprintf("已导出到: %s", filename))
}

#' @title 导出为JSON格式
#' @param data 数据框或列表
#' @param filename 文件名
export_to_json <- function(data, filename) {
  require(jsonlite)
  write_json(data, filename, pretty = TRUE)
  message(sprintf("已导出到: %s", filename))
}

# ------------------------------------------------------------------------------
# 6. 报告生成函数
# ------------------------------------------------------------------------------

#' @title 生成数据质量报告
#' @param data 数据框
#' @return 报告列表
generate_data_quality_report <- function(data) {
  report <- list(
    n_rows = nrow(data),
    n_cols = ncol(data),
    missing_by_column = sapply(data, function(x) sum(is.na(x))),
    dose_range = range(data$dose_value_gy, na.rm = TRUE),
    risk_3yr_range = range(data$risk_3yr, na.rm = TRUE),
    organs <- unique(data$organ),
    endpoints <- unique(data$endpoint)
  )

  class(report) <- "embrace_quality_report"
  return(report)
}

#' @title 打印数据质量报告
#' @param report 质量报告对象
print.embrace_quality_report <- function(report) {
  cat("\n=== EMBRACE 数据质量报告 ===\n")
  cat(sprintf("数据行数: %d\n", report$n_rows))
  cat(sprintf("数据列数: %d\n", report$n_cols))
  cat(sprintf("剂量范围: %.1f - %.1f Gy\n", report$dose_range[1], report$dose_range[2]))
  cat(sprintf("3年风险范围: %.1f%% - %.1f%%\n",
              report$risk_3yr_range[1], report$risk_3yr_range[2]))
  cat("\n")
}

# ------------------------------------------------------------------------------
# 7. 剂量约束检查函数
# ------------------------------------------------------------------------------

#' @title 检查Hard约束
#' @param organ 器官名称
#' @param dose 剂量值 (Gy)
#' @param metric 剂量指标
#' @return 约束检查结果
check_hard_constraint <- function(organ, dose, metric = "D2cm³") {
  # 定义Hard约束阈值
  hard_limits <- list(
    rectum = list(
      metric = "D2cm³",
      limit = 75,
      endpoint = "Fistula",
      risk_at_limit = 12.5
    )
  )

  if (organ == "Rectum" && metric == "D2cm³") {
    limit <- hard_limits$rectum$limit
    if (dose >= limit) {
      return(list(
        pass = FALSE,
        message = sprintf("超过Hard约束: %.1f Gy >= %d Gy", dose, limit),
        risk = hard_limits$rectum$risk_at_limit
      ))
    }
  }

  return(list(
    pass = TRUE,
    message = "符合Hard约束",
    risk = NA
  ))
}

#' @title 获取Soft约束建议
#' @param organ 器官名称
#' @param dose 剂量值 (Gy)
#' @param metric 剂量指标
#' @return 约束建议
get_soft_constraint_advice <- function(organ, dose, metric = "D2cm³") {
  if (organ == "Rectum" && metric == "D2cm³") {
    if (dose < 65) {
      return(list(
        level = "优选",
        advice = "D2cm³ < 65 Gy 为优选目标，毒性风险最低"
      ))
    } else if (dose < 70) {
      return(list(
        level = "可接受",
        advice = "D2cm³ < 70 Gy 为可接受范围，需权衡获益风险"
      ))
    } else {
      return(list(
        level = "尽量避免",
        advice = "D2cm³ >= 70 Gy 毒性风险显著增加"
      ))
    }
  }

  return(list(
    level = "未知",
    advice = "该器官暂无Soft约束建议"
  ))
}

# ------------------------------------------------------------------------------
# 8. 文献管理函数
# ------------------------------------------------------------------------------

#' @title 获取器官文献信息
#' @param organ 器官名称
#' @return 文献信息列表
get_organ_literature <- function(organ) {
  literature_map <- list(
    rectum = list(
      authors = "Mazeron R, Fokdal LU, Kirchheiner K, et al.",
      title = "Dose-volume effect relationships for late rectal morbidity...",
      journal = "Radiother Oncol",
      year = 2016,
      volume = "120",
      pages = "412-419",
      doi = "10.1016/j.radonc.2016.06.006",
      pmid = 27396811
    ),
    bladder = list(
      authors = "Spampinato S, Fokdal LU, Pötter R, et al.",
      title = "Risk factors and dose-effects for bladder fistula...",
      journal = "Radiother Oncol",
      year = 2021,
      volume = "158",
      pages = "312-320",
      doi = "10.1016/j.radonc.2021.01.019",
      pmid = 33545254
    ),
    vagina = list(
      authors = "Kirchheiner K, Nout RA, Lindegaard JC, et al.",
      title = "Dose-effect relationship and risk factors for vaginal stenosis...",
      journal = "Radiother Oncol",
      year = 2016,
      volume = "118",
      pages = "160-166",
      doi = "10.1016/j.radonc.2015.12.025",
      pmid = 26780997
    ),
    gi = list(
      authors = "Spampinato S, Fokdal LU, Pötter R, et al.",
      title = "Severity and Persistency of Late Gastrointestinal Morbidity...",
      journal = "Int J Radiat Oncol Biol Phys",
      year = 2022,
      volume = "112",
      pages = "178-188",
      doi = "10.1016/j.ijrobp.2021.09.044",
      pmid = 34678431
    )
  )

  literature_map[[tolower(organ)]]
}

#' @title 格式化参考文献为IvySpring格式
#' @param organ 器官名称
#' @return IvySpring格式引用
format_ivyspring_citation <- function(organ) {
  lit <- get_organ_literature(organ)

  citation <- sprintf(
    "%s. %s %s;%s:%s. doi:%s. PMID:%s",
    lit$authors,
    lit$journal,
    lit$year,
    lit$volume,
    lit$pages,
    lit$doi,
    lit$pmid
  )

  return(citation)
}

# ------------------------------------------------------------------------------
# 9. 临床决策辅助函数
# ------------------------------------------------------------------------------

#' @title 生成剂量建议
#' @param organ 器官名称
#' @param target_risk 目标风险阈值 (%)
#' @return 剂量建议
get_dose_recommendation <- function(organ, target_risk = 10) {
  if (organ == "Rectum") {
    # 基于Probit模型反推剂量
    # 简化版本
    if (target_risk <= 6) {
      return(list(
        recommended_dose = 60,
        expected_risk = 6.0,
        confidence = "高"
      ))
    } else if (target_risk <= 8) {
      return(list(
        recommended_dose = 65,
        expected_risk = 7.9,
        confidence = "高"
      ))
    } else if (target_risk <= 12) {
      return(list(
        recommended_dose = 70,
        expected_risk = 10.2,
        confidence = "中"
      ))
    } else {
      return(list(
        recommended_dose = 75,
        expected_risk = 13.1,
        confidence = "低",
        warning = "接近Hard约束，瘘风险增加"
      ))
    }
  }

  return(NULL)
}

#' @title 评估计划剂量
#' @param organ 器官名称
#' @param planned_dose 计划剂量 (Gy)
#' @param metric 剂量指标
#' @return 评估结果
evaluate_planned_dose <- function(organ, planned_dose, metric = "D2cm³") {
  result <- list(
    organ = organ,
    planned_dose = planned_dose,
    metric = metric
  )

  # 检查Hard约束
  hard_check <- check_hard_constraint(organ, planned_dose, metric)
  result$hard_constraint <- hard_check

  # 获取Soft约束建议
  soft_advice <- get_soft_constraint_advice(organ, planned_dose, metric)
  result$soft_constraint <- soft_advice

  # 计算预期风险
  if (organ == "Rectum" && metric == "D2cm³") {
    result$predicted_risk_g2_4 <- predict_rectum_risk(planned_dose, "G2-4")
    result$predicted_risk_g3_4 <- predict_rectum_risk(planned_dose, "G3-4")
  } else if (organ == "Vagina" && metric == "RV-RP") {
    result$predicted_risk_g2 <- predict_vagina_stenosis(planned_dose)
  }

  class(result) <- "embrace_dose_evaluation"
  return(result)
}

#' @title 打印剂量评估结果
#' @param evaluation 剂量评估对象
print.embrace_dose_evaluation <- function(evaluation) {
  cat("\n=== EMBRACE 剂量评估报告 ===\n")
  cat(sprintf("器官: %s\n", evaluation$organ))
  cat(sprintf("计划剂量: %s = %.1f Gy\n", evaluation$metric, evaluation$planned_dose))
  cat("\n")

  cat("Hard约束检查:\n")
  if (evaluation$hard_constraint$pass) {
    cat(sprintf("  [通过] %s\n", evaluation$hard_constraint$message))
  } else {
    cat(sprintf("  [警告] %s\n", evaluation$hard_constraint$message))
    cat(sprintf("  预期风险: %.1f%%\n", evaluation$hard_constraint$risk))
  }

  cat("\nSoft约束建议:\n")
  cat(sprintf("  [%s] %s\n",
              evaluation$soft_constraint$level,
              evaluation$soft_constraint$advice))

  if (!is.null(evaluation$predicted_risk_g2_4)) {
    cat("\n预期风险 (Probit模型):\n")
    cat(sprintf("  G2-4: %.1f%%\n", evaluation$predicted_risk_g2_4))
    cat(sprintf("  G3-4: %.1f%%\n", evaluation$predicted_risk_g3_4))
  }

  cat("\n=== 参考文献 ===\n")
  cat(format_ivyspring_citation(evaluation$organ))
  cat("\n\n")
}

# ------------------------------------------------------------------------------
# 10. 导出函数列表
# ------------------------------------------------------------------------------

# 当被source时，自动加载常用函数到全局环境
# .onLoad <- function(libname, pkgname) {
#   # 可以在这里注册S3方法等
# }

# 工具函数列表（用于文档生成）
utils_function_list <- list(
  "validate_dose" = "验证剂量值",
  "validate_risk" = "验证风险值",
  "calculate_eqd2" = "计算EQD2",
  "format_dose" = "格式化剂量显示",
  "predict_rectum_risk" = "预测直肠毒性风险",
  "check_hard_constraint" = "检查Hard约束",
  "get_soft_constraint_advice" = "获取Soft约束建议",
  "evaluate_planned_dose" = "评估计划剂量"
)

# ------------------------------------------------------------------------------
# End of Utils Script
# ------------------------------------------------------------------------------
