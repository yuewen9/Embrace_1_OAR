# ==============================================================================
# EMBRACE 器官毒性数据分析 - 主运行脚本
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 一键运行所有EMBRACE数据分析流程
#
# 用法: source("run_analysis.R")
# ==============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("EMBRACE 器官毒性数据分析 - 完整分析流程", "\n")
cat(strrep("=", 80), "\n")
cat("\n开始时间:", Sys.time(), "\n\n")

# 记录开始时间
start_time <- Sys.time()

# ------------------------------------------------------------------------------
# 步骤 1: 初始化项目环境
# ------------------------------------------------------------------------------

cat("[步骤 1/5] 初始化项目环境...\n")

source("scripts/00_init.R")

cat("环境初始化完成\n\n")

# ------------------------------------------------------------------------------
# 步骤 2: 导入数据
# ------------------------------------------------------------------------------

cat("[步骤 2/5] 导入EMBRACE数据...\n")

source("scripts/01_data_import.R")

cat("数据导入完成\n\n")

# ------------------------------------------------------------------------------
# 步骤 3: 清理和美化表格
# ------------------------------------------------------------------------------

cat("[步骤 3/5] 清理和美化表格...\n")

source("scripts/02_table_cleanup.R")

cat("表格美化完成\n\n")

# ------------------------------------------------------------------------------
# 步骤 4: 生成临床规范表格
# ------------------------------------------------------------------------------

cat("[步骤 4/5] 生成临床规范表格...\n")

source("scripts/03_clinical_tables.R")

cat("临床规范表格生成完成\n\n")

# ------------------------------------------------------------------------------
# 步骤 5: 生成可视化图形
# ------------------------------------------------------------------------------

cat("[步骤 5/5] 生成可视化图形...\n")

source("scripts/04_visualization.R")

cat("可视化图形生成完成\n\n")

# ------------------------------------------------------------------------------
# 分析完成摘要
# ------------------------------------------------------------------------------

cat("\n")
cat(strrep("=", 80), "\n")
cat("分析完成!", "\n")
cat(strrep("=", 80), "\n\n")

# 计算运行时间
end_time <- Sys.time()
duration <- difftime(end_time, start_time, units = "secs")

cat("运行时间:", round(as.numeric(duration), 2), "秒\n\n")

# 输出文件清单
cat("生成的文件:\n")
cat("-" %R% 60, "\n")

# 表格文件
if (file.exists("output/tables/EMBRACE_Clinical_Standard_Tables.xlsx")) {
  file_info <- file.info("output/tables/EMBRACE_Clinical_Standard_Tables.xlsx")
  cat(sprintf("[Excel] EMBRACE_Clinical_Standard_Tables.xlsx (%.1f KB)\n",
              file_info$size / 1024))
}

if (file.exists("output/tables/EMBRACE_Clinical_Standard_Guideline.docx")) {
  file_info <- file.info("output/tables/EMBRACE_Clinical_Standard_Guideline.docx")
  cat(sprintf("[Word]  EMBRACE_Clinical_Standard_Guideline.docx (%.1f KB)\n",
              file_info$size / 1024))
}

# 图形文件
figure_files <- list.files("output/figures", pattern = "\\.(png|pdf)$", full.names = TRUE)
if (length(figure_files) > 0) {
  cat(sprintf("\n[图形] 共 %d 个文件\n", length(figure_files)))
}

cat("\n")

# 快速查看关键数据
cat("关键数据摘要:\n")
cat("-" %R% 60, "\n")

if (exists("imported_data") && !is.null(imported_data)) {
  cat(sprintf("直肠数据: %d 条记录\n", nrow(imported_data$rectum)))
  cat(sprintf("膀胱数据: %d 条记录\n", nrow(imported_data$bladder)))
  cat(sprintf("阴道数据: %d 条记录\n", nrow(imported_data$vagina)))
  cat(sprintf("GI数据: %d 条记录\n", nrow(imported_data$gi)))
}

cat("\n")

# 显示约束建议
cat("临床约束建议:\n")
cat("-" %R% 60, "\n")
cat("直肠:\n")
cat("  - Hard约束: D2cm³ ≥ 75 Gy 不推荐 (瘘风险 12.5%)\n")
cat("  - Soft约束: D2cm³ < 65 Gy 优选\n")

cat("\n膀胱:\n")
cat("  - Soft约束: D2cm³ ≤ 75 Gy 参考 (膀胱炎 8%)\n")
cat("  - 剂量递增: D2cm³ = 80 Gy 可接受 (膀胱炎 13%)\n")

cat("\n阴道:\n")
cat("  - Soft约束: RV-RP ≤ 65 Gy 推荐 (狭窄 20%)\n")

cat("\nGI:\n")
cat("  - Low intensity: G≥3 风险 1.6%\n")
cat("  - High intensity: G≥3 风险 10.1%\n")

cat("\n")
cat(strrep("=", 80), "\n")
cat("分析完成! 请查看 output/ 目录获取结果。\n")
cat(strrep("=", 80), "\n\n")

# 加载工具函数到环境
source("scripts/99_utils.R")

cat("工具函数已加载，可以使用以下函数:\n")
cat("  - evaluate_planned_dose()  # 评估计划剂量\n")
cat("  - predict_rectum_risk()    # 预测直肠风险\n")
cat("  - check_hard_constraint()  # 检查Hard约束\n")
cat("  - format_ivyspring_citation() # 格式化文献引用\n\n")
