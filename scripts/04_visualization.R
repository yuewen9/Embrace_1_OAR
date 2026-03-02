# ==============================================================================
# EMBRACE 器官毒性数据分析 - Legacy Visualization
# ==============================================================================
# 状态: legacy
# 原因: v0.0.1 图形将不同证据层级和不同统计口径画在同一张图上。
# 这类图形不应用于正式 SOP 或方法学定稿。
# 若后续需要新版图形，应基于 v0.0.2 结构化证据重新设计。
# ==============================================================================

legacy_visualization_notice <- function() {
  message(
    paste(
      "scripts/04_visualization.R is legacy and disabled for the v0.0.2 SOP pipeline.",
      "Do not use legacy figures as formal SOP evidence."
    )
  )
}

run_legacy_visualization <- function() {
  legacy_visualization_notice()
  invisible(list(
    status = "legacy-disabled",
    reason = "Legacy figures mixed KM, prevalence, scenario prediction and model values."
  ))
}

if (!interactive()) {
  legacy_visualization_notice()
}
