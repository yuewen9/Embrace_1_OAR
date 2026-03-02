# ==============================================================================
# EMBRACE 器官毒性数据分析 - Legacy Table Cleanup
# ==============================================================================
# 状态: legacy
# 原因: 该脚本基于 v0.0.1 的混合证据逻辑，会把观察值、模型值和推导值混写。
# 在 v0.0.2 之后，它不再用于 SOP 正式输出。
# 如确需查看旧版产物，请显式调用 run_legacy_table_cleanup()，并仅作内部参考。
# ==============================================================================

legacy_table_cleanup_notice <- function() {
  message(
    paste(
      "scripts/02_table_cleanup.R is legacy and disabled for the v0.0.2 SOP pipeline.",
      "Use scripts/03_clinical_tables.R for authoritative SOP outputs."
    )
  )
}

run_legacy_table_cleanup <- function() {
  legacy_table_cleanup_notice()
  invisible(list(
    status = "legacy-disabled",
    reason = "Old cleanup flow mixed evidence layers and is no longer trusted for SOP output."
  ))
}

if (!interactive()) {
  legacy_table_cleanup_notice()
}
