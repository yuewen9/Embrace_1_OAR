# ==============================================================================
# EMBRACE 器官毒性数据分析 - 工具函数 (v0.0.2)
# ==============================================================================
# 说明:
# 1. 本文件不再提供项目自拟风险预测函数
# 2. 仅提供作者明示数据的查询、摘要和非外推式计划评估
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(here)
})

load_embrace_processed_data <- function() {
  readRDS(here::here("data", "processed", "embrace_all_data.rds"))
}

get_authoritative_records <- function(organ = NULL, include_appendix = FALSE) {
  data <- load_embrace_processed_data()$all %>%
    filter(author_reported)

  if (!is.null(organ)) {
    data <- data %>% filter(.data$organ == organ)
  }

  if (!include_appendix) {
    data <- data %>% filter(usable_for_sop_main)
  }

  data
}

get_sop_summary <- function() {
  tibble::tibble(
    organ = c("Rectum", "Bladder", "Vagina", "GI", "GI"),
    type = c("Hard", "Soft", "Soft", "Scenario", "Scenario"),
    note = c(
      "Rectum D2cm3 >=75 Gy not recommended; 3-year fistula G>=2 12.5%",
      "Bladder D2cm3 <=75 Gy is a reference starting point; 4-year cystitis G>=2 8%",
      "RV-RP <=65 Gy is the author planning aim; model 2-year stenosis G>=2 20%",
      "GI low-intensity scenario: 5-year pooled G>=3 1.6%, pooled G>=2 17.3%",
      "GI high-intensity scenario: 5-year pooled G>=3 10.1%, pooled G>=2 28.0%"
    )
  )
}

format_ivyspring_citation <- function(organ) {
  literature <- read_csv(here::here("data", "processed", "literature_info.csv"), show_col_types = FALSE)
  row <- literature %>% filter(.data$organ == organ)
  if (nrow(row) != 1) {
    stop("Unknown organ: ", organ)
  }

  sprintf(
    "%s et al. %s %s. doi:%s. PMID:%s",
    row$first_author,
    row$journal,
    row$year,
    row$doi,
    row$pmid
  )
}

predict_rectum_risk <- function(...) {
  stop("predict_rectum_risk() was removed in v0.0.2. Use author-reported anchors from get_authoritative_records('Rectum').")
}

predict_vagina_stenosis <- function(...) {
  stop("predict_vagina_stenosis() was removed in v0.0.2. Use author-reported anchors from get_authoritative_records('Vagina').")
}

check_hard_constraint <- function(organ, dose, metric = "D2cm3") {
  if (organ == "Rectum" && metric == "D2cm3") {
    if (dose >= 75) {
      return(list(pass = FALSE, message = "Exceeds rectum hard warning threshold (>=75 Gy)", evidence = "3-year fistula G>=2: 12.5%"))
    }
    return(list(pass = TRUE, message = "Below rectum hard warning threshold", evidence = "Threshold anchor from Mazeron 2016"))
  }

  list(pass = TRUE, message = "No hard threshold encoded for this organ/metric", evidence = "Use organ-specific SOP summary")
}

get_soft_constraint_advice <- function(organ, dose, metric = "D2cm3") {
  if (organ == "Rectum" && metric == "D2cm3") {
    if (dose < 65) {
      return(list(level = "Preferred", advice = "Below 65 Gy. Authors report lower rectal toxicity qualitatively; model anchors are available at 60 and 65 Gy."))
    }
    if (dose < 75) {
      return(list(level = "Caution", advice = "Between 65 and 75 Gy. Stay aware of the 3-year model anchors: 65/70/75 Gy -> 7.9/10.2/13.1% for G2-4 overall rectal morbidity."))
    }
    return(list(level = "Avoid if possible", advice = "At or above 75 Gy. Crosses the rectum hard warning threshold."))
  }

  if (organ == "Bladder" && metric == "D2cm3") {
    if (dose <= 75) {
      return(list(level = "Reference", advice = "75 Gy is the main author-reported reference point for 4-year cystitis G>=2 risk (8%)."))
    }
    if (dose <= 80) {
      return(list(level = "Escalated", advice = "80 Gy corresponds to a 4-year cystitis G>=2 risk of 13% in the author data."))
    }
    return(list(level = "Higher-risk zone", advice = "Above 80 Gy, evidence is sparse and endpoint-specific. Review cystitis, bleeding and PRO tables separately."))
  }

  if (organ == "Vagina" && metric == "RV-RP") {
    if (dose <= 65) {
      return(list(level = "Planning aim", advice = "At or below 65 Gy, the author planning aim anchor is 20% modeled 2-year stenosis G>=2 risk."))
    }
    return(list(level = "Dose escalation", advice = "Above 65 Gy, author model anchors rise to 27% at 75 Gy, 34% at 85 Gy and 43% at 95 Gy."))
  }

  list(level = "Scenario-based", advice = "For GI, use the scenario tables instead of a single numeric soft threshold.")
}

evaluate_planned_dose <- function(organ, planned_dose, metric = "D2cm3") {
  list(
    organ = organ,
    planned_dose = planned_dose,
    metric = metric,
    hard_constraint = check_hard_constraint(organ, planned_dose, metric),
    soft_constraint = get_soft_constraint_advice(organ, planned_dose, metric)
  )
}
