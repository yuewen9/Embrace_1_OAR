# ==============================================================================
# EMBRACE 器官毒性数据分析 - 数据导入与预处理 (v0.0.2)
# ==============================================================================
# 目标:
# 1. 仅保留作者明示的数值化结果作为结构化数据
# 2. 显式区分观察值、作者模型值、作者情景值、粗发生率与患病率
# 3. 为 SOP 主表提供可审计的数据基础
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(here)
  library(fs)
})

literature_info <- tibble(
  organ = c("Rectum", "Bladder", "Vagina", "GI"),
  first_author = c("Mazeron", "Spampinato", "Kirchheiner", "Spampinato"),
  year = c(2016, 2021, 2016, 2022),
  journal = c("Radiother Oncol", "Radiother Oncol", "Radiother Oncol", "Int J Radiat Oncol Biol Phys"),
  doi = c(
    "10.1016/j.radonc.2016.06.006",
    "10.1016/j.radonc.2021.01.019",
    "10.1016/j.radonc.2015.12.025",
    "10.1016/j.ijrobp.2021.09.044"
  ),
  pmid = c(27396811, 33545254, 26780997, 34678431),
  max_author_timepoint_year = c(3, 4, 2, 5),
  primary_dose_metric = c("D2cm3", "D2cm3", "RV-RP", "Scenario-based"),
  grading_system = c("CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0 + EORTC")
)

new_record <- function(
  organ,
  source,
  endpoint,
  grade,
  statistic_type,
  evidence_source_type,
  dose_metric = NA_character_,
  dose_value_gy = NA_real_,
  dose_group = NA_character_,
  suborgan = NA_character_,
  constraint_level = NA_character_,
  constraint_type = NA_character_,
  risk_2yr = NA_real_,
  risk_3yr = NA_real_,
  risk_4yr = NA_real_,
  risk_5yr = NA_real_,
  author_reported = TRUE,
  usable_for_sop_main = TRUE,
  definition = NA_character_,
  notes = NA_character_,
  reference = NA_character_
) {
  tibble(
    organ = organ,
    suborgan = suborgan,
    source = source,
    dose_metric = dose_metric,
    dose_value_gy = dose_value_gy,
    dose_group = dose_group,
    dose_unit = "EQD2",
    constraint_level = constraint_level,
    constraint_type = constraint_type,
    grade = grade,
    endpoint = endpoint,
    statistic_type = statistic_type,
    evidence_source_type = evidence_source_type,
    author_reported = author_reported,
    usable_for_sop_main = usable_for_sop_main,
    risk_2yr = risk_2yr,
    risk_3yr = risk_3yr,
    risk_4yr = risk_4yr,
    risk_5yr = risk_5yr,
    definition = definition,
    notes = notes,
    reference = reference
  )
}

import_rectum_data <- function() {
  ref <- "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"

  bind_rows(
    new_record(
      organ = "Rectum",
      source = "Mazeron 2016",
      endpoint = "Fistula",
      grade = "G>=2",
      statistic_type = "KM actuarial",
      evidence_source_type = "author_observed",
      dose_metric = "D2cm3",
      dose_group = ">=75 Gy",
      dose_value_gy = 75,
      constraint_level = "Hard",
      constraint_type = "Threshold warning",
      risk_3yr = 12.5,
      definition = "Rectal fistula",
      notes = "3-year KM actuarial estimate for >=75 Gy group; comparator 0-2.7% in lower-dose groups",
      reference = ref
    ),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G2-4", "Author model", "author_model",
      dose_metric = "D2cm3", dose_value_gy = 60, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_3yr = 6.0, definition = "Probit model predicted probability", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G2-4", "Author model", "author_model",
      dose_metric = "D2cm3", dose_value_gy = 65, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_3yr = 7.9, definition = "Probit model predicted probability", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G2-4", "Author model", "author_model",
      dose_metric = "D2cm3", dose_value_gy = 70, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_3yr = 10.2, definition = "Probit model predicted probability", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G2-4", "Author model", "author_model",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_3yr = 13.1, definition = "Probit model predicted probability", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G2-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 10.3, definition = "Whole-cohort 3-year KM actuarial estimate", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Overall rectal morbidity", "G3-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 2.3, definition = "Whole-cohort 3-year KM actuarial estimate", reference = ref),
    new_record("Rectum", "Mazeron 2016", "Bleeding", "G2-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 5.4, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Bleeding", "G3-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 1.4, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Proctitis", "G2-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 5.8, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Proctitis", "G3-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 0.6, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Fistula", "G2-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 1.4, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Fistula", "G3-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 0.6, reference = ref),
    new_record("Rectum", "Mazeron 2016", "Stenosis", "G2-4", "KM actuarial", "author_observed",
      constraint_level = "Observed", risk_3yr = 0.8, reference = ref),
    new_record(
      organ = "Rectum",
      source = "Mazeron 2016",
      endpoint = "Bleeding",
      grade = "G>=2",
      statistic_type = "Prevalence",
      evidence_source_type = "author_observed",
      constraint_level = "Observed",
      risk_5yr = 4.8,
      usable_for_sop_main = FALSE,
      definition = "5-year prevalence, not KM annual risk",
      notes = "Can be cited in appendix only; 2-5 year same-scale KM values are not tabulated by the authors",
      reference = ref
    )
  )
}

import_bladder_data <- function() {
  ref <- "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"

  bind_rows(
    new_record("Bladder", "Spampinato 2021", "Cystitis", "G>=2", "Actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "Soft", constraint_type = "Reference starting point",
      risk_4yr = 8.0, definition = "4-year actuarial estimate", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Cystitis", "G>=2", "Actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 80, constraint_level = "Soft", constraint_type = "Dose escalation anchor",
      risk_4yr = 13.0, definition = "4-year actuarial estimate", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Bleeding", "G>=2", "Actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "Soft", constraint_type = "Dose-response anchor",
      risk_4yr = 1.5, definition = "4-year actuarial estimate", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Bleeding", "G>=2", "Actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 90, constraint_level = "Soft", constraint_type = "Dose-response anchor",
      risk_4yr = 7.5, definition = "4-year actuarial estimate", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Fistula", "G>=2", "Crude incidence", "author_observed",
      dose_metric = "D2cm3", dose_group = "<80 Gy", constraint_level = "Observed", constraint_type = "Grouped incidence",
      risk_4yr = 0.3, usable_for_sop_main = FALSE,
      definition = "Crude incidence only; KM not reported because events were sparse", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Fistula", "G>=2", "Crude incidence", "author_observed",
      dose_metric = "D2cm3", dose_group = "80-85 Gy", constraint_level = "Observed", constraint_type = "Grouped incidence",
      risk_4yr = 2.0, usable_for_sop_main = FALSE,
      definition = "Crude incidence only; KM not reported because events were sparse", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Fistula", "G>=2", "Crude incidence", "author_observed",
      dose_metric = "D2cm3", dose_group = ">85 Gy", constraint_level = "Observed", constraint_type = "Grouped incidence",
      risk_4yr = 1.4, usable_for_sop_main = FALSE,
      definition = "Crude incidence only; KM not reported because events were sparse", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Pain", "Very much", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 5.0, definition = "EORTC CX24 very much pain", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Pain", "Very much", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_group = ">85 Gy", constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 15.0, definition = "EORTC CX24 very much pain", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Difficulty voiding", "Very much", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 3.0, definition = "EORTC CX24 very much difficulty voiding", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Difficulty voiding", "Very much", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_group = ">85 Gy", constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 11.0, definition = "EORTC CX24 very much difficulty voiding", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Difficulty voiding", ">=Quite a bit", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_value_gy = 75, constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 14.0, definition = "EORTC CX24 >= quite a bit difficulty voiding", reference = ref),
    new_record("Bladder", "Spampinato 2021", "Difficulty voiding", ">=Quite a bit", "PRO actuarial estimate", "author_observed",
      dose_metric = "D2cm3", dose_group = ">85 Gy", constraint_level = "PRO", constraint_type = "EORTC CX24",
      risk_4yr = 21.0, definition = "EORTC CX24 >= quite a bit difficulty voiding", reference = ref)
  )
}

import_vagina_data <- function() {
  ref <- "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"

  bind_rows(
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Actuarial estimate", "author_observed",
      constraint_level = "Observed", risk_2yr = 21.0,
      definition = "Whole-cohort 2-year actuarial estimate", reference = ref),
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Author model", "author_model",
      dose_metric = "RV-RP", dose_value_gy = 55, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_2yr = 16.0, definition = "Model-predicted probability", reference = ref),
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Author model", "author_model",
      dose_metric = "RV-RP", dose_value_gy = 65, constraint_level = "Soft", constraint_type = "Planning aim anchor",
      risk_2yr = 20.0, definition = "Model-predicted probability at author planning aim", notes = "Authors suggest <=65 Gy as planning aim", reference = ref),
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Author model", "author_model",
      dose_metric = "RV-RP", dose_value_gy = 75, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_2yr = 27.0, definition = "Model-predicted probability", reference = ref),
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Author model", "author_model",
      dose_metric = "RV-RP", dose_value_gy = 85, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_2yr = 34.0, definition = "Model-predicted probability", reference = ref),
    new_record("Vagina", "Kirchheiner 2016", "Stenosis", "G>=2", "Author model", "author_model",
      dose_metric = "RV-RP", dose_value_gy = 95, constraint_level = "Model-based", constraint_type = "Dose-response anchor",
      risk_2yr = 43.0, definition = "Model-predicted probability", reference = ref)
  )
}

import_gi_data <- function() {
  ref <- "Spampinato S, et al. Int J Radiat Oncol Biol Phys. 2022;112:178-188"

  bind_rows(
    new_record("GI", "Spampinato 2022", "Pooled G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 1.6,
      definition = "5-year predicted risk", notes = "EBRT 45 Gy; Rectum D2cm3 60 Gy; Bowel D2cm3 50 Gy", reference = ref),
    new_record("GI", "Spampinato 2022", "Diarrhea", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 6.9, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Proctitis", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 3.9, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Bleeding", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 4.1, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Flatulence", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 4.6, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=2", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 17.3, definition = "5-year predicted risk", reference = ref),

    new_record("GI", "Spampinato 2022", "Pooled G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 10.1,
      definition = "5-year predicted risk", notes = "EBRT 50 Gy; Rectum D2cm3 70 Gy; Bowel D2cm3 70 Gy", reference = ref),
    new_record("GI", "Spampinato 2022", "Diarrhea", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 20.2, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Proctitis", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 8.0, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Bleeding", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 8.6, definition = "5-year predicted risk", reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=2", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "Anus/rectum", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 28.0, definition = "5-year predicted risk", reference = ref),

    new_record("GI", "Spampinato 2022", "Sigmoid G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Sigmoid", dose_metric = "Scenario", dose_group = "Low intensity / LN negative", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 1.0, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Sigmoid G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Sigmoid", dose_metric = "Scenario", dose_group = "High intensity / LN negative", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 2.0, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Sigmoid G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Sigmoid", dose_metric = "Scenario", dose_group = "High intensity / LN positive", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 4.9, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Colon or small bowel G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Colon or small bowel", dose_metric = "Scenario", dose_group = "Low intensity", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 0.5, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Colon or small bowel G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "Colon or small bowel", dose_metric = "Scenario", dose_group = "High intensity", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 2.9, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "All", dose_metric = "Scenario", dose_group = "Low intensity / LN negative", constraint_level = "Scenario",
      constraint_type = "Low intensity", risk_5yr = 3.2, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "All", dose_metric = "Scenario", dose_group = "High intensity / LN negative", constraint_level = "Scenario",
      constraint_type = "High intensity", risk_5yr = 9.0, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=3", "G>=3", "Scenario prediction", "author_scenario",
      suborgan = "All", dose_metric = "Scenario", dose_group = "Very high intensity / LN positive", constraint_level = "Scenario",
      constraint_type = "Very high intensity", risk_5yr = 15.7, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Pooled G>=2", "G>=2", "Scenario prediction", "author_scenario",
      suborgan = "All", dose_metric = "Scenario", dose_group = "Very high intensity / LN positive", constraint_level = "Scenario",
      constraint_type = "Very high intensity", risk_5yr = 44.0, definition = "5-year predicted risk", usable_for_sop_main = FALSE, reference = ref),
    new_record("GI", "Spampinato 2022", "Bleeding", "G>=2", "Actuarial estimate", "author_observed",
      suborgan = "Anus/rectum", dose_metric = "Rectum D2cm3", dose_group = "<65 Gy", constraint_level = "Soft",
      constraint_type = "Dose-stratified KM statement", risk_5yr = 5.0, usable_for_sop_main = FALSE,
      definition = "5-year actuarial estimate reported in text as <5%", notes = "Stored as 5.0 for tabular handling; interpret as <5%", reference = ref),
    new_record("GI", "Spampinato 2022", "Bleeding", "G>=2", "Actuarial estimate", "author_observed",
      suborgan = "Anus/rectum", dose_metric = "Rectum D2cm3", dose_group = ">70 Gy", constraint_level = "Soft",
      constraint_type = "Dose-stratified KM statement", risk_5yr = 16.0, usable_for_sop_main = FALSE,
      definition = "5-year actuarial estimate", reference = ref)
  )
}

main_import_all <- function() {
  rectum_df <- import_rectum_data()
  bladder_df <- import_bladder_data()
  vagina_df <- import_vagina_data()
  gi_df <- import_gi_data()

  all_data <- bind_rows(rectum_df, bladder_df, vagina_df, gi_df) %>%
    mutate(across(where(is.character), ~ na_if(., "")))

  list(
    rectum = rectum_df,
    bladder = bladder_df,
    vagina = vagina_df,
    gi = gi_df,
    all = all_data,
    literature = literature_info
  )
}

save_imported_data <- function(imported_data, output_dir = here::here("data", "processed")) {
  fs::dir_create(output_dir, recurse = TRUE)

  saveRDS(imported_data, file.path(output_dir, "embrace_all_data.rds"))

  for (organ in c("rectum", "bladder", "vagina", "gi", "all")) {
    write_csv(imported_data[[organ]], file.path(output_dir, paste0("embrace_", organ, ".csv")))
  }

  write_csv(imported_data$literature, file.path(output_dir, "literature_info.csv"))
}

if (!interactive()) {
  imported_data <- main_import_all()
  save_imported_data(imported_data)
  cat("EMBRACE data import completed.\n")
}
