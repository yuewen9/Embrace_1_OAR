# EMBRACE 器官毒性数据分析

## 项目概述

本项目用于整理 EMBRACE 研究中四个关键器官的晚期毒性剂量-效应证据，并生成适合科室 SOP 使用的主表、正文草案和数字化附录。

当前工作分为两个版本层级：
- `v0.0.1`：原始项目快照，保留旧版脚本和旧版输出
- `v0.0.2`：SOP 清理版，只保留作者明示值进入主表，并把不同统计口径分开

## v0.0.2 核心原则

- SOP 主表只使用作者明示的数值
- 不把 `KM/actuarial`、`prevalence`、作者模型值、情景预测值混成同一类年度风险
- 缺失的年度数值不做项目内插，不伪造“完整 2-5 年表”
- 需要曲线数字化的数据进入独立附录，不进入当前主表
- 旧版图表和旧版 HTML/CSV 输出统一归档到 `output/legacy/`

## 当前文件角色

- `scripts/01_data_import.R`: 作者明示证据结构化导入
- `scripts/03_clinical_tables.R`: SOP 主表、Word 草案、Markdown 正文草案生成
- `scripts/05_digitization_appendix.R`: 数字化附录模板生成
- `scripts/06_archive_legacy_outputs.R`: 旧版输出归档
- `scripts/02_table_cleanup.R`: legacy，已停用
- `scripts/04_visualization.R`: legacy，已停用

## 数据来源

| 器官 | 第一作者 | 年份 | 期刊 | PMID |
|------|----------|------|------|------|
| Rectum | Mazeron | 2016 | Radiother Oncol | 27396811 |
| Bladder | Spampinato | 2021 | Radiother Oncol | 33545254 |
| Vagina | Kirchheiner | 2016 | Radiother Oncol | 26780997 |
| GI | Spampinato | 2022 | Int J Radiat Oncol Biol Phys | 34678431 |

## v0.0.2 输出重点

| 文件 | 用途 |
|------|------|
| `output/tables/EMBRACE_Clinical_Standard_Tables.xlsx` | SOP 主工作簿 |
| `output/tables/EMBRACE_Clinical_Standard_Guideline.docx` | Word 版科室规范草案 |
| `output/tables/EMBRACE_Clinical_Standard_Guideline_简化版.docx` | Word 版简化草案，用于病例讨论和快速沟通 |
| `output/tables/EMBRACE_SOP_Core_Text.md` | Markdown 正文草案 |
| `output/tables/EMBRACE_SOP_Core_Text_简化版.md` | Markdown 简化版正文 |
| `output/tables/EMBRACE_Digitization_Appendix.xlsx` | 曲线数字化附录模板 |
| `data/processed/embrace_all_data.rds` | 结构化证据数据 |
| `data/processed/digitization_queue.csv` | 数字化任务清单 |
| `output/legacy/` | 旧版输出归档目录 |

补充说明：
- `EMBRACE_Clinical_Standard_Tables.xlsx` 现包含 `职责分工`、`计划审核记录模板` 和 `计划审核记录单_打印版`
- `EMBRACE_Digitization_Appendix.xlsx` 现包含 `直肠优先任务`，优先用于 Rectum 2-5 年曲线数字化
- `EMBRACE_GI_Specific_vs_Pooled_Definition.md` / `.docx` 用于单独解释 GI 中 `specific toxicity risk` 与 `pooled toxicity risk` 的区别

## 使用方法

### 运行主流程

```r
source("run_analysis.R")
```

### 仅导入结构化证据

```r
source("scripts/01_data_import.R")
imported_data <- main_import_all()
save_imported_data(imported_data)
```

### 仅生成 SOP 表格与正文草案

```r
source("scripts/03_clinical_tables.R")
main_generate_clinical_tables()
```

### 仅生成数字化附录模板

```r
source("scripts/05_digitization_appendix.R")
main_build_digitization_appendix()
```

### 仅归档旧版输出

```r
source("scripts/06_archive_legacy_outputs.R")
archive_legacy_outputs()
```

## 工具函数

```r
source("scripts/99_utils.R")
get_authoritative_records("Rectum")
get_sop_summary()
evaluate_planned_dose("Rectum", 70, "D2cm3")
format_ivyspring_citation("Bladder")
```

注意：
- `predict_rectum_risk()` 和 `predict_vagina_stenosis()` 在 `v0.0.2` 已停用
- 原因是旧版实现属于项目推算，不适合作为 SOP 正式依据

## 当前边界

- Rectum：作者明示的主量化点为 3 年 KM 和 3 年模型点
- Bladder：作者明示的主量化点为 4 年 actuarial / PRO
- Vagina：作者明示的主量化点为 2 年 actuarial 和模型点
- GI：作者明示的主量化点为 5 年情景预测表及少量正文分层陈述

## GI 术语边界

- `specific toxicity risk`：作者针对单一终点分别报告的风险，如 `diarrhea`、`proctitis`、`bleeding`、`flatulence`
- `pooled toxicity risk`：作者定义的 `pooled/composite endpoint`，如 `pooled G>=2`、`pooled G>=3`
- `pooled` 不等于各单项终点风险的算术和
- 引用 `low/high intensity` 时，需同时带出 `EBRT + Rectum D2cm3 + Bowel D2cm3` 的组成条件

## 版本记录

| 版本 | 日期 | 说明 |
|------|------|------|
| v0.0.1 | 2026-03-02 | 原始项目快照 |
| v0.0.2 | 2026-03-02 | SOP 清理版，作者明示值优先 |
