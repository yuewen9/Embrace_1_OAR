# EMBRACE 器官毒性数据分析 - 快速开始

## v0.0.2 目标

当前版本面向科室 SOP：
- 只使用作者明示值
- 分开呈现观察值、作者模型值和情景预测值
- 建立独立的数字化附录任务队列
- 将旧版输出归档出主目录
- 不再提供项目自拟风险预测

## 一键运行

```r
source("run_analysis.R")
```

生成结果：
- `output/tables/EMBRACE_Clinical_Standard_Tables.xlsx`
- `output/tables/EMBRACE_Clinical_Standard_Guideline.docx`
- `output/tables/EMBRACE_Clinical_Standard_Guideline_简化版.docx`
- `output/tables/EMBRACE_SOP_Core_Text.md`
- `output/tables/EMBRACE_SOP_Core_Text_简化版.md`
- `output/tables/EMBRACE_Digitization_Appendix.xlsx`

其中：
- `EMBRACE_Clinical_Standard_Tables.xlsx` 包含 `计划审核记录模板` 与 `计划审核记录单_打印版`
- `EMBRACE_Digitization_Appendix.xlsx` 包含 `直肠优先任务`
- `EMBRACE_GI_Specific_vs_Pooled_Definition.md` / `.docx` 用于解释 GI 中单项终点风险与 pooled/composite 风险的区别

## 常用函数

```r
source("scripts/99_utils.R")

get_authoritative_records("Rectum")
get_authoritative_records("GI", include_appendix = TRUE)
get_sop_summary()
evaluate_planned_dose("Vagina", 65, "RV-RP")
```

## 临床上应如何读表

- `author_observed`：作者直接报告的观察值
- `author_model`：作者直接给出的模型点
- `author_scenario`：作者直接给出的情景预测
- `usable_for_sop_main = Yes`：可直接进入 SOP 主表
- `usable_for_sop_main = No`：仅用于附录、方法说明或后续数字化任务

### GI 补充说明

- `specific toxicity risk`：单一终点风险，如 `diarrhea G>=2`、`proctitis G>=2`、`bleeding G>=2`
- `pooled toxicity risk`：作者定义的 `pooled/composite` 终点风险，如 `pooled G>=2`、`pooled G>=3`
- `pooled` 反映总体 GI 风险，不等于多个单项终点风险相加
- `low/high intensity` 必须连同 `EBRT + Rectum D2cm3 + Bowel D2cm3` 条件一起解读

## 当前推荐的主表边界

| 器官 | 建议写入 SOP 的主量化点 |
|------|------------------------|
| Rectum | 3y KM + 3y 模型锚点 |
| Bladder | 4y actuarial + 4y PRO |
| Vagina | 2y actuarial + 2y 模型锚点 |
| GI | 5y 情景预测 |

## legacy 脚本说明

以下脚本保留但不再用于正式输出：
- `scripts/02_table_cleanup.R`
- `scripts/04_visualization.R`

旧版输出已归档到：
- `output/legacy/tables/`
- `output/legacy/figures/`

## 不再推荐的旧用法

以下函数在 `v0.0.2` 停用：
- `predict_rectum_risk()`
- `predict_vagina_stenosis()`

原因：旧版属于项目推算，不适合当作正式规范依据。
