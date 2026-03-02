# EMBRACE 器官毒性数据分析 - 快速开始指南

## 一、项目简介

本项目基于EMBRACE研究的四篇文献，提供宫颈放疗中四个关键器官（直肠、膀胱、阴道、胃肠道）的晚期毒性剂量-效应关系数据分析和临床规范工具。

### 支持的器官

| 器官 | 剂量指标 | 主要文献 | PMID |
|------|----------|----------|------|
| 直肠 | D2cm³ | Mazeron 2016 | 27396811 |
| 膀胱 | D2cm³ | Spampinato 2021 | 33545254 |
| 阴道 | RV-RP | Kirchheiner 2016 | 26780997 |
| GI | D2cm³ | Spampinato 2022 | 34678431 |

## 二、快速开始

### 1. 初始化项目（首次使用）

```r
# 在RStudio中运行
source("scripts/00_init.R")
```

这将创建：
- 项目目录结构
- 配置文件
- 数据模板
- PDF文献索引

### 2. 运行完整分析

```r
# 一键运行所有分析
source("run_analysis.R")
```

输出文件位于：
- `output/tables/` - Excel/Word临床规范表
- `output/figures/` - 可视化图形

### 3. 使用工具函数

```r
# 加载工具函数
source("scripts/99_utils.R")

# 评估计划剂量
evaluate_planned_dose("Rectum", 70, "D2cm³")

# 预测直肠风险
predict_rectum_risk(70)  # 返回G2-4风险
predict_rectum_risk(70, "G3-4")  # 返回G3-4风险

# 检查Hard约束
check_hard_constraint("Rectum", 75, "D2cm³")

# 获取Soft约束建议
get_soft_constraint_advice("Rectum", 65, "D2cm³")

# 格式化文献引用
format_ivyspring_citation("Rectum")
```

## 三、临床约束摘要

### 直肠约束

| 约束类型 | 剂量限制 | 主要终点 | 风险 |
|----------|----------|----------|------|
| **Hard** | D2cm³ ≥ 75 Gy | 瘘 | 3年 12.5% |
| **Soft** | D2cm³ < 65 Gy | 出血 | 优选 |
| **Soft** | D2cm³ = 70 Gy | 总毒性 | 10.2% |

### 膀胱约束

| 约束类型 | 剂量限制 | 主要终点 | 风险 |
|----------|----------|----------|------|
| **Soft** | D2cm³ ≤ 75 Gy | 膀胱炎 | 4年 8% |
| **Soft** | D2cm³ = 80 Gy | 膀胱炎 | 4年 13% |
| **Soft** | D2cm³ = 90 Gy | 出血 | 4年 7.5% |

### 阴道约束

| 约束类型 | 剂量限制 | 主要终点 | 风险 |
|----------|----------|----------|------|
| **Soft** | RV-RP ≤ 65 Gy | 狭窄 | 2年 21% |
| **Soft** | RV-RP = 75 Gy | 狭窄 | 2年 27% |

### GI约束

| 情景 | 剂量参数 | G≥3 风险 | G≥2 风险 |
|------|----------|----------|----------|
| Low intensity | 45Gy EBRT + D2cm³=60Gy | 1.6% | 17.3% |
| High intensity | 50Gy EBRT + D2cm³=70Gy | 10.1% | 28.0% |

## 四、项目结构

```
Embrace_organ/
├── run_analysis.R          # 一键运行所有分析
├── scripts/
│   ├── 00_init.R          # 初始化脚本
│   ├── 01_data_import.R   # 数据导入
│   ├── 02_table_cleanup.R # 表格美化
│   ├── 03_clinical_tables.R # 临床表生成
│   ├── 04_visualization.R # 可视化
│   └── 99_utils.R         # 工具函数
├── data/
│   ├── raw/               # 原始数据/PDF
│   └── processed/         # 处理后数据
├── output/
│   ├── tables/            # 输出表格
│   └── figures/           # 输出图形
└── embrace/               # PDF文献
    ├── late rectal morbidity.pdf
    ├── bladder fistula, bleeding and cystitis.pdf
    ├── vaginal stenosis.pdf
    └── severity and persistency of late gastrointestinal.pdf
```

## 五、常用函数参考

### 剂量评估

```r
# 评估计划剂量
result <- evaluate_planned_dose(器官, 剂量, 剂量指标)
# 例如: evaluate_planned_dose("Rectum", 70, "D2cm³")
```

### 风险预测

```r
# 直肠风险预测
predict_rectum_risk(剂量, 分级)
predict_rectum_risk(70)           # G2-4风险
predict_rectum_risk(70, "G3-4")   # G3-4风险

# 阴道狭窄预测
predict_vagina_stenosis(RV_RP剂量)
```

### 约束检查

```r
# Hard约束检查
check_hard_constraint(器官, 剂量, 剂量指标)

# Soft约束建议
get_soft_constraint_advice(器官, 剂量, 剂量指标)
```

### 文献引用

```r
# 格式化IvySpring格式引用
format_ivyspring_citation("Rectum")
format_ivyspring_citation("Bladder")
```

## 六、数据字段说明

| 字段 | 说明 | 示例 |
|------|------|------|
| organ | 器官名称 | "Rectum" |
| dose_metric | 剂量指标 | "D2cm³" |
| dose_value_gy | 剂量值(EQD2) | 70 |
| constraint_level | 约束层级 | "Hard/Soft" |
| grade | 毒性分级 | "G≥2/G≥3" |
| endpoint | 毒性终点 | "Bleeding" |
| risk_3yr | 3年风险(%) | 10.2 |

## 七、剂量说明

- **EQD2**: α/β = 3 Gy (用于OAR)
- **D2cm³**: 2立方厘米体积接受的最大剂量
- **RV-RP**: 直肠阴道参考点 (ICRU 89)

## 八、常见问题

### Q: 如何添加新的数据？

A: 编辑 `data/raw/` 下的模板CSV文件，然后重新运行 `01_data_import.R`

### Q: 如何修改图形样式？

A: 编辑 `scripts/04_visualization.R` 中的 `EMBRACE_THEME` 和 `COLOR_PALETTES`

### Q: 如何导出其他格式？

A: 使用 `export_to_excel()`, `export_to_csv()`, `export_to_json()` 函数

### Q: 数据来源是什么？

A: 所有数据来自EMBRACE研究的四篇前瞻性多中心文献，详见 `embrace/` 目录下的PDF文件

## 九、引用

如果使用本项目数据或代码，请引用：

```
Mazeron R, et al. Dose-volume effect relationships for late
rectal morbidity in patients treated with chemoradiation and
MRI-guided adaptive brachytherapy for locally advanced
cervical cancer: Results from the prospective EMBRACE study.
Radiother Oncol. 2016;120(3):412-419.
```

## 十、更新日志

| 版本 | 日期 | 更新内容 |
|------|------|----------|
| 1.0 | 2026-03-02 | 初始版本 |

---

**最后更新**: 2026-03-02
**联系方式**: 见项目README
