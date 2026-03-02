# EMBRACE 器官毒性数据分析

## 项目概述

本项目用于分析和管理EMBRACE研究中四个关键器官（直肠、膀胱、阴道、胃肠道）的晚期毒性剂量-效应关系数据。

### 数据来源

| 器官 | 第一作者 | 年份 | 期刊 | PMID |
|------|----------|------|------|------|
| 直肠 | Mazeron | 2016 | Radiother Oncol | 27396811 |
| 膀胱 | Spampinato | 2021 | Radiother Oncol | 33545254 |
| 阴道 | Kirchheiner | 2016 | Radiother Oncol | 26780997 |
| GI | Spampinato | 2022 | IJROBP | 34678431 |

## 项目结构

```
Embrace_organ/
├── data/
│   ├── raw/              # 原始数据(手动录入)
│   └── processed/        # 处理后的数据
├── scripts/
│   ├── 01_data_import.R     # 数据导入与预处理
│   ├── 02_table_cleanup.R   # 表格清理与美化
│   ├── 03_clinical_tables.R # 临床规范表格生成
│   ├── 04_visualization.R   # 数据可视化
│   └── 99_utils.R           # 工具函数
├── output/
│   ├── tables/          # 输出表格
│   └── figures/         # 输出图形
├── reports/             # 分析报告
└── README.md            # 本文件
```

## 使用方法

### 1. 环境要求

- R >= 4.0.0
- RStudio (推荐)

### 2. 安装依赖

首次运行时，脚本会自动安装所需的R包。

主要依赖包：
- `tidyverse` - 数据处理
- `openxlsx` - Excel文件操作
- `ggplot2` - 数据可视化
- `kableExtra` - 表格美化
- `flextable` - Word表格生成

### 3. 运行脚本

按顺序运行脚本：

```r
# 设置工作目录
setwd("path/to/Embrace_organ")

# 1. 数据导入
source("scripts/01_data_import.R")

# 2. 表格清理与美化
source("scripts/02_table_cleanup.R")

# 3. 生成临床规范表格
source("scripts/03_clinical_tables.R")

# 4. 生成可视化图形
source("scripts/04_visualization.R")
```

## 输出说明

### 表格输出

| 文件名 | 描述 |
|--------|------|
| `EMBRACE_Clinical_Standard_Tables.xlsx` | 完整临床规范表(Excel格式) |
| `EMBRACE_Clinical_Standard_Guideline.docx` | 临床规范指南(Word格式) |
| `simplified_*.csv` | 各器官简化版数据表 |

### 图形输出

| 文件名 | 描述 |
|--------|------|
| `dose_response_*.png` | 剂量-响应曲线 |
| `time_trend_*.png` | 时间趋势图 |
| `constraint_comparison.png` | 约束层级对比 |
| `comprehensive_dashboard.png` | 综合仪表板 |

## 关键数据

### 剂量约束总结

| 器官 | 约束类型 | 剂量限制(EQD2) | 主要终点 |
|------|----------|----------------|----------|
| 直肠 | Hard | D2cm³ ≥ 75 Gy 不推荐 | 瘘(3年风险12.5%) |
| 直肠 | Soft | D2cm³ < 65 Gy 优选 | 出血风险减半 |
| 膀胱 | Soft | D2cm³ ≤ 75 Gy | 膀胱炎(4年风险8%) |
| 阴道 | Soft | RV-RP ≤ 65 Gy | 狭窄(2年风险21%) |
| GI | Soft | 按情景预测 | 5年风险1.6%-15.7% |

## 剂量说明

- 所有剂量均为 **EQD2** (α/β = 3 Gy)
- D2cm³: 2立方厘米体积接受的最大剂量
- RV-RP: 直肠阴道参考点

## 证据等级

所有推荐基于 **EMBRACE研究** (证据等级: 1B)
- EMBRACE为多中心前瞻性研究
- 样本量大，随访时间长
- 数据质量高

## 更新日志

| 日期 | 版本 | 更新内容 |
|------|------|----------|
| 2026-03-02 | 1.0 | 初始版本 |

## 引用

如果使用本项目数据，请引用原始EMBRACE研究文献：

```
Mazeron R, et al. Dose-volume effect relationships for late rectal
morbidity in patients treated with chemoradiation and MRI-guided
adaptive brachytherapy for locally advanced cervical cancer:
Results from the prospective EMBRACE study.
Radiother Oncol. 2016;120(3):412-419.
```

## 许可证

本项目仅供学术研究使用。

## 联系方式

如有问题或建议，请联系项目维护者。

---

**最后更新**: 2026-03-02
