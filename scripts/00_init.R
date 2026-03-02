# ==============================================================================
# EMBRACE 器官毒性数据分析 - 初始化脚本
# ==============================================================================
# 作者: EMBRACE数据分析组
# 创建日期: 2026-03-02
# 描述: 项目初始化，包括环境配置、依赖安装、目录创建
#
# 用法: source("scripts/00_init.R")
# ==============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("EMBRACE 器官毒性数据分析 - 项目初始化", "\n")
cat(strrep("=", 80), "\n\n")

# ------------------------------------------------------------------------------
# 1. 设置项目路径
# ------------------------------------------------------------------------------

# 获取项目根目录
project_root <- here::here()
cat(">>> 项目根目录:", project_root, "\n\n")

# 设置工作目录
setwd(project_root)

# 添加脚本路径到搜索路径
script_path <- file.path(project_root, "scripts")
.libPaths(c(.libPaths(), script_path))

# ------------------------------------------------------------------------------
# 2. 创建目录结构
# ------------------------------------------------------------------------------

cat(">>> 创建目录结构\n")

# 定义需要创建的目录
directories <- c(
  "data/raw",
  "data/processed",
  "scripts",
  "output/tables",
  "output/figures",
  "output/reports",
  "reports",
  "logs"
)

# 创建目录
for (dir in directories) {
  dir_path <- file.path(project_root, dir)
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
    cat(sprintf("  [创建] %s\n", dir))
  } else {
    cat(sprintf("  [存在] %s\n", dir))
  }
}

cat("\n")

# ------------------------------------------------------------------------------
# 3. 安装和加载依赖包
# ------------------------------------------------------------------------------

cat(">>> 检查和安装依赖包\n\n")

# 定义所有需要的包
all_packages <- list(
  # 核心数据处理
  core = c(
    "tidyverse",
    "here",
    "fs"
  ),

  # 数据导入/导出
  io = c(
    "readxl",
    "writexl",
    "openxlsx",
    "haven"
  ),

  # 表格生成
  tables = c(
    "knitr",
    "kableExtra",
    "gt",
    "flextable",
    "huxtable",
    "reactable"
  ),

  # 数据可视化
  visualization = c(
    "ggplot2",
    "ggrepel",
    "ggsci",
    "ggthemes",
    "scales",
    "gridExtra",
    "patchwork",
    "cowplot",
    "viridis",
    "RColorBrewer",
    "ggpattern",
    "ggdist"
  ),

  # 文档生成
  reporting = c(
    "rmarkdown",
    "officer",
    "flexdashboard",
    "tinytex"
  ),

  # 数据处理
  manipulation = c(
    "janitor",
    "stringr",
    "lubridate",
    "tidyr",
    "dplyr",
    "purrr"
  ),

  # 统计建模
  statistics = c(
    "broom",
    "parameters",
    "performance"
  )
)

# 合并所有包
required_packages <- unique(unlist(all_packages))

# 检查并安装缺失的包
cat(">>> 检查包依赖...\n")

missing_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]

if (length(missing_packages) > 0) {
  cat(sprintf("\n发现 %d 个缺失的包，正在安装...\n\n", length(missing_packages)))

  # 分批安装（避免一次性安装太多）
  batch_size <- 10
  n_batches <- ceiling(length(missing_packages) / batch_size)

  for (i in seq_len(n_batches)) {
    start_idx <- (i - 1) * batch_size + 1
    end_idx <- min(i * batch_size, length(missing_packages))
    batch <- missing_packages[start_idx:end_idx]

    cat(sprintf("  [%d/%d] 安装: %s\n", i, n_batches, paste(batch, collapse = ", ")))

    tryCatch({
      install.packages(batch, repos = "https://cloud.r-project.org/", quiet = TRUE)
    }, error = function(e) {
      cat(sprintf("    [警告] 安装失败: %s\n", e$message))
    })
  }

  cat("\n安装完成!\n")
} else {
  cat("  所有依赖包已安装\n\n")
}

# 加载核心包
cat(">>> 加载核心包\n")

core_packages <- c("tidyverse", "here", "fs", "knitr", "kableExtra")

for (pkg in core_packages) {
  if (require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(sprintf("  [加载] %s\n", pkg))
  } else {
    cat(sprintf("  [警告] %s 加载失败\n", pkg))
  }
}

cat("\n")

# ------------------------------------------------------------------------------
# 4. 创建项目配置文件
# ------------------------------------------------------------------------------

cat(">>> 创建项目配置文件\n\n")

# 创建R环境配置
r_environ_content <- "
# EMBRACE 项目环境配置

# R版本要求
# R_VERSION=4.0.0

# 项目路径
# PROJECT_ROOT=${PROJECT_ROOT}

# 数据路径
DATA_RAW=./data/raw
DATA_PROCESSED=./data/processed

# 输出路径
OUTPUT_TABLES=./output/tables
OUTPUT_FIGURES=./output/figures
OUTPUT_REPORTS=./output/reports

# 日志路径
LOGS=./logs

# 图形输出DPI
FIGURE_DPI=300

# 表格输出格式
TABLE_FORMAT=c('xlsx', 'html', 'csv')
"

r_environ_path <- file.path(project_root, ".Renviron")

# 只在不存在时创建
if (!file.exists(r_environ_path)) {
  writeLines(r_environ_content, r_environ_path)
  cat("  [创建] .Renviron\n")
} else {
  cat("  [跳过] .Renviron (已存在)\n")
}

# 创建Rprofile配置
rprofile_content <- "
# EMBRACE 项目 R 配置

# 设置默认选项
options(
  # 数字显示
  scipen = 6,           # 延迟科学计数法
  digits = 3,           # 默认小数位数
  max.print = 1000,     # 最大打印行数

  # 字符串处理
  stringsAsFactors = FALSE,

  # 数据框显示
  tibble.print_max = 20,
  tibble.print_min = 5,

  # 绘图默认
  dplyr.print_max = 20,

  # knitr选项
  knitr.kable.NA = '-'
)

# 设置ggplot2主题
if (require(ggplot2, quietly = TRUE)) {
  theme_set(theme_minimal())
}

# 项目启动信息
.embrace_start_message <- function() {
  cat('\\n')
  cat('========================================\\n')
  cat('EMBRACE 器官毒性数据分析\\n')
  cat('========================================\\n')
  cat('工作目录:', getwd(), '\\n')
  cat('R版本:', R.version.string, '\\n')
  cat('========================================\\n\\n')
}

# 自动显示启动信息
.embrace_start_message()
"

rprofile_path <- file.path(project_root, ".Rprofile")

if (!file.exists(rprofile_path)) {
  writeLines(rprofile_content, rprofile_path)
  cat("  [创建] .Rprofile\n")
} else {
  cat("  [跳过] .Rprofile (已存在)\n")
}

cat("\n")

# ------------------------------------------------------------------------------
# 5. 复制PDF文献文件
# ------------------------------------------------------------------------------

cat(">>> 检查PDF文献文件\n\n")

# PDF文件映射
pdf_files <- list(
  rectum = "embrace/late rectal morbidity.pdf",
  bladder = "embrace/bladder fistula, bleeding and cystitis.pdf",
  vagina = "embrace/vaginal stenosis.pdf",
  gi = "embrace/severity and persistency of late gastrointestinal.pdf"
)

# 目标目录
pdf_dest_dir <- file.path(project_root, "data", "raw", "literature")

if (!dir.exists(pdf_dest_dir)) {
  dir.create(pdf_dest_dir, recursive = TRUE)
}

# 复制文件
for (organ in names(pdf_files)) {
  src_file <- file.path(project_root, pdf_files[[organ]])

  if (file.exists(src_file)) {
    dest_file <- file.path(pdf_dest_dir, paste0("EMBRACE_", organ, ".pdf"))

    if (!file.exists(dest_file)) {
      file.copy(src_file, dest_file)
      cat(sprintf("  [复制] %s -> %s\n", basename(src_file), dest_file))
    } else {
      cat(sprintf("  [存在] %s\n", basename(src_file)))
    }
  } else {
    cat(sprintf("  [警告] %s 不存在\n", src_file))
  }
}

cat("\n")

# ------------------------------------------------------------------------------
# 6. 创建数据模板
# ------------------------------------------------------------------------------

cat(">>> 创建数据模板\n\n")

# 文献信息模板
literature_template <- tibble(
  organ = c("Rectum", "Bladder", "Vagina", "GI"),
  first_author = c("Mazeron", "Spampinato", "Kirchheiner", "Spampinato"),
  year = c(2016, 2021, 2016, 2022),
  journal = c("Radiother Oncol", "Radiother Oncol", "Radiother Oncol", "IJROBP"),
  doi = c(
    "10.1016/j.radonc.2016.06.006",
    "10.1016/j.radonc.2021.01.019",
    "10.1016/j.radonc.2015.12.025",
    "10.1016/j.ijrobp.2021.09.044"
  ),
  pmid = c(27396811, 33545254, 26780997, 34678431),
  max_follow_up_years = c(3, 4, 2, 5),
  dose_metric = c("D2cm³", "D2cm³", "RV-RP", "D2cm³"),
  grading_system = c("CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0", "CTCAE v3.0"),
  pro_scale = c(NA, "EORTC CX24", NA, "EORTC QLQ-C30/CX24"),
  pdf_file = c("EMBRACE_rectum.pdf", "EMBRACE_bladder.pdf",
               "EMBRACE_vagina.pdf", "EMBRACE_gi.pdf")
)

write_csv(literature_template,
          file.path(project_root, "data", "processed", "literature_template.csv"))
cat("  [创建] literature_template.csv\n")

# 直肠数据模板
rectum_template <- tibble(
  organ = "Rectum",
  source = "Mazeron 2016",
  dose_metric = "D2cm³",
  dose_value_gy = NA_real_,
  constraint_level = NA_character_,
  constraint_type = NA_character_,
  grade = NA_character_,
  endpoint = NA_character_,
  risk_2yr = NA_real_,
  risk_3yr = NA_real_,
  risk_4yr = NA_real_,
  risk_5yr = NA_real_,
  definition = NA_character_,
  notes = NA_character_,
  reference = "Mazeron R, et al. Radiother Oncol. 2016;120(3):412-419"
)

write_csv(rectum_template,
          file.path(project_root, "data", "raw", "rectum_data_template.csv"))
cat("  [创建] rectum_data_template.csv\n")

# 膀胱数据模板
bladder_template <- tibble(
  organ = "Bladder",
  source = "Spampinato 2021",
  dose_metric = "D2cm³",
  dose_value_gy = NA_real_,
  constraint_level = NA_character_,
  constraint_type = NA_character_,
  grade = NA_character_,
  endpoint = NA_character_,
  risk_2yr = NA_real_,
  risk_3yr = NA_real_,
  risk_4yr = NA_real_,
  risk_5yr = NA_real_,
  definition = NA_character_,
  notes = NA_character_,
  reference = "Spampinato S, et al. Radiother Oncol. 2021;158:312-320"
)

write_csv(bladder_template,
          file.path(project_root, "data", "raw", "bladder_data_template.csv"))
cat("  [创建] bladder_data_template.csv\n")

# 阴道数据模板
vagina_template <- tibble(
  organ = "Vagina",
  source = "Kirchheiner 2016",
  dose_metric = "RV-RP",
  dose_value_gy = NA_real_,
  constraint_level = NA_character_,
  constraint_type = NA_character_,
  grade = NA_character_,
  endpoint = NA_character_,
  risk_2yr = NA_real_,
  risk_3yr = NA_real_,
  risk_4yr = NA_real_,
  risk_5yr = NA_real_,
  definition = NA_character_,
  notes = NA_character_,
  reference = "Kirchheiner K, et al. Radiother Oncol. 2016;118(1):160-166"
)

write_csv(vagina_template,
          file.path(project_root, "data", "raw", "vagina_data_template.csv"))
cat("  [创建] vagina_data_template.csv\n")

# GI数据模板
gi_template <- tibble(
  organ = "GI",
  suborgan = NA_character_,
  source = "Spampinato 2022",
  dose_metric = NA_character_,
  dose_value_gy = NA_real_,
  constraint_level = NA_character_,
  constraint_type = NA_character_,
  grade = NA_character_,
  endpoint = NA_character_,
  risk_2yr = NA_real_,
  risk_3yr = NA_real_,
  risk_4yr = NA_real_,
  risk_5yr = NA_real_,
  definition = NA_character_,
  notes = NA_character_,
  reference = "Spampinato S, et al. Int J Radiat Oncol Biol Phys. 2022"
)

write_csv(gi_template,
          file.path(project_root, "data", "raw", "gi_data_template.csv"))
cat("  [创建] gi_data_template.csv\n")

cat("\n")

# ------------------------------------------------------------------------------
# 7. 创建全局配置
# ------------------------------------------------------------------------------

cat(">>> 创建全局配置\n\n")

# 保存全局配置到RDS
global_config <- list(
  project = list(
    name = "EMBRACE 器官毒性数据分析",
    version = "1.0.0",
    created = Sys.Date(),
    description = "基于EMBRACE研究的四个关键器官晚期毒性剂量-效应关系分析"
  ),

  literature = literature_template,

  dose_parameters = list(
    alpha_beta = 3,           # OAR的α/β比值 (Gy)
    dose_metric = "EQD2",     # 剂量指标类型
    unit = "Gy"               # 剂量单位
  ),

  organs = list(
    rectum = list(
      name = "直肠",
      metric = "D2cm³",
      reference = "Mazeron 2016",
      max_follow_up = 3
    ),
    bladder = list(
      name = "膀胱",
      metric = "D2cm³",
      reference = "Spampinato 2021",
      max_follow_up = 4
    ),
    vagina = list(
      name = "阴道",
      metric = "RV-RP",
      reference = "Kirchheiner 2016",
      max_follow_up = 2
    ),
    gi = list(
      name = "胃肠道",
      metric = "D2cm³",
      reference = "Spampinato 2022",
      max_follow_up = 5
    )
  ),

  endpoints = list(
    rectum = c("Fistula", "Bleeding", "Proctitis", "Stenosis", "Incontinence"),
    bladder = c("Fistula", "Bleeding", "Cystitis"),
    vagina = c("Stenosis"),
    gi = c("Diarrhea", "Proctitis", "Bleeding", "Stenosis", "Fistula")
  ),

  grading = list(
    system = "CTCAE",
    version = "3.0",
    levels = c("G1", "G2", "G3", "G4"),
    clinical_thresholds = c("G≥2", "G≥3")
  ),

  constraint_levels = list(
    hard = list(
      name = "Hard",
      description = "强制避免",
      color = "#DC3545"
    ),
    soft = list(
      name = "Soft",
      description = "优化目标",
      color = "#28A745"
    ),
    model = list(
      name = "Model",
      description = "模型预测",
      color = "#17A2B8"
    ),
    observed = list(
      name = "Observed",
      description = "观察数据",
      color = "#6C757D"
    )
  ),

  output = list(
    figure_dpi = 300,
    figure_formats = c("png", "pdf"),
    table_formats = c("xlsx", "html", "csv"),
    default_theme = "minimal"
  )
)

saveRDS(global_config,
        file.path(project_root, "data", "processed", "global_config.rds"))
cat("  [创建] global_config.rds\n")

cat("\n")

# ------------------------------------------------------------------------------
# 8. 创建PDF文献索引
# ------------------------------------------------------------------------------

cat(">>> 创建PDF文献索引\n\n")

# 创建文献索引文件
pdf_index <- list(
  rectum = list(
    file = "EMBRACE_rectum.pdf",
    original_file = "late rectal morbidity.pdf",
    authors = "Mazeron R, Fokdal LU, Kirchheiner K, et al.",
    title = "Dose-volume effect relationships for late rectal morbidity in patients treated with chemoradiation and MRI-guided adaptive brachytherapy for locally advanced cervical cancer: Results from the prospective EMBRACE study",
    journal = "Radiotherapy and Oncology",
    year = 2016,
    volume = "120",
    issue = "3",
    pages = "412-419",
    doi = "10.1016/j.radonc.2016.06.006",
    pmid = 27396811,
    key_findings = list(
      "3年KM actuarial estimate",
      "Probit模型剂量-响应关系",
      "D2cm³≥75Gy: 瘘风险12.5%",
      "D2cm³<65Gy: 出血风险减半"
    ),
    data_extracts = list(
      "G2–4总毒性: D2cm³=60/65/70/75Gy → 6.0%/7.9%/10.2%/13.1%",
      "瘘: D2cm³≥75Gy组3年风险12.5%",
      "出血: 3年KM 5.4%, G3-4为1.4%",
      "直肠炎: 3年KM 5.8%, G3-4为0.6%"
    )
  ),

  bladder = list(
    file = "EMBRACE_bladder.pdf",
    original_file = "bladder fistula, bleeding and cystitis.pdf",
    authors = "Spampinato S, Fokdal LU, Pötter R, et al.",
    title = "Risk factors and dose-effects for bladder fistula, bleeding and cystitis after radiotherapy with image-guided adaptive brachytherapy for cervical cancer: An EMBRACE analysis",
    journal = "Radiotherapy and Oncology",
    year = 2021,
    volume = "158",
    pages = "312-320",
    doi = "10.1016/j.radonc.2021.01.019",
    pmid = 33545254,
    key_findings = list(
      "4年actuarial estimate",
      "D2cm³=75Gy: 膀胱炎G≥2风险8%",
      "D2cm³=90Gy: 出血风险7.5%",
      "EORTC PRO数据可用"
    ),
    data_extracts = list(
      "膀胱炎: D2cm³=75Gy → 8%, 80Gy → 13% (4年)",
      "出血: D2cm³=75Gy → 1.5%, 90Gy → 7.5% (4年)",
      "瘘: 粗发生率<80Gy=0.3%, 80-85Gy=2%",
      "PRO排尿痛: D2cm³=75Gy → 5%, >85Gy → 15%"
    )
  ),

  vagina = list(
    file = "EMBRACE_vagina.pdf",
    original_file = "vaginal stenosis.pdf",
    authors = "Kirchheiner K, Nout RA, Lindegaard JC, et al.",
    title = "Dose-effect relationship and risk factors for vaginal stenosis after definitive radio(chemo)therapy with image-guided brachytherapy for locally advanced cervical cancer in the EMBRACE study",
    journal = "Radiotherapy and Oncology",
    year = 2016,
    volume = "118",
    issue = "1",
    pages = "160-166",
    doi = "10.1016/j.radonc.2015.12.025",
    pmid = 26780997,
    key_findings = list(
      "2年KM actuarial estimate",
      "RV-RP≤65Gy推荐",
      "模型: RV-RP=55/65/75/85Gy → 16%/20%/27%/34%",
      "G3狭窄约1%"
    ),
    data_extracts = list(
      "2年KM: 狭窄G≥2为21%",
      "RV-RP模型预测: 55Gy=16%, 65Gy=20%, 75Gy=27%, 85Gy=34%, 95Gy=43%",
      "G1: 不影响功能",
      "G2: 影响功能",
      "G3: 完全闭锁且不可手术纠正"
    )
  ),

  gi = list(
    file = "EMBRACE_gi.pdf",
    original_file = "severity and persistency of late gastrointestinal.pdf",
    authors = "Spampinato S, Fokdal LU, Pötter R, et al.",
    title = "Severity and Persistency of Late Gastrointestinal Morbidity in Patients with Locally Advanced Cervical Cancer: An EMBRACE Analysis",
    journal = "International Journal of Radiation Oncology Biology Physics",
    year = 2022,
    volume = "112",
    issue = "1",
    pages = "178-188",
    doi = "10.1016/j.ijrobp.2021.09.044",
    pmid = 34678431,
    key_findings = list(
      "5年预测风险表(Table 4)",
      "Low/High intensity情景",
      "LN状态影响风险",
      "出血: D2cm³<65Gy→<5%, >70Gy→16%"
    ),
    data_extracts = list(
      "Anus/rectum Low intensity: G≥3=1.6%, G≥2腹泻=6.9%",
      "Anus/rectum High intensity: G≥3=10.1%, G≥2腹泻=20.2%",
      "Sigmoid: LN阴性G≥3=1.0%, LN阳性G≥3=2.9%",
      "Colon: LN阴性G≥3=0.5%, LN阳性G≥3=2.9%",
      "Pooled G≥3: LN阴性=3.2%, LN阳性=9.0%"
    )
  )
)

saveRDS(pdf_index,
        file.path(project_root, "data", "processed", "pdf_index.rds"))

# 同时保存为JSON格式便于阅读
library(jsonlite)
write_json(pdf_index,
           file.path(project_root, "data", "processed", "pdf_index.json"),
           pretty = TRUE)

cat("  [创建] pdf_index.rds\n")
cat("  [创建] pdf_index.json\n")

cat("\n")

# ------------------------------------------------------------------------------
# 9. 创建数据录入说明文档
# ------------------------------------------------------------------------------

cat(">>> 创建数据录入说明文档\n\n")

data_entry_guide <- "
# EMBRACE 数据录入指南

## 文献对应关系

| 器官 | PDF文件 | 第一作者 | 年份 | PMID |
|------|---------|----------|------|------|
| 直肠 | EMBRACE_rectum.pdf | Mazeron | 2016 | 27396811 |
| 膀胱 | EMBRACE_bladder.pdf | Spampinato | 2021 | 33545254 |
| 阴道 | EMBRACE_vagina.pdf | Kirchheiner | 2016 | 26780997 |
| GI | EMBRACE_gi.pdf | Spampinato | 2022 | 34678431 |

## 数据提取要点

### 1. 直肠数据提取

从 \"late rectal morbidity.pdf\" 中提取：

**A. Hard约束数据 (D2cm³ ≥ 75 Gy)**
- 终点: Fistula (瘘)
- 分级: G≥2, G≥3-4
- 时间: 3年 KM actuarial
- 风险: 12.5% (vs 对照组 0-2.7%)

**B. Probit模型数据 (Table)**
- 剂量点: 60, 65, 70, 75 Gy
- 终点: Overall rectal morbidity (G2–4)
- 风险: 6.0%, 7.9%, 10.2%, 13.1%

**C. 3年KM数据**
- Overall G2-4: 10.3%
- Overall G3-4: 2.3%
- Bleeding G2-4: 5.4%
- Proctitis G2-4: 5.8%
- Fistula G2-4: 1.4%

### 2. 膀胱数据提取

从 \"bladder fistula, bleeding and cystitis.pdf\" 中提取：

**A. Cystitis数据 (4年)**
- D2cm³=75Gy: G≥2风险 8%
- D2cm³=80Gy: G≥2风险 13%

**B. Bleeding数据 (4年)**
- D2cm³=75Gy: G≥2风险 1.5%
- D2cm³=90Gy: G≥2风险 7.5%

**C. Fistula数据 (粗发生率)**
- <80Gy: 0.3%
- 80-85Gy: 2.0%
- >85Gy: 1.4%

**D. EORTC PRO数据**
- 排尿痛 (very much): 75Gy→5%, >85Gy→15%
- 排空困难 (very much): 75Gy→3%, >85Gy→11%

### 3. 阴道数据提取

从 \"vaginal stenosis.pdf\" 中提取：

**A. RV-RP模型数据**
- 55Gy: 16%
- 65Gy: 20%
- 75Gy: 27%
- 85Gy: 34%
- 95Gy: 43%

**B. 2年KM数据**
- G≥2狭窄: 21%

**C. 分级定义**
- G1: 不影响功能
- G2: 影响功能
- G3: 完全闭锁且不可手术纠正

### 4. GI数据提取

从 \"severity and persistency...pdf\" 中提取 (Table 4):

**A. Low intensity情景 (Anus/rectum)**
- G≥3: 1.6%
- Diarrhea G≥2: 6.9%
- Proctitis G≥2: 3.9%
- Bleeding G≥2: 4.1%

**B. High intensity情景 (Anus/rectum)**
- G≥3: 10.1%
- Diarrhea G≥2: 20.2%
- Proctitis G≥2: 8.0%
- Bleeding G≥2: 8.6%

**C. Bleeding剂量分层**
- <65Gy: <5%
- >70Gy: 16%

## 数据录入步骤

1. 打开对应器官的模板CSV文件
2. 根据上述要点提取数据
3. 填入模板各列
4. 保存到 `data/raw/` 目录
5. 运行 `01_data_import.R` 导入数据

---

**生成日期**: {Sys.Date()}
"

writeLines(data_entry_guide,
           file.path(project_root, "data", "raw", "DATA_ENTRY_GUIDE.md"))
cat("  [创建] DATA_ENTRY_GUIDE.md\n")

cat("\n")

# ------------------------------------------------------------------------------
# 10. 初始化完成
# ------------------------------------------------------------------------------

cat(strrep("=", 80), "\n")
cat("项目初始化完成!\n")
cat(strrep("=", 80), "\n\n")

cat("已创建:\n")
cat("  - 目录结构\n")
cat("  - 配置文件 (.Renviron, .Rprofile)\n")
cat("  - 数据模板 (4个CSV文件)\n")
cat("  - 全局配置 (global_config.rds)\n")
cat("  - PDF文献索引 (pdf_index.rds/json)\n")
cat("  - 数据录入指南 (DATA_ENTRY_GUIDE.md)\n\n")

cat("下一步:\n")
cat("  1. 阅读 data/raw/DATA_ENTRY_GUIDE.md\n")
cat("  2. 根据PDF文件填写数据模板\n")
cat("  3. 运行 source('scripts/01_data_import.R') 导入数据\n\n")

# 将全局配置加载到环境
.env <- new.env()
.env$config <- global_config
.env$pdf_index <- pdf_index
.env$project_root <- project_root

cat("初始化完成。全局配置已加载到 .env 环境。\n\n")
