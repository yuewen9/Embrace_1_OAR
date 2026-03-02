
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
  cat('\n')
  cat('========================================\n')
  cat('EMBRACE 器官毒性数据分析\n')
  cat('========================================\n')
  cat('工作目录:', getwd(), '\n')
  cat('R版本:', R.version.string, '\n')
  cat('========================================\n\n')
}

# 自动显示启动信息
.embrace_start_message()

