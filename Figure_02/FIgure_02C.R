# R version 4.5.2
# 1. 加载必要的依赖包（若未安装 ggbreak 则自动安装）
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("tidyr", quietly = TRUE)) install.packages("tidyr")
if (!requireNamespace("scales", quietly = TRUE)) install.packages("scales")
if (!requireNamespace("ggbreak", quietly = TRUE)) install.packages("ggbreak")

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(ggbreak)

# =========================================================================
# 2. 构建与导入原始数据
# =========================================================================
raw_summary <- tibble::tribble(
  ~Taxonomy,         ~`Defense Only`, ~`Antidefense Only`, ~`Both`, ~Neither,
  "Caudovirales",    5536,            8380,                904,     100945,
  "Microviridae",    3,               4,                   0,       2141,
  "Inoviridae",      9,               0,                   0,       188,
  "Unknown",         8,               9,                   1,       293
)

# 宽数据转换为长数据格式，并计算每个 Taxonomy 内各 Category 的【比例】
plot_data <- raw_summary %>%
  pivot_longer(
    cols = c("Defense Only", "Antidefense Only", "Both", "Neither"),
    names_to = "Category",
    values_to = "Count"
  ) %>%
  filter(Count > 0) %>%
  group_by(Taxonomy) %>%
  mutate(
    Total = sum(Count),
    Proportion = Count / Total      # 计算相对比例 (0 到 1 之间)
  ) %>%
  ungroup()

# 因子水平设置
plot_data$Taxonomy <- factor(
  plot_data$Taxonomy,
  levels = c("Caudovirales", "Microviridae", "Inoviridae", "Unknown")
)

plot_data$Category <- factor(
  plot_data$Category,
  levels = c("Defense Only", "Antidefense Only", "Both", "Neither")
)

# =========================================================================
# 3. 绘制带有坐标轴断裂（Axis Break）的比例柱状图
# =========================================================================
p_prop <- ggplot(plot_data, aes(x = Taxonomy, y = Proportion * 100, fill = Category)) +
  # 自动重排柱宽，消除空位
  geom_col(
    position = position_dodge2(preserve = "single", padding = 0.1), 
    color = "black", 
    linewidth = 0.35
  ) +
  # 在柱顶标记百分比数值
  geom_text(
    aes(label = scales::percent(Proportion, accuracy = 0.01)), 
    position = position_dodge2(width = 0.9, preserve = "single"),
    vjust = -0.4,
    size = 2.4,
    fontface = "bold"
  ) +
  # 映射指定的 4 种配色
  scale_fill_manual(
    values = c(
      "Defense Only"     = "#00688B",  # 深蓝
      "Antidefense Only" = "#CD5B45",  # 砖红
      "Both"             = "#9B7AA0",  # 灰紫
      "Neither"          = "#B8BEC6"   # 浅灰
    )
  ) +
  labs(
    title = NULL, 
    x = NULL,
    y = "Proportion (%)",
    fill = NULL
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(size = 10, face = "bold", color = "black"),
    axis.text.y = element_text(size = 9, color = "black"),
    axis.title.y = element_text(size = 10, face = "bold", color = "black"),
    
    # 彻底关掉背景网格
    panel.grid = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.5),
    
    # 图例放在底部
    legend.position = "bottom",
    legend.text = element_text(size = 9, face = "bold")
  ) +
  # ⭐ 核心：使用 ggbreak 在 Y 轴上创建断裂
  # 将 10% 到 80% 之间的空白区间切除，下方展示 0-10%，上方展示 80-100%
  scale_y_break(c(10, 80), scales = 1)

# 4. 显示图形
if (interactive()) print(p_prop)

# =========================================================================
# 5. 导出 Figure：PDF 和 SVG 矢量格式
# 相对路径以当前工作目录（Figure_12）为基准。
# =========================================================================
outdir <- "Figure_1C"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

figure_width <- 180
figure_height <- 130

# 显式指定 plot，确保导出带断轴的完整图形。
ggsave(
  filename = file.path(outdir, "Figure_1C.pdf"),
  plot = p_prop,
  device = grDevices::pdf,
  width = figure_width,
  height = figure_height,
  units = "mm",
  bg = "white"
)

ggsave(
  filename = file.path(outdir, "Figure_1C.svg"),
  plot = p_prop,
  device = svglite::svglite,
  width = figure_width,
  height = figure_height,
  units = "mm",
  bg = "white"
)
