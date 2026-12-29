###fig1-c
# 加载依赖包
# =========================================================================
# R version 4.5.2

library(ggplot2)
library(treemapify)
library(dplyr)

# 1. 设置工作路径并读取 CSV 文件
project_dir <- "~/Figure_02"
data_dir <- file.path(project_dir, "data_table")
outdir <- file.path(project_dir, "Figure_1DE")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
figure_width <- 190  # mm
figure_height <- 140 # mm
df <- read.csv(file.path(data_dir, "defense.csv"), stringsAsFactors = FALSE)

# 2. 5 种大类颜色配置
custom_colors <- c(
  "Nucleic acid degrading" = "#86B1CD", 
  "Unknown"               = "#D3D6DB", 
  "Diverse"               = "#DF9B8C", 
  "Nucleotide modifying"  = "#B6A0BF", 
  "Membrane disrupting"   = "#929AC2"  
)

# 3. 绘制并配置 ggplot 树状图
p <- ggplot(df, aes(
  area = Strain_Count,         
  fill = Type,                 
  label = Defense_System,      
  subgroup = Type              
)) +
  # 绘制基础树状图矩形
  geom_treemap(color = "white", size = 1) + 
  
  # 绘制大类（Type）的黑色粗边框
  geom_treemap_subgroup_border(color = "black", size = 1.8) +
  
  # 所有系统均提供标签，允许缩小文字以适应小方块
  geom_treemap_text(
    aes(label = paste0(Defense_System, "\n(", Strain_Count, ")")),
    colour = "black", 
    place = "centre", 
    size = 11,                
    min.size = 0,             
    grow = FALSE                
  ) +
  
  # 应用自定义颜色
  scale_fill_manual(values = custom_colors) +
  
  # 设置图表主题与图例
  theme_minimal() +
  theme(
    legend.position = "right",
    legend.justification = "top",
    legend.box.just = "left",
    legend.direction = "vertical",          
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 11)
  ) +
  labs(fill = "Effector types") 

# 4. 直接预览
if (interactive()) print(p)

# Figure 1D：ggplot 对象直接导出为矢量格式。
ggsave(file.path(outdir, "Figure_1D.pdf"), plot = p,
       device = grDevices::pdf, width = figure_width,
       height = figure_height, units = "mm", bg = "white")
ggsave(file.path(outdir, "Figure_1D.svg"), plot = p,
       device = svglite::svglite, width = figure_width,
       height = figure_height, units = "mm", bg = "white")


###fig1c-2
# 1. 加载绘图必备的依赖包
# =========================================================================


# 2. 切换 R 的工作目录到你的数据存放文件夹
anti_file <- file.path(data_dir, "antidefense_merged_report.tsv")
if (file.exists(anti_file)) {
library(treemap)

# 3. 读取反防御系统的 TSV 数据文件
anti_df <- read.delim(
  anti_file, 
  header = TRUE, 
  sep = "\t", 
  stringsAsFactors = FALSE
)

# 4. 统计全部 15 种 type (大类) 出现的频数（丰度）
anti_counts <- as.data.frame(table(anti_df$type))
colnames(anti_counts) <- c("Type", "Count")

# 过滤掉计数为 0 的无效数据，确保 15 种系统全部保留
anti_counts <- anti_counts[anti_counts$Count > 0, ]

# 5. 【核心算法】使用开平方根平滑面积差距，把小系统格子撑大，确保名字能写下
anti_counts$Plot_Size <- sqrt(anti_counts$Count)

# 拼接系统名和数量，\n 代表换行
anti_counts$Label_With_Count <- paste0(anti_counts$Type, "\n(n=", anti_counts$Count, ")")


# =========================================================================
# 6. 运行画图命令
# =========================================================================

anti_palette <- c(
  "#86B1CD", "#DF9B8C", "#B6A0BF", "#929AC2", "#D3D6DB",
  "#A5C8DF", "#EAB7AC", "#CCB9D2", "#C0C5DF", "#A8AFBC",
  "#729BB9", "#CF8776", "#A48BB4", "#7E86AF", "#C7BDB5"
)
if (nrow(anti_counts) > length(anti_palette)) {
  stop("反防御类别超过预设配色数量，请扩展 anti_palette。")
}

draw_antidefense <- function() {
treemap(
  anti_counts,
  index = "Label_With_Count",         
  vSize = "Plot_Size",                
  vColor = "Type",                   
  type = "categorical",            
  
  title = "",                          
  
  palette = anti_palette[seq_len(nrow(anti_counts))],             
  
  border.col = "black",               
  border.lwds = 2,                  
  
  fontsize.labels = 11,               
  
  lowerbound.cex.labels = 0.75,            
  
  force.print.labels = TRUE,             
  fontcolor.labels = "black",            
  align.labels = c("center", "center"),   
  position.legend = "none"              
)
}

# Figure 1E
export_antidefense <- function(filename, device) {
  device(filename, width = figure_width / 25.4,
         height = figure_height / 25.4, bg = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  draw_antidefense()
}
if (interactive()) draw_antidefense()
export_antidefense(file.path(outdir, "Figure_1E.pdf"), grDevices::pdf)
export_antidefense(file.path(outdir, "Figure_1E.svg"), svglite::svglite)
} else {
  warning("未找到反防御数据，Figure 1E 未导出：", anti_file, call. = FALSE)
}
