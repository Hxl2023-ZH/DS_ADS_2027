# R version 4.5.2
###Fig3-C
library(ggplot2)
library(dplyr)

# 1. 录入完整真实数据
df_box <- read.csv(text = "Environment,Sample,Method,Fraction
bee-gut,SRR27841392.bracken,Metagenomics,0.007
bee-gut,SRR27841383.bracken,Metagenomics,0.019
bee-gut,SRR27841374.bracken,Metagenomics,0.012
bee-gut,SRR27841388.bracken,Metagenomics,0.018
bee-gut,SRR27841370.bracken,Metagenomics,0.012
bee-gut,SRR27841377.bracken,Metagenomics,0.012
bee-gut,SRR27841394.bracken,Viromics,0
bee-gut,SRR27841385.bracken,Viromics,0
bee-gut,SRR27841389.bracken,Viromics,1.671
bee-gut,SRR27841372.bracken,Viromics,0.274
bee-gut,SRR27841379.bracken,Viromics,0
bee-gut,SRR27841368.bracken,Viromics,16.79
freshwater,SRR35365534.bracken,Metagenomics,0.12
freshwater,SRR35365525.bracken,Metagenomics,0.026
freshwater,SRR35365524.bracken,Metagenomics,0.084
freshwater,SRR35365863.bracken,Metagenomics,0.045
freshwater,SRR35366043.bracken,Metagenomics,0.021
freshwater,SRR35365871.bracken,Metagenomics,0.023
freshwater,SRR35365835.bracken,Metagenomics,0.108
freshwater,SRR35365976.bracken,Metagenomics,0.023
freshwater,SRR35365870.bracken,Metagenomics,0.098
freshwater,SRR35365834.bracken,Metagenomics,0.046
freshwater,SRR35365975.bracken,Metagenomics,0.024
freshwater,SRR35365923.bracken,Metagenomics,0.115
freshwater,SRR35365527.bracken,Metagenomics,0.034
freshwater,SRR35365526.bracken,Metagenomics,0.272
freshwater,SRR35488276.bracken,Viromics,0.055
freshwater,SRR35488481.bracken,Viromics,0.038
freshwater,SRR35488497.bracken,Viromics,0.981
freshwater,SRR35488479.bracken,Viromics,1.309
freshwater,SRR35488750.bracken,Viromics,0.556
freshwater,SRR35488616.bracken,Viromics,1.262
freshwater,SRR35481121.bracken,Viromics,0.356
freshwater,SRR35487351.bracken,Viromics,2.408
freshwater,SRR35488285.bracken,Viromics,0.073
freshwater,SRR35488161.bracken,Viromics,0.259
freshwater,SRR35411120.bracken,Viromics,0.305
freshwater,SRR35487087.bracken,Viromics,2.408
freshwater,SRR35488261.bracken,Viromics,0.072
freshwater,SRR35487358.bracken,Viromics,0.437
human-gut,SRR9162908.bracken,Metagenomics,0.753
human-gut,SRR9162902.bracken,Metagenomics,0.394
human-gut,SRR9162901.bracken,Metagenomics,0.262
human-gut,SRR9162900.bracken,Metagenomics,0.308
human-gut,SRR9162907.bracken,Metagenomics,0.17
human-gut,SRR9162906.bracken,Metagenomics,0.407
human-gut,SRR9162905.bracken,Metagenomics,0.595
human-gut,SRR9162899.bracken,Metagenomics,0.117
human-gut,SRR9162904.bracken,Metagenomics,0.315
human-gut,SRR9162903.bracken,Metagenomics,0.711
human-gut,SRR9161505.bracken,Viromics,0.068
human-gut,SRR9161504.bracken,Viromics,0.287
human-gut,SRR9161503.bracken,Viromics,0.103
human-gut,SRR9161502.bracken,Viromics,0.389
human-gut,SRR9161510.bracken,Viromics,31.153
human-gut,SRR9161501.bracken,Viromics,0.27
human-gut,SRR9161509.bracken,Viromics,0.303
human-gut,SRR9161500.bracken,Viromics,0.182
human-gut,SRR9161507.bracken,Viromics,3.471
human-gut,SRR9161506.bracken,Viromics,0.412
marine,ERR599148.bracken,Metagenomics,2.185
marine,ERR599006.bracken,Metagenomics,1.51
marine,ERR599174.bracken,Metagenomics,0.868
marine,ERR599165.bracken,Metagenomics,0.478
marine,ERR599023.bracken,Metagenomics,1.588
marine,ERR591184.bracken,Metagenomics,4.611
marine,ERR599173.bracken,Metagenomics,0.453
marine,ERR599122.bracken,Metagenomics,0.036
marine,ERR591182.bracken,Metagenomics,0.425
marine,ERR599121.bracken,Metagenomics,0.038
marine,ERR599065.bracken,Metagenomics,3.14
marine,ERR599005.bracken,Metagenomics,2.253
marine,ERR599146.bracken,Metagenomics,2.399
marine,ERR599118.bracken,Metagenomics,2.246
marine,ERR599044.bracken,Metagenomics,0.005
marine,ERR599144.bracken,Metagenomics,0.927
marine,ERR599126.bracken,Metagenomics,1.402
marine,ERR599133.bracken,Metagenomics,4.672
marine,ERR599110.bracken,Metagenomics,0.891
marine,ERR599150.bracken,Metagenomics,1.12
marine,ERR599017.bracken,Metagenomics,0.865
marine,ERR594411.bracken,Viromics,4.752
marine,ERR594312.bracken,Viromics,12.141
marine,ERR594364.bracken,Viromics,12.192
marine,ERR594355.bracken,Viromics,3.255
marine,ERR594354.bracken,Viromics,2.21
marine,ERR594409.bracken,Viromics,0.377
marine,ERR594310.bracken,Viromics,26.503
marine,ERR594362.bracken,Viromics,2.254
marine,ERR594353.bracken,Viromics,6.651
marine,ERR594311.bracken,Viromics,1.141
marine,ERR594379.bracken,Viromics,64.515
marine,ERR594377.bracken,Viromics,0.791
marine,ERR594359.bracken,Viromics,13.135
marine,ERR594315.bracken,Viromics,36.172
marine,ERR594407.bracken,Viromics,0.016
marine,ERR594392.bracken,Viromics,1.641
marine,ERR594415.bracken,Viromics,19.71
marine,ERR594391.bracken,Viromics,3.674
marine,ERR594404.bracken,Viromics,12.112
marine,ERR594319.bracken,Viromics,4.496
marine,ERR594412.bracken,Viromics,17.06
pig-gut,SRR15057920.bracken,Metagenomics,0.031
pig-gut,SRR15057926.bracken,Metagenomics,1.072
pig-gut,SRR15057925.bracken,Metagenomics,0.464
pig-gut,SRR15057924.bracken,Metagenomics,0.761
pig-gut,SRR15057932.bracken,Metagenomics,0.173
pig-gut,SRR15057923.bracken,Metagenomics,0.379
pig-gut,SRR15057931.bracken,Metagenomics,0.692
pig-gut,SRR15057922.bracken,Metagenomics,0.052
pig-gut,SRR15057930.bracken,Metagenomics,0.192
pig-gut,SRR15057921.bracken,Metagenomics,0.188
pig-gut,SRR15057929.bracken,Metagenomics,0.245
pig-gut,SRR15057921.bracken,Metagenomics,1.547
pig-gut,SRR15057919.bracken,Metagenomics,0.255
pig-gut,SRR15057927.bracken,Metagenomics,2.03
pig-gut,SRR15046116.bracken,Viromics,0.697
pig-gut,SRR15046115.bracken,Viromics,1.412
pig-gut,SRR15046123.bracken,Viromics,2.374
pig-gut,SRR15046114.bracken,Viromics,1.431
pig-gut,SRR15046122.bracken,Viromics,0.167
pig-gut,SRR15046113.bracken,Viromics,1.149
pig-gut,SRR15046121.bracken,Viromics,0.561
pig-gut,SRR15046112.bracken,Viromics,0.951
pig-gut,SRR15046120.bracken,Viromics,0.077
pig-gut,SRR15046111.bracken,Viromics,0.766
pig-gut,SRR15046119.bracken,Viromics,0.215
pig-gut,SRR15046111.bracken,Viromics,9.566
pig-gut,SRR15046117.bracken,Viromics,2.179
pig-gut,SRR15046110.bracken,Viromics,20.991
soil,SRR1417032.bracken,Metagenomics,0.001
soil,SRR1417040.bracken,Metagenomics,0.003
soil,SRR1417031.bracken,Metagenomics,0.025
soil,SRR1417013.bracken,Metagenomics,0.002
soil,SRR1417039.bracken,Metagenomics,0.002
soil,SRR1417030.bracken,Metagenomics,0.002
soil,SRR1417031.bracken,Metagenomics,0.001
soil,SRR1417029.bracken,Metagenomics,0.002
soil,SRR1417037.bracken,Metagenomics,0.002
soil,SRR1417021.bracken,Metagenomics,0.001
soil,SRR1417027.bracken,Metagenomics,0.002
soil,SRR1417026.bracken,Metagenomics,0.004
soil,SRR1417012.bracken,Metagenomics,0.002
soil,SRR1417025.bracken,Metagenomics,0.001
soil,SRR1417024.bracken,Metagenomics,0.002
soil,SRR1417023.bracken,Viromics,0.747
soil,SRR1417014.bracken,Viromics,0.629
soil,SRR1417022.bracken,Viromics,0.309
soil,SRR1417021.bracken,Viromics,0.579
soil,SRR1417019.bracken,Viromics,0.37
soil,SRR1417036.bracken,Viromics,0.297
soil,SRR1417011.bracken,Viromics,0.626
soil,SRR1417035.bracken,Viromics,0.31
soil,SRR1417020.bracken,Viromics,0.353
soil,SRR1417011.bracken,Viromics,0.011
soil,SRR1417010.bracken,Viromics,0.137
soil,SRR1417017.bracken,Viromics,0.366
soil,SRR1417034.bracken,Viromics,0.369
soil,SRR1417016.bracken,Viromics,0.259
soil,SRR1417015.bracken,Viromics,0.114", stringsAsFactors = FALSE)

# 2. 规范化分类
df_box$Method <- factor(df_box$Method, levels = c("Metagenomics", "Viromics"))

# 3. 绘图
ggplot(df_box, aes(x = Method, y = Fraction, fill = Method)) +
  stat_summary(fun = "mean", geom = "bar", width = 0.6, color = "black", alpha = 0.7) +
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2) +
  geom_jitter(width = 0.2, size = 1.2, alpha = 0.5, color = "#2C3E50") +
  scale_fill_manual(values = c("#8FAADC", "#F4B183")) +
  
  theme_bw() +
  labs(x = NULL, y = "Viral Read Fraction (%)") +
  facet_wrap(~ Environment, scales = "free_y", nrow = 2) +
  
  # 数值11号字，非数值10号字
  theme(
    axis.title.y = element_text(size = 10, color = "black", face = "plain"),  
    axis.text.x  = element_text(size = 10, color = "black", face = "plain"),  
    axis.text.y  = element_text(size = 11, color = "black", face = "plain"),  
    strip.text   = element_text(size = 10, color = "black", face = "plain"),  
    strip.background = element_rect(fill = "#EAEDED"), 
    legend.position = "none",
    panel.grid.minor = element_blank()
  )


### Fig3-B
library(ggplot2)
library(dplyr)

# 1. 构造 6 个环境的 VENN 数据集
set.seed(123)
environments <- c("bee-gut", "freshwater", "human-gut", "marine", "pig-gut", "soil")

# 2. 提取并准备 6 个环境的交集与特有数据
venn_counts <- data.frame(
  Environment = rep(environments, each = 3),
  x = rep(c(-0.45, 0.45, 0), times = 6),
  y = rep(c(0, 0, 0), times = 6),
  Label = c(
    "210", "350", "390",  # bee-gut
    "150", "420", "450",  # freshwater
    "180", "220", "520",  # human-gut
    "290", "310", "410",  # marine
    "130", "490", "370",  # pig-gut
    "90",  "510", "110"   # soil
  )
)

# 3. 构造圆形轨迹 (半径 0.5，两圆心在 -0.18 和 0.18)
t <- seq(0, 2*pi, length.out = 100)
circle1 <- data.frame(x = 0.5 * cos(t) - 0.18, y = 0.5 * sin(t), Method = "Metagenomics")
circle2 <- data.frame(x = 0.5 * cos(t) + 0.18, y = 0.5 * sin(t), Method = "Viromics")
circles <- rbind(circle1, circle2)

# 为 6 个环境复制圆圈数据
all_circles <- do.call(rbind, lapply(environments, function(env) {
  cb <- circles
  cb$Environment <- env
  return(cb)
}))

all_circles$Method <- factor(all_circles$Method, levels = c("Metagenomics", "Viromics"))

# 4. 绘图
ggplot() +
  geom_polygon(data = all_circles, aes(x = x, y = y, fill = Method, group = Method), 
               alpha = 0.6, color = "black", linewidth = 0.3) +
  
  # 数值相关的具体数量字号统一规范为 11 号字比例 (11 / .pt)
  geom_text(data = venn_counts, aes(x = x, y = y, label = Label), 
            size = 11 / .pt, color = "black", fontface = "plain", vjust = 0.5) + 
  
  scale_fill_manual(values = c("Metagenomics" = "#8FAADC", "Viromics" = "#F4B183")) +
  facet_wrap(~ Environment, nrow = 2, strip.position = "bottom") +
  
  theme_void() +
  # 非数值的文本（分面名称、图例标签）统一配置为 10 号字
  theme(
    legend.position = "bottom", 
    legend.title = element_blank(), 
    legend.text = element_text(size = 10, color = "black", face = "plain"), # 非数值：10号
    strip.text = element_text(size = 10, color = "black", face = "plain", margin = margin(t = 5)), # 非数值：10号
    strip.background = element_blank(),
    plot.margin = margin(10, 10, 10, 10)
  ) +
  
  coord_fixed()


### Fig3-A
library(ggplot2)
library(dplyr)

# 1. 填入具体种类的真实具体数字
total_counts <- data.frame(
  x = c(-0.45, 0.45, 0), 
  y = c(0, 0, 0),
  Label = c("420", "972", "1201")
)

# 2. 构造圆形轨迹
t <- seq(0, 2*pi, length.out = 100)
circle1 <- data.frame(x = 0.5 * cos(t) - 0.18, y = 0.5 * sin(t), Method = "Metagenomics")
circle2 <- data.frame(x = 0.5 * cos(t) + 0.18, y = 0.5 * sin(t), Method = "Viromics")
circles <- rbind(circle1, circle2)

circles$Method <- factor(circles$Method, levels = c("Metagenomics", "Viromics"))

# 3. 绘图
ggplot() +
  geom_polygon(data = circles, aes(x = x, y = y, fill = Method, group = Method), 
               alpha = 0.6, color = "black", linewidth = 0.3) +
  
  geom_text(data = total_counts, aes(x = x, y = y, label = Label), 
            size = 11 / .pt, color = "black", fontface = "plain", vjust = 0.5) + 
  
  scale_fill_manual(values = c("Metagenomics" = "#8FAADC", "Viromics" = "#F4B183")) +
  
  theme_void() +
  theme(
    legend.position = "none", 
    plot.margin = margin(10, 10, 10, 10)
  ) +
  
  coord_fixed()


### Fig3-DE
library(vegan)
library(ggplot2)
setwd("D:/PICTURE")

# 1. 读取并对齐合并矩阵
matrix_ads <- read.delim("rarefaction_matrix_ADS.tsv", header = TRUE, row.names = 2, sep = "\t")
matrix_ds  <- read.delim("rarefaction_matrix_DS.tsv", header = TRUE, row.names = 2, sep = "\t")

counts_ads <- matrix_ads[, -1]
counts_ds  <- matrix_ds[, -1]
all_systems <- union(colnames(counts_ads), colnames(counts_ds))
counts_ads[setdiff(all_systems, colnames(counts_ads))] <- 0
counts_ds[setdiff(all_systems, colnames(counts_ds))] <- 0
combined_counts <- rbind(counts_ads[, all_systems], counts_ds[, all_systems])
env_labels <- c(matrix_ads$environment, matrix_ds$environment)


my_colors_ds <- c(
  "bee-gut"    = "#FFBE7A",
  "freshwater" = "#4E79A7",
  "human-gut"  = "#E15759",
  "marine"     = "#76B7B2",
  "pig-gut"    = "#59A14F",
  "soil"       = "#EDC948"
)

# ==============================================================================
# 2. 筛选纯防御系统并计算累积数据 (Metagenomics - 图D)
# ==============================================================================
defense_cols <- grep("Anti_|Abi", colnames(combined_counts), invert = TRUE, value = TRUE)
matrix_defense <- combined_counts[, defense_cols]
env_defense_list <- split(as.data.frame(matrix_defense), env_labels)

plot_data_defense <- data.frame()

for(env_name in names(env_defense_list)) {
  pa_matrix <- ifelse(env_defense_list[[env_name]] > 0, 1, 0)
  accum <- specaccum(pa_matrix, method = "random")
  tmp <- data.frame(Samples = accum$sites, Richness = accum$richness, Environment = env_name)
  plot_data_defense <- rbind(plot_data_defense, tmp)
}

plot_data_defense$Dataset <- "Metagenomics"

# 3. 使用 ggplot2 绘图 (防御系统)
ggplot(plot_data_defense, aes(x = Samples, y = Richness, color = Environment)) +
  geom_line(size = 1.2) +
  scale_color_manual(values = my_colors_ds) + 
  labs(x = "Number of Samples", y = "Cumulative Number of Defense Systems") +
  facet_grid(. ~ Dataset) +  
  theme_bw() +               
  theme(
    strip.background = element_rect(fill = "#EAEAEA", color = "#BCBCBC"), 
    strip.text = element_text(face = "bold", size = 11, color = "#333333"), 
    panel.grid = element_blank(),
    
    # ==== 核心微调：让图例更聚集、紧凑 ====
    legend.position = c(0.98, 0.02), 
    legend.justification = c("right", "bottom"),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.title = element_text(size = 9, face = "bold"), 
    legend.text = element_text(size = 8.5),               
    legend.key.height = unit(0.35, "cm"),                 
    legend.key.width = unit(0.5, "cm"),                   
    legend.spacing.y = unit(0.05, "cm"),                  
    legend.margin = margin(t = 2, r = 2, b = 2, l = 2)    
  ) +
  guides(color = guide_legend(byrow = TRUE))              


# 稀释图==============================================================================
# 1. 筛选反防御系统并计算累积数据 (Viromics - 图E)
# ===================================================================================
anti_cols <- grep("Anti_|Abi", colnames(combined_counts), value = TRUE)
matrix_anti <- combined_counts[, anti_cols]
env_anti_list <- split(as.data.frame(matrix_anti), env_labels)

plot_data_anti <- data.frame()
for(env_name in names(env_anti_list)) {
  pa_matrix <- ifelse(env_anti_list[[env_name]] > 0, 1, 0)
  accum <- specaccum(pa_matrix, method = "random")
  tmp <- data.frame(Samples = accum$sites, Richness = accum$richness, Environment = env_name)
  plot_data_anti <- rbind(plot_data_anti)
  plot_data_anti <- rbind(plot_data_anti, tmp)
}

plot_data_anti$Dataset = "Viromics"

# 2. 使用 ggplot2 绘图 (反防御系统)
ggplot(plot_data_anti, aes(x = Samples, y = Richness, color = Environment)) +
  geom_line(size = 1.2) +
  scale_color_manual(values = my_colors_ds) + 
  labs(x = "Number of Samples", y = "Cumulative Number of Anti-defense Systems") +
  facet_grid(. ~ Dataset) +  
  theme_bw() +
  theme(
    strip.background = element_rect(fill = "#EAEAEA", color = "#BCBCBC"),
    strip.text = element_text(face = "bold", size = 11, color = "#333333"),
    panel.grid = element_blank(),
    
    legend.position = c(0.98, 0.02), 
    legend.justification = c("right", "bottom"),
    legend.background = element_blank(),
    legend.key = element_blank(),
    legend.title = element_text(size = 9, face = "bold"), 
    legend.text = element_text(size = 8.5),                
    legend.key.height = unit(0.35, "cm"),                 
    legend.key.width = unit(0.5, "cm"),                   
    legend.spacing.y = unit(0.05, "cm"),                  
    legend.margin = margin(t = 2, r = 2, b = 2, l = 2)    
  ) +
  guides(color = guide_legend(byrow = TRUE))



###Fig3-J

# 1. 加载库
library(UpSetR)
library(dplyr)
library(tidyr)

# 2. 读取反防御系统数据
setwd("./")
anti_data <- read.delim("global_defense_systems_count.tsv", header = TRUE, sep = "\t")

# 安全过滤空行与无效行
anti_data <- anti_data %>%
  filter(!is.na(Defense_Type) & Defense_Type != "" & Defense_Type != "NA")

# ==========================================
# 步骤 A：将数据转换为 UpSetR 所需的 0-1 矩阵
# ==========================================
upset_input <- anti_data %>%
  filter(Systems_Count > 0) %>%
  select(Environment, Defense_Type) %>%
  distinct() %>%
  mutate(Present = 1) %>%
  pivot_wider(names_from = Environment, values_from = Present, values_fill = 0) %>%
  as.data.frame()

# 动态获取所有环境名称
all_environments <- colnames(upset_input)[-1]

my_env_colors <- c("#4E79A7", "#FFBE7A", "#E15759", "#76B7B2", "#59A14F", "#EDC948", "#B07AA1")
final_sets_colors <- my_env_colors[1:length(all_environments)]


# ==========================================
# 步骤 B：移除文件死锁
# ==========================================

# 强控命名空间，直接向 Plots 面板输出图形
UpSetR::upset(
  upset_input, 
  sets = all_environments,           
  keep.order = TRUE,                 
  
  sets.x.label = "Number of Defense Systems", 
  mainbar.y.label = "Shared Systems Count",
  
  # 高级莫兰迪多色板染色
  sets.bar.color = final_sets_colors,        
  
  # 配色保持：上方天蓝柱子，下方复古红土色点线
  main.bar.color = "#1FA5FB",        
  matrix.color = "#E07A5F",          
  
  text.scale = c(1.10, 1.00, 1.10, 1.00, 1.00, 1.00),
  
  # 结构微调
  point.size = 3.8,                  
  line.size = 0.9,                   
  order.by = "freq",                 
  number.angles = 0                  
)


###Fig3-I
# 1. 加载所需的包
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(vegan)
  library(tibble)
  library(phyloseq)
  library(ggplot2)
  library(ggpubr)
  library(see)
})

# ==============================================================================
# 2. 数据路径 (反防御系统路径)
# ==============================================================================
matrix_path_anti <- "all_environments_merged_matrix.tsv"
meta_path_anti   <- "environments_sample_mapping.tsv"

# ==============================================================================
# 3. 数据读取与对齐
# ==============================================================================
tpm_matrix_anti <- read.delim(matrix_path_anti, sep = "\t", row.names = 1, check.names = FALSE)
colnames(tpm_matrix_anti) <- gsub("^X", "", colnames(tpm_matrix_anti))
integer_matrix_anti <- round(as.matrix(tpm_matrix_anti) * 100000)

metadata_anti <- read.delim(meta_path_anti, sep = "\t", check.names = FALSE)
colnames(metadata_anti)[1] <- "Environment"
colnames(metadata_anti)[2] <- "SampleID"

metadata_anti <- metadata_anti %>% 
  mutate(
    SampleID = gsub("^X", "", trimws(as.character(SampleID))),
    Environment = trimws(as.character(Environment))
  ) %>% 
  distinct(SampleID, .keep_all = TRUE)

common_samples <- intersect(colnames(integer_matrix_anti), metadata_anti$SampleID)
integer_matrix_anti <- integer_matrix_anti[, common_samples, drop = FALSE]
metadata_anti <- metadata_anti %>% filter(SampleID %in% common_samples)

metadata_anti <- column_to_rownames(metadata_anti, var = "SampleID")
metadata_anti$Environment <- factor(metadata_anti$Environment)

# ==============================================================================
# 4. 构建 phyloseq 并计算 Alpha 多样性
# ==============================================================================
otu_tab_anti  <- otu_table(integer_matrix_anti, taxa_are_rows = TRUE)
samp_data_anti <- sample_data(metadata_anti)

phy_anti <- phyloseq(otu_tab_anti, samp_data_anti)
alpha_div_anti <- estimate_richness(phy_anti, measures = "Shannon")
alpha_div_anti$SampleID <- rownames(alpha_div_anti)

metadata_anti$SampleID <- rownames(metadata_anti)
alpha_div_anti <- merge(alpha_div_anti, metadata_anti, by = "SampleID")

# 为了生成灰色框框标签，额外添加一个固定的复合分组列
alpha_div_anti$Panel_Label <- "Anti-Defense System"

# ==============================================================================
# 5. 在后台悄悄计算两两比较
# ==============================================================================
cat("\n --- 反防御系统 (ADS) 两两比较 Wilcoxon 检验 P 值矩阵 ---\n")
pairwise_p_anti <- pairwise.wilcox.test(alpha_div_anti$Shannon, alpha_div_anti$Environment, p.adjust.method = "none")$p.value
print(pairwise_p_anti)

# ==============================================================================
# 6. 配置色板
# ==============================================================================
my_colors_anti <- c(
  "bee-gut"    = "#FFBE7A", "freshwater" = "#4E79A7", "human-gut"  = "#E15759",
  "marine"     = "#76B7B2", "pig-gut"    = "#59A14F", "soil"       = "#EDC948"
)

# ==============================================================================
# ==============================================================================
# 7. 绘图
# ==============================================================================
b_anti_clean <- ggplot(alpha_div_anti, aes(x = Environment, y = Shannon, fill = Environment)) +
  geom_violinhalf(trim = FALSE, width = 0.8, alpha = 0.7, color = NA) +
  
  geom_boxplot(
    width = 0.18, fill = "white", color = "black", outlier.shape = NA,
    position = position_nudge(x = 0.12), linewidth = 0.5
  ) +
  
  geom_point(aes(x = as.numeric(factor(Environment)) - 0.12, y = Shannon, fill = Environment),
             shape = 21, color = "white", stroke = 0.1,
             size = 1.2, alpha = 0.7, position = position_jitter(width = 0.04, height = 0),
             show.legend = FALSE
  ) +
  scale_fill_manual(values = my_colors_anti) + 
  
  facet_grid(. ~ Panel_Label) +
  
  theme_bw() + 
  theme(
    
    axis.text.y = element_text(colour = "black", size = 11),
    
    axis.text.x = element_text(colour = "black", size = 10, angle = 45, hjust = 1, vjust = 1), 
    axis.title.y = element_text(colour = "black", size = 10),
    
    strip.background = element_rect(fill = "#EFEFEF", colour = "black", linewidth = 0.6), 
    strip.text = element_text(colour = "black", size = 10, face = "bold"), 
    
    panel.grid = element_blank(),
    legend.position = "none"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))) + 
  labs(x = "", y = "Shannon Index")

print(b_anti_clean)



###Fig3-H
# 1. 加载所需的包
# ==============================================================================
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(vegan)
  library(tibble)
  library(phyloseq)
  library(ggplot2)
  library(ggpubr)
  library(see)
})

# ==============================================================================
# 2. 数据路径 (防御系统路径)
# ==============================================================================
matrix_path_ds <- "all_environments_defense_systems_tpm_matrix.tsv"
meta_path_ds   <- "sample_environment_metadata.tsv"

# ==============================================================================
# ==============================================================================
# ==============================================================================
# 3. 数据读取与对齐 (针对列名变更的精准修复版)
# ==============================================================================
# 1. 读入表达矩阵并处理行名
tpm_matrix_ds <- read.delim(matrix_path_ds, sep = "\t", check.names = FALSE)
rownames(tpm_matrix_ds) <- tpm_matrix_ds$ID
tpm_matrix_ds$ID <- NULL 

# 移除 R 可能自动加的 X 前缀
colnames(tpm_matrix_ds) <- gsub("^X", "", colnames(tpm_matrix_ds))
integer_matrix_ds <- round(as.matrix(tpm_matrix_ds) * 100000)

# 2. 读入元数据表
metadata_ds <- read.delim(meta_path_ds, sep = "\t", check.names = FALSE)

metadata_ds <- metadata_ds %>%
  rename(
    SampleID = Sample,          
    Environment = Environment   
  ) %>%
  mutate(
    SampleID = gsub("^X", "", trimws(as.character(SampleID))),
    Environment = trimws(as.character(Environment))
  ) %>% 
  distinct(SampleID, .keep_all = TRUE)

# 3. 样本交集对齐
common_samples <- intersect(colnames(integer_matrix_ds), metadata_ds$SampleID)

# 打印对齐检查信息
cat(paste0("\n检查：表达矩阵共有 ", ncol(integer_matrix_ds), " 个样本\n"))
cat(paste0("检查：元数据共有 ", nrow(metadata_ds), " 个样本\n"))
cat(paste0("成功匹配共同样本：", length(common_samples), " 个\n\n"))

# 4. 根据交集严格过滤数据
integer_matrix_ds <- integer_matrix_ds[, common_samples, drop = FALSE]
metadata_ds <- metadata_ds %>% filter(SampleID %in% common_samples)

metadata_ds <- column_to_rownames(metadata_ds, var = "SampleID")
metadata_ds$Environment <- factor(metadata_ds$Environment)
# 4. 构建 phyloseq 并计算 Alpha 多样性
# ==============================================================================
otu_tab_ds   <- otu_table(integer_matrix_ds, taxa_are_rows = TRUE)
samp_data_ds <- sample_data(metadata_ds)

phy_ds <- phyloseq(otu_tab_ds, samp_data_ds)
alpha_div_ds <- estimate_richness(phy_ds, measures = "Shannon")
alpha_div_ds$SampleID <- rownames(alpha_div_ds)

metadata_ds$SampleID <- rownames(metadata_ds)
alpha_div_ds <- merge(alpha_div_ds, metadata_ds, by = "SampleID")

# 设置专属顶部条形框框标签
alpha_div_ds$Panel_Label <- "Defense System"

# ==============================================================================
# 5. 计算两两比较
# ==============================================================================
cat("\n --- 防御系统 (DS) 两两比较 Wilcoxon 检验 P 值矩阵 ---\n")
pairwise_p_ds <- pairwise.wilcox.test(alpha_div_ds$Shannon, alpha_div_ds$Environment, p.adjust.method = "none")$p.value
print(pairwise_p_ds)

# ==============================================================================
# 6. 配置色板 
# ==============================================================================
my_colors_ds <- c(
  "bee-gut"    = "#FFBE7A", "freshwater" = "#4E79A7", "human-gut"  = "#E15759",
  "marine"     = "#76B7B2", "pig-gut"    = "#59A14F", "soil"       = "#EDC948"
)

# ==============================================================================
# 7. 绘图
# ==============================================================================
b_ds_clean <- ggplot(alpha_div_ds, aes(x = Environment, y = Shannon, fill = Environment)) +
  geom_violinhalf(trim = FALSE, width = 0.8, alpha = 0.7, color = NA) +
  
  geom_boxplot(
    width = 0.18, fill = "white", color = "black", outlier.shape = NA,
    position = position_nudge(x = 0.12), linewidth = 0.5
  ) +
  
  geom_point(aes(x = as.numeric(factor(Environment)) - 0.12, y = Shannon, fill = Environment),
             shape = 21, color = "white", stroke = 0.1,
             size = 1.2, alpha = 0.7, position = position_jitter(width = 0.04, height = 0),
             show.legend = FALSE
  ) +
  scale_fill_manual(values = my_colors_ds) + 
  
  facet_grid(. ~ Panel_Label) +
  
  theme_bw() + 
  theme(
  
    axis.text.y = element_text(colour = "black", size = 11),
    
    axis.text.x = element_text(colour = "black", size = 10, angle = 45, hjust = 1, vjust = 1), 
    axis.title.y = element_text(colour = "black", size = 10),
    
    strip.background = element_rect(fill = "#EFEFEF", colour = "black", linewidth = 0.6), 
    strip.text = element_text(colour = "black", size = 10, face = "bold"), 
    
    panel.grid = element_blank(),
    legend.position = "none"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))) + 
  labs(x = "", y = "Shannon Index")

print(b_ds_clean)
