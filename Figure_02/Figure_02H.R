
# R version 4.5.2

library(ggplot2)
library(patchwork)

# ------------------------------------------------------------------------------
# 1. 设置工作目录并动态读取数据
# ------------------------------------------------------------------------------

project_dir <- "~/Figure_02"

file_name <- file.path(project_dir, "data_table", "phage_defense_metadata.tsv")

if (!file.exists(file_name)) {
  stop(paste0("未在 Figure_12/data_table/ 目录下找到 ", file_name))
}

data <- read.delim(file_name, sep = "\t", stringsAsFactors = FALSE)

# ------------------------------------------------------------------------------
# 2. 智能列名模糊匹配
# ------------------------------------------------------------------------------

all_cols <- colnames(data)

lifestyle_col <- all_cols[tolower(all_cols) == "lifestyle"][1]
activity_col  <- all_cols[tolower(all_cols) == "activity"][1]
phage_id_col  <- all_cols[tolower(all_cols) == "phage_id"][1]

lifestyles <- data[[lifestyle_col]]
activities <- data[[activity_col]]
phage_ids  <- data[[phage_id_col]]

# ------------------------------------------------------------------------------
# 3. 动态统计与核心数据清洗
# ------------------------------------------------------------------------------

system_table <- table(lifestyles, activities)

chi2_result <- chisq.test(system_table)

res_mat <- chi2_result$residuals


profile_data <- data.frame(
  Phage_ID = phage_ids,
  Lifestyle = lifestyles,
  Activity = activities,
  stringsAsFactors = FALSE
)

profile_data <- profile_data[
  !is.na(profile_data$Phage_ID) &
    !is.na(profile_data$Lifestyle) &
    !is.na(profile_data$Activity),
]

phage_profiles <- aggregate(
  Activity ~ Phage_ID + Lifestyle,
  data = profile_data,
  FUN = function(x) paste(unique(x), collapse = ";")
)

check_status <- function(acts) {
  
  has_def <- grepl("(^|;)Defense($|;)", acts)
  
  has_ant <- grepl("(^|;)Antidefense($|;)", acts)
  
  if (has_def && has_ant) return("Both")
  
  if (has_def) return("Only Defense")
  
  if (has_ant) return("Only Antidefense")
  
  return("None")
}

status_vector <- vapply(
  phage_profiles$Activity,
  check_status,
  character(1)
)

lifestyle_vector <- phage_profiles$Lifestyle

phage_table <- table(status_vector, lifestyle_vector)

expected_order <- c("Only Defense", "Only Antidefense", "Both")

phage_table <- phage_table[
  intersect(expected_order, rownames(phage_table)),
  ,
  drop = FALSE
]

# ------------------------------------------------------------------------------
# 4. 开始构建组合图
# ------------------------------------------------------------------------------

# ------【左图：图 1 噬菌体个体层面的武器装备分布（添加格内数字 + 图例下置）】------

df1 <- as.data.frame(prop.table(phage_table, margin = 2) * 100)

colnames(df1) <- c("Status", "Lifestyle", "Percentage")

df1$Status <- factor(df1$Status, levels = expected_order)

p1 <- ggplot(df1, aes(x = Lifestyle, y = Percentage, fill = Status)) +
  
  geom_bar(stat = "identity", width = 0.6, color = "white", linewidth = 0.35) +
  
  geom_text(aes(label = paste0(round(Percentage, 1), "%")),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "plain", size = 2.7) +
  
  scale_fill_manual(values = c("Only Defense" = "#00688B",
                               "Only Antidefense" = "#CD5B45",
                               "Both" = "#9B7AA0")) +
  
  labs(x = NULL, y = "Phages with detected systems (%)", fill = NULL, title = "A   Phage profiles") +
  
  theme_classic(base_family = "sans") +
  
  theme(plot.title = element_text(size = 11, face = "bold", margin = margin(b = 10)),
        legend.position = "bottom",
        legend.text = element_text(size = 8),
        axis.title = element_text(size = 10),
        axis.text = element_text(color = "#303030", size = 9))


# ------【中图：图 2 温和与烈性分别检出的系统总数（图例下置）】------

df2 <- as.data.frame(system_table)

colnames(df2) <- c("Lifestyle", "Activity", "Count")

p2 <- ggplot(df2, aes(x = Lifestyle, y = Count, fill = Activity)) +
  
  geom_bar(stat = "identity", position = position_dodge(0.75), width = 0.6, color = "white", linewidth = 0.35) +
  
  geom_text(aes(label = Count), position = position_dodge(0.75), vjust = -0.5, size = 3) +
  
  scale_fill_manual(values = c("Antidefense" = "#CD5B45", "Defense" = "#00688B")) +
  
  labs(x = NULL, y = "System records", fill = NULL, title = "B   Detected systems") +
  
  ylim(0, max(df2$Count) * 1.15) +
  
  theme_classic(base_family = "sans") +
  
  theme(plot.title = element_text(size = 11, face = "bold", margin = margin(b = 10)),
        legend.position = "bottom",
        legend.text = element_text(size = 8),
        axis.title = element_text(size = 10),
        axis.text = element_text(color = "#303030", size = 9))


# ------【右图：图 3 统计学卡方检验残差图（保持无图例）】------

df3 <- as.data.frame(as.table(res_mat))

colnames(df3) <- c("Lifestyle", "Activity", "Residual")

df3$ColorGroup <- ifelse(df3$Residual > 0, "Positive", "Negative")

df3$Label <- ifelse(df3$Residual > 0,
                    paste0("+", round(df3$Residual, 2)),
                    as.character(round(df3$Residual, 2)))

chi2_val_rounded <- round(chi2_result$statistic, 2)

p_val_formatted <- format.pval(chi2_result$p.value, digits = 3)

p3 <- ggplot(df3, aes(x = Lifestyle, y = Activity, fill = Residual)) +
  
  geom_tile(color = "white", linewidth = 1) +
  
  geom_text(aes(label = Label, color = abs(Residual) > 0.55 * max(abs(Residual))),
            size = 3.5, show.legend = FALSE) +
  scale_color_manual(values = c("FALSE" = "#303030", "TRUE" = "white")) +
  
  scale_fill_gradient2(low = "#5965A3", mid = "#FAFAFA", high = "#DC8C7D",
                       midpoint = 0, limits = c(-1, 1) * max(abs(df3$Residual)),
                       name = "Pearson residual",
                       guide = guide_colorbar(direction = "horizontal",
                                              title.position = "top",
                                              barwidth = grid::unit(25, "mm"),
                                              barheight = grid::unit(2, "mm"))) +
  
  labs(x = NULL, y = NULL, title = "C   Association residuals",
       caption = paste0("Chi-sq: ", chi2_val_rounded, "   p-val: ", p_val_formatted)) +
  
  theme_minimal() +
  
  theme(plot.title = element_text(size = 11, face = "bold", margin = margin(b = 10)),
        legend.position = "bottom",
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 7),
        plot.caption = element_text(color = "#505050", size = 8, hjust = 0.5),
        axis.title = element_text(size = 10),
        axis.text = element_text(color = "#303030", size = 9),
        panel.grid = element_blank())


# ------------------------------------------------------------------------------
# 5. 三图拼接并排展示
# ------------------------------------------------------------------------------

p_final <- (p1 + p2 + p3) + plot_layout(widths = c(1, 1, 1.1)) &
  theme(plot.margin = margin(8, 10, 8, 10))
if (interactive()) print(p_final)

# 导出矢量文件和预览图。
outdir <- file.path(project_dir, "Figure_1H")
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
for (ext in c("pdf", "svg", "png")) {
  device <- switch(ext, pdf = grDevices::pdf, svg = svglite::svglite, png = ragg::agg_png)
  ggsave(file.path(outdir, paste0("Figure_1H.", ext)), plot = p_final,
         device = device, width = 260, height = 110, units = "mm", dpi = 300, bg = "white")
}
