# ============================================================
# 0. 加载 R 包
# ============================================================
# R version 4.5.2

library(dplyr)
library(ggplot2)
library(patchwork)

# ============================================================
# 1. 读取数据
# ============================================================


file_path <- "~/Figure_02/data_table/merged_phage_systems_meta_with_host_taxonomy.tsv"
setwd("~/Figure_02/")


phage_data <- read.delim(
  file_path,
  header = TRUE,
  sep = "\t",
  stringsAsFactors = FALSE
)

# 检查数据
dim(phage_data)
colnames(phage_data)

# ============================================================
# 2. 按基因组汇总系统数量
# ============================================================

genome_summary <- phage_data %>%
  group_by(Sample, activity) %>%
  summarise(
    system_count = n(),
    Length_bp = first(Length),
    .groups = "drop"
  ) %>%
  mutate(
    Length_Mb = Length_bp / 1000000,
    systems_per_mb = system_count / Length_Mb
  )

# ============================================================
# 3. 按基因组长度分组
# ============================================================

step_size <- 0.05

genome_summary <- genome_summary %>%
  mutate(
    size_group = cut(
      Length_Mb,
      breaks = seq(0, 0.5, by = step_size),
      include.lowest = TRUE,
      right = FALSE
    )
  )

# ============================================================
# 4. Defense Systems (DS)
# ============================================================

sub_data_def <- genome_summary %>%
  filter(activity == "Defense", !is.na(size_group))

summary_stats_def <- sub_data_def %>%
  group_by(size_group) %>%
  summarise(
    mean_density = mean(systems_per_mb, na.rm = TRUE),
    sd_density = sd(systems_per_mb, na.rm = TRUE),
    mean_count = mean(system_count, na.rm = TRUE),
    sd_count = sd(system_count, na.rm = TRUE),
    genome_n = n_distinct(Sample),
    .groups = "drop"
  )

# Spearman 相关性
def_cor_data <- sub_data_def %>%
  filter(
    !is.na(Length_Mb),
    !is.na(systems_per_mb),
    is.finite(systems_per_mb)
  )

def_cor <- cor.test(
  def_cor_data$Length_Mb,
  def_cor_data$systems_per_mb,
  method = "spearman",
  exact = FALSE
)

def_rho <- round(unname(def_cor$estimate), 2)

def_p_str <- if (def_cor$p.value < 0.001) {
  "P < 0.001"
} else {
  paste0("P = ", signif(def_cor$p.value, 2))
}

# 图1：DS 系统密度
p1_def <- ggplot(
  summary_stats_def,
  aes(x = size_group, y = mean_density, group = 1)
) +
  geom_line(color = "#00688B", linewidth = 0.6) +
  geom_point(shape = 21, fill = "white", color = "#00688B", stroke = 0.7, size = 2.2) +
  geom_errorbar(
    aes(
      ymin = pmax(0, mean_density - sd_density),
      ymax = mean_density + sd_density
    ),
    width = 0.15,
    color = "#00688B"
  ) +
  annotate(
    "text",
    x = 1,
    y = Inf,
    label = paste0(
      "Spearman rho = ", def_rho,
      "\n", def_p_str
    ),
    hjust = 0,
    vjust = 1.5,
    size = 3
  ) +
  labs(
    title = "A. Defense system density",
    x = "Genome size (Mb)",
    y = "Mean systems per Mb"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# 图2：每个基因组的 DS 数量
p2_def <- ggplot(
  summary_stats_def,
  aes(x = size_group, y = mean_count, group = 1)
) +
  geom_line(color = "#00688B", linewidth = 0.6) +
  geom_point(shape = 21, fill = "white", color = "#00688B", stroke = 0.7, size = 2.2) +
  geom_errorbar(
    aes(
      ymin = pmax(0, mean_count - sd_count),
      ymax = mean_count + sd_count
    ),
    width = 0.15,
    color = "#00688B"
  ) +
  geom_text(
    aes(y = mean_count + coalesce(sd_count, 0), label = sprintf("%.1f", mean_count)),
    vjust = -1,
    size = 3
  ) +
  labs(
    title = "B. Defense systems per genome",
    x = "Genome size (Mb)",
    y = "Mean number of systems"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# 图3：每个长度区间的基因组数量
p3_def <- ggplot(
  summary_stats_def,
  aes(x = size_group, y = genome_n)
) +
  geom_col(fill = "#86B1CD", width = 0.7) +
  geom_text(
    aes(label = genome_n),
    vjust = -0.3,
    size = 3
  ) +
  labs(
    title = "C. Number of genomes",
    x = "Genome size (Mb)",
    y = "Number of genomes"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# DS 三联图
plot_def <- p1_def / p2_def / p3_def

# ============================================================
# 5. Anti-Defense Systems (ADS)
# ============================================================

sub_data_anti <- genome_summary %>%
  filter(activity == "Antidefense", !is.na(size_group))

summary_stats_anti <- sub_data_anti %>%
  group_by(size_group) %>%
  summarise(
    mean_density = mean(systems_per_mb, na.rm = TRUE),
    sd_density = sd(systems_per_mb, na.rm = TRUE),
    mean_count = mean(system_count, na.rm = TRUE),
    sd_count = sd(system_count, na.rm = TRUE),
    genome_n = n_distinct(Sample),
    .groups = "drop"
  )

# Spearman 相关性
anti_cor_data <- sub_data_anti %>%
  filter(
    !is.na(Length_Mb),
    !is.na(systems_per_mb),
    is.finite(systems_per_mb)
  )

anti_cor <- cor.test(
  anti_cor_data$Length_Mb,
  anti_cor_data$systems_per_mb,
  method = "spearman",
  exact = FALSE
)

anti_rho <- round(unname(anti_cor$estimate), 2)

anti_p_str <- if (anti_cor$p.value < 0.001) {
  "P < 0.001"
} else {
  paste0("P = ", signif(anti_cor$p.value, 2))
}

# 图1：ADS 系统密度
p1_anti <- ggplot(
  summary_stats_anti,
  aes(x = size_group, y = mean_density, group = 1)
) +
  geom_line(color = "#CD5B45", linewidth = 0.6) +
  geom_point(shape = 21, fill = "white", color = "#CD5B45", stroke = 0.7, size = 2.2) +
  geom_errorbar(
    aes(
      ymin = pmax(0, mean_density - sd_density),
      ymax = mean_density + sd_density
    ),
    width = 0.15,
    color = "#CD5B45"
  ) +
  annotate(
    "text",
    x = 1,
    y = Inf,
    label = paste0(
      "Spearman rho = ", anti_rho,
      "\n", anti_p_str
    ),
    hjust = 0,
    vjust = 1.5,
    size = 3
  ) +
  labs(
    title = "D. Anti-defense system density",
    x = "Genome size (Mb)",
    y = "Mean systems per Mb"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# 图2：每个基因组的 ADS 数量
p2_anti <- ggplot(
  summary_stats_anti,
  aes(x = size_group, y = mean_count, group = 1)
) +
  geom_line(color = "#CD5B45", linewidth = 0.6) +
  geom_point(shape = 21, fill = "white", color = "#CD5B45", stroke = 0.7, size = 2.2) +
  geom_errorbar(
    aes(
      ymin = pmax(0, mean_count - sd_count),
      ymax = mean_count + sd_count
    ),
    width = 0.15,
    color = "#CD5B45"
  ) +
  geom_text(
    aes(y = mean_count + coalesce(sd_count, 0), label = sprintf("%.1f", mean_count)),
    vjust = -1,
    size = 3
  ) +
  labs(
    title = "E. Anti-defense systems per genome",
    x = "Genome size (Mb)",
    y = "Mean number of systems"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# 图3：每个长度区间的基因组数量
p3_anti <- ggplot(
  summary_stats_anti,
  aes(x = size_group, y = genome_n)
) +
  geom_col(fill = "#CD5B45", width = 0.7) +
  geom_text(
    aes(label = genome_n),
    vjust = -0.3,
    size = 3
  ) +
  labs(
    title = "F. Number of genomes",
    x = "Genome size (Mb)",
    y = "Number of genomes"
  ) +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 8))
  )

# ADS 三联图
plot_anti <- p1_anti / p2_anti / p3_anti

# ============================================================
# 6. 保留原始坐标刻度，统一图形样式；误差线为均值 ± SD。
# ============================================================

visible_bins <- levels(genome_summary$size_group)[seq_len(8)]
polish_panel <- function(p) {
  p$data <- p$data[p$data$size_group %in% visible_bins, , drop = FALSE]
  p + scale_x_discrete(limits = visible_bins, drop = FALSE) +
    theme(axis.text = element_text(color = "#404040", size = 8),
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.line = element_line(linewidth = 0.4, color = "#505050"),
          axis.ticks = element_line(linewidth = 0.3),
          plot.margin = margin(8, 10, 8, 8))
}
p1_def <- polish_panel(p1_def)
p2_def <- polish_panel(p2_def)
p3_def <- polish_panel(p3_def)
p1_anti <- polish_panel(p1_anti)
p2_anti <- polish_panel(p2_anti)
p3_anti <- polish_panel(p3_anti)

hide_upper_x <- theme(
  axis.text.x = element_blank(),
  axis.ticks.x = element_blank(),
  axis.title.x = element_blank()
)
p1_def <- p1_def + hide_upper_x
p2_def <- p2_def + hide_upper_x
p1_anti <- p1_anti + hide_upper_x
p2_anti <- p2_anti + hide_upper_x
plot_def <- p1_def / p2_def / p3_def
plot_anti <- p1_anti / p2_anti / p3_anti
if (interactive()) {
  print(plot_def)
  print(plot_anti)
}

# ============================================================
# 7. 导出矢量图片、预览及统计表
# ============================================================
outdir <- "Figure_1IJ"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
write.table(summary_stats_def, file.path(outdir, "Defense_genome_size_summary.tsv"),
            sep = "\t", quote = FALSE, row.names = FALSE)
write.table(summary_stats_anti, file.path(outdir, "Antidefense_genome_size_summary.tsv"),
            sep = "\t", quote = FALSE, row.names = FALSE)
plots <- list(Figure_1I = plot_def, Figure_1J = plot_anti)
for (name in names(plots)) {
  for (ext in c("pdf", "svg", "png")) {
    device <- switch(ext, pdf = grDevices::pdf, svg = svglite::svglite, png = ragg::agg_png)
    ggsave(file.path(outdir, paste0(name, ".", ext)), plot = plots[[name]],
           device = device, width = 180, height = 230, units = "mm", dpi = 300, bg = "white")
  }
}
