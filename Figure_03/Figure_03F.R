#==========================================================================================
#            Antidefense system composition across environments (heatmap)
#==========================================================================================
# 2026-12-15
# R 4.5.2

library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)

input_file <- "/Users/hxl/Desktop/jida_work/Gao_paper/Figure_3/global_antidefense_systems_count.tsv"
outdir <- "/Users/hxl/Desktop/jida_work/Gao_paper/Figure_3/R_outputs_antidefense/"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

environments <- c("marine", "freshwater", "soil", "human-gut", "pig-gut", "bee-gut")
env_labels <- c("Marine", "Freshwater", "Soil", "Human gut", "Pig gut", "Bee gut")
names(env_labels) <- environments
raw <- read_tsv(input_file, show_col_types = FALSE)

stopifnot(all(c("Environment", "Defense_Type", "Systems_Count") %in% names(raw)),
          !anyNA(raw[c("Environment", "Defense_Type", "Systems_Count")]),
          is.numeric(raw$Systems_Count), all(is.finite(raw$Systems_Count)),
          all(raw$Systems_Count >= 0), setequal(unique(raw$Environment), environments))

counts <- raw %>% group_by(Environment, Defense_Type) %>%
  summarise(Count = sum(Systems_Count), .groups = "drop") %>%
  complete(Environment = environments, Defense_Type, fill = list(Count = 0))

totals <- counts %>% group_by(Environment) %>% summarise(Total = sum(Count), .groups = "drop")

stopifnot(all(totals$Total > 0))

plot_data <- counts %>% left_join(totals, by = "Environment") %>%
  mutate(Percentage = 100 * Count / Total)

# 环境等权排序，避免大数据量环境主导排序；分母始终包含全部系统。
ranking <- plot_data %>% group_by(Defense_Type) %>%
  summarise(Mean_percentage = mean(Percentage), .groups = "drop") %>%
  arrange(desc(Mean_percentage), Defense_Type)

order_systems <- ranking$Defense_Type

plot_data <- plot_data %>% mutate(Environment = factor(Environment, levels = environments))

write_tsv(plot_data, file.path(outdir, "system_counts_and_percentages.tsv"))
write_tsv(ranking, file.path(outdir, "system_ranking.tsv"))
write_tsv(totals, file.path(outdir, "environment_totals.tsv"))

blue_palette <- c("#F8E7E2", "#EAB7AC", "#DF9B8C", "#CD5B45", "#77372E")

positive <- plot_data$Percentage[plot_data$Percentage > 0]
fill_limits <- c(min(0.01, min(positive)), max(50, max(positive)))

base_theme <- theme_minimal(base_size = 14, base_family = "sans") +
  theme(panel.grid = element_blank(), axis.ticks = element_blank(),
        axis.text = element_text(color = "#303030"),
        axis.text.x = element_text(angle = 40, hjust = 1),
        plot.title = element_text(size = 12, face = "bold"),
        plot.margin = margin(10, 10, 10, 10))

make_heatmap <- function(systems, label_cells = FALSE) {
  dat <- plot_data %>% filter(Defense_Type %in% systems) %>%
    mutate(Defense_Type = factor(Defense_Type, levels = rev(systems)),
           Colour_value = if_else(Percentage > 0, Percentage, NA_real_))
  p <- ggplot(dat, aes(Environment, Defense_Type, fill = Colour_value)) +
    geom_tile(color = "white", linewidth = 0.25) +
    scale_x_discrete(labels = env_labels, drop = FALSE, expand = c(0, 0)) +
    scale_y_discrete(expand = c(0, 0)) +
    scale_fill_gradientn(colours = blue_palette, trans = "log10", limits = fill_limits,
                         breaks = c(.01, .1, 1, 10, 50), na.value = "#EEEEF0",
                         name = "Within-environment\nproportion (%)\nLogarithmic scale") +
    labs(x = NULL, y = NULL, caption = "Grey: no recorded occurrence") + base_theme
  if (label_cells) {
    P <- p + coord_fixed(0.75) #
    p <- p + geom_text(data = dat %>% filter(Percentage >= 1),
                       aes(label = sprintf("%.1f", Percentage),
                           color = log10(Percentage / fill_limits[1]) /
                             log10(fill_limits[2] / fill_limits[1]) > .65), size = 2.5) +
      scale_color_manual(values = c("FALSE" = "#303030", "TRUE" = "white"), guide = "none")
  }
  p
}

export_plot <- function(p, stem, width, height) {
  for (ext in c("pdf", "svg", "png")) {
    device <- switch(ext, pdf = grDevices::pdf, svg = svglite::svglite, png = ragg::agg_png)
    ggsave(file.path(outdir, paste0(stem, ".", ext)), p, device = device,
           width = width, height = height, units = "mm", dpi = 300, bg = "white",
           limitsize = FALSE)
  }
}

p_top30 <- make_heatmap(head(order_systems, 30), TRUE) +
  labs(title = "Antidefense system composition across environments")
export_plot(p_top30, "Antidefense_environment_overview_heatmap", 190, 125)
# 完整矩阵不删减系统
p_all <- make_heatmap(order_systems) +
  labs(title = "Environmental distribution of all antidefense systems") +
  theme(axis.text.y = element_text(size = 7))
export_plot(p_all, "Antidefense_environment_all_systems_heatmap", 190, max(250, length(order_systems) * 3.2))
# 各环境前八类，直接标注名称
ranked <- plot_data %>% group_by(Environment) %>%
  arrange(desc(Percentage), Defense_Type, .by_group = TRUE) %>%
  slice_head(n = 8) %>% mutate(Position = row_number()) %>% ungroup() %>%
  mutate(Key = paste(Environment, Position, sep = "___"))
ranked$Key <- factor(ranked$Key, levels = rev(ranked$Key))
label_lookup <- setNames(ranked$Defense_Type, as.character(ranked$Key))
p_ranked <- ggplot(ranked, aes(Percentage, Key)) +
  geom_col(fill = "#DF9B8C", width = .65) +
  geom_text(aes(label = sprintf("%.1f%%", Percentage)), hjust = -.15, size = 2.8) +
  facet_wrap(~ Environment, ncol = 3, scales = "free_y", labeller = as_labeller(env_labels)) +
  scale_y_discrete(labels = label_lookup) +
  scale_x_continuous(limits = c(0, 105), expand = c(0, 0)) +
  labs(x = "Within-environment proportion (%)", y = NULL) + base_theme +
  theme(axis.text.x = element_text(angle = 0), strip.text = element_text(face = "bold"))
export_plot(p_ranked, "Antidefense_environment_top8_ranked", 290, 180)

cat("Completed:", length(order_systems), "systems. Outputs:", outdir, "\n")
