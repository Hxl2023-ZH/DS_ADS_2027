# =========================================================================
# 1. 加载必要的依赖包
# =========================================================================
# R version 4.5.2

library(dplyr)
library(ggplot2)
library(tidyr)
library(patchwork)


file_path <- "~/Figure_02/data_table/merged_phage_systems_meta_with_host_taxonomy.tsv"
setwd("~/Figure_02/")
# 读取文件
raw_df <- read.delim(
  file_path,
  header = TRUE,
  sep = "\t",
  stringsAsFactors = FALSE
)

# 检查是否读取成功
dim(raw_df)
head(raw_df)
# =========================================================================
# 3. 数据清洗与 Taxonomy 重命名
# =========================================================================
df_processed <- raw_df %>%
  mutate(
    Taxonomy = trimws(Taxonomy),
    Taxonomy = case_when(
      Taxonomy %in% c("NCLDV", "Retrovirales", "CressDNAParvo", "", "NA") | is.na(Taxonomy) ~ "Unknown",
      TRUE ~ Taxonomy
    )
  )

# 按 type 类型区分 Defense 与 Anti-Defense
def_df <- df_processed %>% 
  filter(!grepl("^Anti", type, ignore.case = TRUE))

anti_df <- df_processed %>% 
  filter(grepl("^Anti", type, ignore.case = TRUE))

# =========================================================================
# 4. 防御系统数据整理
# =========================================================================
def_cleaned <- def_df %>%
  filter(type != "" & !is.na(type)) %>%
  group_by(Taxonomy, type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Taxonomy) %>%
  mutate(clean_type = case_when(
    Taxonomy == "Caudovirales" ~ {
      r <- min_rank(desc(n))
      ifelse(r <= 6, type, "Other Defense-systems")
    },
    Taxonomy == "Unknown" ~ {
      r <- min_rank(desc(n))
      ifelse(r <= 5, type, "Other Defense-systems")
    },
    TRUE ~ type
  )) %>%
  group_by(Taxonomy, clean_type) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  group_by(Taxonomy) %>%
  mutate(Percentage = n / sum(n)) %>% 
  ungroup() %>%
  mutate(Facet_Group = "Defense Systems")

all_def_types <- unique(def_cleaned$clean_type)
def_no_summary <- all_def_types[all_def_types != "Other Defense-systems"]
def_cleaned$clean_type <- factor(def_cleaned$clean_type, levels = c(def_no_summary, "Other Defense-systems"))

# =========================================================================
# 5. 反防御系统数据整理
# =========================================================================
anti_cleaned <- anti_df %>%
  filter(type != "" & !is.na(type)) %>%
  group_by(Taxonomy, type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Taxonomy) %>%
  mutate(clean_type = case_when(
    Taxonomy == "Caudovirales" ~ {
      r <- min_rank(desc(n))
      ifelse(r <= 6, type, "Other Anti-defense systems")
    },
    Taxonomy == "Unknown" ~ {
      r <- min_rank(desc(n))
      ifelse(r <= 3, type, "Other Anti-defense systems")
    },
    TRUE ~ type
  )) %>%
  group_by(Taxonomy, clean_type) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  group_by(Taxonomy) %>%
  mutate(Percentage = n / sum(n)) %>% 
  ungroup() %>%
  mutate(Facet_Group = "Anti-Defense Systems")

all_anti_types <- unique(anti_cleaned$clean_type)
anti_no_summary <- all_anti_types[all_anti_types != "Other Anti-defense systems"]
anti_cleaned$clean_type <- factor(anti_cleaned$clean_type, levels = c(anti_no_summary, "Other Anti-defense systems"))

# =========================================================================
# 6. 生成调色盘与坐标轴宽度分配
# =========================================================================

palette_def <- c(
  "AbiAlpha" = "#86B1CD", "AbiD" = "#B6A0BF",
  "All_UG" = "#DF9B8C", "NADP" = "#929AC2",
  "PD-Lambda-1" = "#A5C8DF", "RM" = "#729BB9",
  "DS-24" = "#CCB9D2", "Shedu" = "#CF8776",
  "SoFIC" = "#C0C5DF", "Wadjet" = "#C7BDB5",
  "HEC-05" = "#EAB7AC", "Other Defense-systems" = "#D3D6DB"
)
palette_anti <- c(
  "Anti_CBASS" = "#CD5B45", "Anti_CRISPR" = "#EAB7AC",
  "Anti_RM" = "#B6A0BF", "Anti_RecBCD" = "#86B1CD",
  "Anti_TA" = "#929AC2", "Anti_Thoeris" = "#CCB9D2",
  "Other Anti-defense systems" = "#D3D6DB"
)
stopifnot(all(levels(def_cleaned$clean_type) %in% names(palette_def)),
          all(levels(anti_cleaned$clean_type) %in% names(palette_anti)))

# 两侧采用相同的分类顺序，保留各自存在的分类。
taxonomy_order <- c("Caudovirales", "Microviridae", "Inoviridae", "Unknown")
taxonomy_order <- unique(c(taxonomy_order, df_processed$Taxonomy))
def_cleaned$Taxonomy <- factor(def_cleaned$Taxonomy, levels = taxonomy_order)
anti_cleaned$Taxonomy <- factor(anti_cleaned$Taxonomy, levels = taxonomy_order)

num_def_x  <- length(unique(def_cleaned$Taxonomy))
num_anti_x <- length(unique(anti_cleaned$Taxonomy))


outdir <- "Figure_1F"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

make_panel <- function(data, palette, panel_title, accent) {
  sample_totals <- data %>% group_by(Taxonomy) %>% summarise(N = sum(n), .groups = "drop")
  taxa <- levels(droplevels(data$Taxonomy))
  data$Taxonomy <- factor(data$Taxonomy, levels = rev(taxa))
  sample_totals$Taxonomy <- factor(sample_totals$Taxonomy, levels = rev(taxa))
  tax_labels <- setNames(paste0(sample_totals$Taxonomy, "  (n = ",
                               scales::comma(sample_totals$N), ")"), sample_totals$Taxonomy)
  ggplot(data, aes(y = Taxonomy, x = Percentage, fill = clean_type)) +
    geom_col(width = 0.62, color = "white", linewidth = 0.35,
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(Percentage >= 0.045,
                                scales::percent(Percentage, accuracy = 0.1), "")),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              size = 2.6, color = "#252525") +
    scale_fill_manual(values = palette,
                      labels = function(x) gsub("_", " ", x), drop = TRUE) +
    scale_x_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.25),
                       limits = c(0, 1), expand = c(0, 0)) +
    scale_y_discrete(labels = tax_labels) +
    labs(title = panel_title, x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_size = 9, base_family = "sans") +
    theme(
      plot.title = element_text(size = 11, face = "bold", color = accent,
                                margin = margin(b = 10)),
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(color = "#ECEEF1", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      axis.text.y = element_text(color = "#303030", size = 9, hjust = 1),
      axis.text.x = element_text(color = "#505050", size = 8),
      legend.position = "bottom", legend.justification = "left",
      legend.text = element_text(size = 8),
      legend.key.size = grid::unit(3, "mm"),
      legend.spacing.x = grid::unit(2, "mm"),
      plot.margin = margin(6, 8, 6, 8)
    ) + guides(fill = guide_legend(ncol = 4, byrow = TRUE))
}

p_def_candidate <- make_panel(def_cleaned, palette_def, "A   Defense systems", "#00688B")
p_anti_candidate <- make_panel(anti_cleaned, palette_anti, "B   Antidefense systems", "#CD5B45")
p_final <- (p_def_candidate / p_anti_candidate) +
  plot_layout(heights = c(1.2, 1))
if (interactive()) print(p_final)
for (ext in c("png", "pdf", "svg")) {
  device <- switch(ext, png = ragg::agg_png, pdf = grDevices::pdf, svg = svglite::svglite)
  ggsave(file.path(outdir, paste0("Figure_1F.", ext)), plot = p_final,
         device = device, width = 210, height = 190, units = "mm", dpi = 300, bg = "white")
}
