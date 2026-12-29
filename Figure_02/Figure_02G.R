# R version 4.5.2

library(tidyverse)
library(ggalluvial)

options(lifecycle_verbosity = "quiet")

set_path <- "~/Figure_02/data_table/"
file_name <- "merged_phage_systems_meta_with_host_taxonomy.tsv"
df_systems <- read_tsv(file.path(set_path, file_name))

# 1. 噬菌体精确分类
df_phage_classified <- df_systems %>%
  mutate(
    Phage_Group = case_when(
      Taxonomy == "Caudovirales" ~ "Caudovirales",
      Taxonomy == "Microviridae" ~ "Microviridae",
      Taxonomy == "Inoviridae"   ~ "Inoviridae",
      TRUE                       ~ "Other / Unknown"
    )
  )

# 2. 提取 Top 20 系统
top20_systems <- df_phage_classified %>%
  filter(!is.na(type) & !type %in% c("", "NA", "Unknown")) %>%
  count(type, sort = TRUE) %>%
  slice_max(order_by = n, n = 20) %>%
  pull(type)

# 3. 倒推 Top 5 宿主
top5_hosts_from_top20_systems <- df_phage_classified %>%
  filter(type %in% top20_systems) %>%
  filter(!is.na(Host_Phylum) & !Host_Phylum %in% c("", "NA", "Unknown", "Unknown_Host")) %>%
  count(Host_Phylum, sort = TRUE) %>%
  slice_max(order_by = n, n = 5) %>%
  pull(Host_Phylum)

# 4. 极端保底拉伸算法
df_forced_show <- df_phage_classified %>%
  filter(type %in% top20_systems) %>%
  filter(Host_Phylum %in% top5_hosts_from_top20_systems) %>%
  mutate(
    Host_Group = Host_Phylum,
    System_Group = type
  ) %>%
  count(Host_Group, Phage_Group, System_Group, name = "Count") %>%
  mutate(
    Forced_Visual_Height = case_when(
      Count <= 5 ~ 350,   
      TRUE       ~ Count  
    )
  )

# 转为 Lodes 格式（这里右侧维持各自具体的 System_Group 名称，不合并）
corLodes <- to_lodes_form(
  df_forced_show,
  axes = c("Host_Group", "Phage_Group", "System_Group"),
  id = "Cohort"
)

# ==============================================================================
# 5. 动态构建全局颜色映射表（核心技巧：让同类系统指向相同的颜色值）
# ==============================================================================
all_hosts  <- unique(df_forced_show$Host_Group)
all_phages <- unique(df_forced_show$Phage_Group)
all_systems <- unique(df_forced_show$System_Group)

# 获取系统的活动类型映射 (Defense / Anti-Defense)
system_activity_map <- df_systems %>%
  filter(type %in% top20_systems) %>%
  distinct(type, activity) %>%
  deframe()

# 为左侧宿主和噬菌体分配独立配色
host_palette <- c("#86B1CD", "#DF9B8C", "#B6A0BF", "#929AC2", "#B8BEC6")
host_cols <- host_palette[seq_along(all_hosts)]
phage_cols <- c("#A5C8DF", "#CCB9D2", "#EAB7AC", "#D3D6DB")[seq_along(all_phages)]

defense_base_color     <- "#00688B" # 防御系统：深蓝，与 Figure 1C 一致
antidefense_base_color <- "#CD5B45" # 反防御系统：砖红，与 Figure 1C 一致

# 为右侧每一个具体的系统动态指定颜色：
system_cols <- sapply(all_systems, function(sys) {
  act <- system_activity_map[[sys]]
  if (!is.na(act) && act == "Defense") {
    return(defense_base_color)
  } else {
    return(antidefense_base_color)
  }
})

# 组合成完整的全局颜色向量
global_colors <- c(
  setNames(host_cols, all_hosts),
  setNames(phage_cols, all_phages),
  setNames(system_cols, all_systems)
)

# 6. 绘图
p_sankey_final <- ggplot(
  corLodes,
  aes(
    x = x,
    stratum = stratum,
    alluvium = Cohort,
    y = Forced_Visual_Height,   
    fill = stratum
  )
) +
  geom_flow(
    width = 0.45,
    alpha = 0.6,
    color = "white",
    linewidth = 0.2
  ) +
  geom_stratum(
    width = 0.45,
    color = "grey30",
    linewidth = 0.4
  ) +
  geom_text(
    stat = "stratum",
    aes(label = after_stat(stratum)),
    size = 2.4,
    fontface = "bold",
    check_overlap = FALSE
  ) +
  scale_fill_manual(values = global_colors) +
  scale_y_continuous(expand = c(0.02, 0.02)) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "none",
    plot.margin = margin(t = 5, r = 20, b = 5, l = 20)
  )

print(p_sankey_final)

ggsave("fig1-G.pdf", p_sankey_final, width = 12, height = 7)
ggsave("fig1-G.png", p_sankey_final, width = 12, height = 7, dpi = 300)
