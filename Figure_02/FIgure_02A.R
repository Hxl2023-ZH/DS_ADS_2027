# ============================================================
# Global geographic distribution of phage records
# ============================================================


# ============================================================
# 1. 加载必要的 R 包
# ============================================================
# R version 4.5.2

# 首次运行时安装
# install.packages(c(
#   "ggplot2",
#   "dplyr",
#   "readr",
#   "stringr",
#   "sf",
#   "rnaturalearth",
#   "rnaturalearthdata",
#   "countrycode",
#   "scales",
#   "svglite",
#   "ragg"
# ))

library(ggplot2)
library(dplyr)
library(readr)
library(stringr)
library(sf)
library(rnaturalearth)
library(countrycode)
library(scales)


# ============================================================
# 2. 参数设置
# ============================================================

setwd("~/")

input_file <- paste0(
  "data_table/",
  "All_12W_Phage_Continent_and_Country.txt"
)

outdir <- "Geographic_distribution_warm"

dir.create(
  outdir,
  recursive = TRUE,
  showWarnings = FALSE
)

# 基础绘图参数
base_size   <- 14
font_family <- "sans"

# 输出图幅大小（mm）
figure_width  <- 180
figure_height <- 100

# 位图分辨率
figure_dpi <- 600

# 严格检查国家名称与地图匹配情况
strict_matching <- TRUE

# 沿用原始代码中的地理归并规则
merge_hong_kong <- TRUE

# 是否显示国家代表点
# 圆点表示国家代表位置，不代表真实采样地点
show_country_points <- TRUE

# 地图投影：Equal Earth
map_crs <- "EPSG:8857"

# 暖色系连续渐变
map_colors <- c(
  "#FEE8C8",
  "#F4D0A0",
  "#E5AE78",
  "#CC8052",
  "#A64C35",
  "#702820"
)

# 无记录地区
no_data_color <- "#E8E8E8"

# 国家边界颜色
border_color <- "#FFFFFF"

# 国家边界线宽
border_width <- 0.12


# ============================================================
# 3. 读取原始地理元数据
# ============================================================

df <- read_tsv(
  input_file,
  col_names = c(
    "File",
    "Continent",
    "Country"
  ),
  col_types = cols(
    .default = col_character()
  ),
  na = c(
    "",
    "NA",
    "N/A",
    "NULL"
  ),
  trim_ws = TRUE,
  show_col_types = FALSE
)

# 检查文件解析问题
if (nrow(problems(df)) > 0) {

  write_tsv(
    problems(df),
    file.path(
      outdir,
      "input_parsing_problems.tsv"
    )
  )

  stop("Input file contains parsing problems.")
}

# 清理字符串中的多余空格
df <- df %>%
  mutate(
    across(
      c(File, Continent, Country),
      str_squish
    )
  )

n_raw <- nrow(df)

if (n_raw == 0) {
  stop("The input file is empty.")
}

cat("\nTotal input records:", n_raw, "\n")


# ============================================================
# 4. 检查重复记录
# ============================================================

# 注意：
# 本脚本保留原始代码的逐行统计方式。
# 仅报告重复记录，不自动去重。

duplicate_files <- df %>%
  filter(!is.na(File)) %>%
  count(
    File,
    name = "N_records",
    sort = TRUE
  ) %>%
  filter(N_records > 1)

write_tsv(
  duplicate_files,
  file.path(
    outdir,
    "duplicate_file_records.tsv"
  )
)

cat(
  "Duplicated File identifiers:",
  nrow(duplicate_files),
  "\n"
)


# ============================================================
# 5. 地理信息初步分类
# ============================================================

unknown_terms <- c(
  "",
  "unknown",
  "unclassified",
  "unidentified",
  "not available",
  "not provided",
  "not collected",
  "missing",
  "unspecified",
  "none"
)

# 明确不属于国家级地图的海洋地理名称
marine_terms <- c(
  "atlantic ocean",
  "pacific ocean",
  "indian ocean",
  "arctic ocean",
  "southern ocean",
  "antarctic ocean",
  "north atlantic ocean",
  "south atlantic ocean",
  "north pacific ocean",
  "south pacific ocean",
  "mediterranean sea",
  "south china sea",
  "north sea",
  "baltic sea",
  "red sea",
  "caribbean sea",
  "arabian sea",
  "bering sea",
  "gulf of mexico"
)

df <- df %>%
  mutate(
    Country_lower = str_to_lower(Country),

    Status = case_when(

      is.na(Country) |
        Country_lower %in% unknown_terms ~
        "Unknown geographic origin",

      Country_lower %in% marine_terms ~
        "Marine geographic origin",

      TRUE ~ "Country candidate"
    )
  )


# ============================================================
# 6. 国家名称与 ISO3 编码标准化
# ============================================================

# 补充特殊国家名称及常用缩写
custom_country <- c(
  "united states"              = "USA",
  "united states of america"   = "USA",
  "usa"                        = "USA",
  "u.s.a."                     = "USA",
  "uk"                         = "GBR",
  "united kingdom"             = "GBR",
  "great britain"              = "GBR",
  "china"                      = "CHN",
  "chn"                        = "CHN",
  "hong kong"                  = "HKG",
  "hong kong sar"              = "HKG",
  "russia"                     = "RUS",
  "russian federation"         = "RUS",
  "viet nam"                   = "VNM",
  "vietnam"                    = "VNM",
  "united republic of tanzania" = "TZA",
  "tanzania"                   = "TZA",
  "cote d'ivoire"              = "CIV",
  "côte d'ivoire"              = "CIV",
  "ivory coast"                = "CIV",
  "south korea"                = "KOR",
  "republic of korea"          = "KOR",
  "north korea"                = "PRK",
  "czech republic"             = "CZE",
  "czechia"                    = "CZE",
  "antarctica"                 = "ATA",
  "ata"                        = "ATA"
)

# 国家编码转换函数
convert_iso3 <- function(x) {

  x <- str_squish(x)

  # 手动补充映射
  manual <- unname(
    custom_country[str_to_lower(x)]
  )

  # 标准国家名称
  by_name <- countrycode(
    x,
    origin = "country.name",
    destination = "iso3c",
    warn = FALSE
  )

  # ISO2 编码
  by_iso2 <- countrycode(
    toupper(x),
    origin = "iso2c",
    destination = "iso3c",
    warn = FALSE
  )

  # ISO3 编码
  by_iso3 <- countrycode(
    toupper(x),
    origin = "iso3c",
    destination = "iso3c",
    warn = FALSE
  )

  coalesce(
    manual,
    by_name,
    by_iso2,
    by_iso3
  )
}

# 仅转换国家级候选记录
df$ISO3 <- NA_character_

candidate <- df$Status == "Country candidate"

df$ISO3[candidate] <- convert_iso3(
  df$Country[candidate]
)

# 沿用原始脚本的香港记录归并方式
if (merge_hong_kong) {

  df <- df %>%
    mutate(
      ISO3 = if_else(
        !is.na(ISO3) & ISO3 == "HKG",
        "CHN",
        ISO3
      )
    )
}

# 保留原始 Continent 字段，
# 新增修正后的 Continent_clean 字段
df <- df %>%
  mutate(
    Continent_clean = case_when(

      !is.na(ISO3) & ISO3 == "ATA" ~
        "Antarctica",

      TRUE ~ Continent
    )
  )

# 标记无法识别的国家名称
df <- df %>%
  mutate(
    Status = case_when(

      Status == "Country candidate" &
        is.na(ISO3) ~
        "Unrecognized country",

      TRUE ~ Status
    )
  )


# ============================================================
# 7. 获取世界地图
# ============================================================

# Natural Earth 1:50m 地图
# 重要：保留 Antarctica，不进行南极洲过滤

world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

# 检查必要字段
required_columns <- c(
  "admin",
  "iso_a3",
  "iso_a3_eh"
)

if (!all(required_columns %in% names(world))) {
  stop("Required Natural Earth fields are missing.")
}

# 统一地图中的国家编码
world <- world %>%
  mutate(
    ISO3 = case_when(

      # 显式指定南极洲编码
      admin == "Antarctica" ~ "ATA",

      # 优先使用标准 ISO3
      !is.na(iso_a3) &
        iso_a3 != "-99" ~ iso_a3,

      # 使用补充编码
      !is.na(iso_a3_eh) &
        iso_a3_eh != "-99" ~ iso_a3_eh,

      TRUE ~ NA_character_
    )
  )

# 与原始记录采用相同的归并规则
if (merge_hong_kong) {

  world <- world %>%
    mutate(
      ISO3 = if_else(
        !is.na(ISO3) & ISO3 == "HKG",
        "CHN",
        ISO3
      )
    )
}

# 在投影之前处理日期变更线，避免地理坐标系下整体修复产生切割伪影。
world <- st_transform(world, 4326)
world <- st_wrap_dateline(
  world,
  options = c("WRAPDATELINE=YES", "DATELINEOFFSET=10"),
  quiet = TRUE
)
world <- world[!st_is_empty(world), ]
world_projected <- st_transform(world, crs = map_crs)

valid_geometry <- st_is_valid(world_projected)
invalid_index <- which(is.na(valid_geometry) | !valid_geometry)
cat("Invalid projected geometries:", length(invalid_index), "\n")
if (length(invalid_index) > 0) {
  st_geometry(world_projected)[invalid_index] <- st_make_valid(
    st_geometry(world_projected)[invalid_index]
  )
}
world_projected <- st_collection_extract(
  world_projected, "POLYGON", warn = FALSE
)
world_projected <- world_projected[!st_is_empty(world_projected), ]
stopifnot(all(st_is_valid(world_projected) %in% TRUE))

# 检查南极洲是否存在
if (!any(
  world_projected$ISO3 == "ATA",
  na.rm = TRUE
)) {
  stop("Antarctica geometry is missing.")
}

cat("Antarctica geometry retained.\n")


# ============================================================
# 8. 检查国家与地图几何的匹配情况
# ============================================================

map_iso3 <- unique(
  na.omit(world_projected$ISO3)
)

df <- df %>%
  mutate(
    Status = case_when(

      Status == "Country candidate" &
        !is.na(ISO3) &
        ISO3 %in% map_iso3 ~
        "Mapped",

      Status == "Country candidate" &
        !is.na(ISO3) &
        !ISO3 %in% map_iso3 ~
        "Missing map geometry",

      TRUE ~ Status
    )
  )

mapped <- df$Status == "Mapped"

problem <- df$Status %in% c(
  "Unrecognized country",
  "Missing map geometry"
)

# 输出未匹配记录
write_tsv(
  df[problem, ],
  file.path(
    outdir,
    "unmatched_countries.tsv"
  )
)

# 输出所有地理名称映射关系
country_mapping <- df %>%
  count(
    Country,
    ISO3,
    Status,
    name = "Count",
    sort = TRUE
  )

write_tsv(
  country_mapping,
  file.path(
    outdir,
    "country_name_mapping.tsv"
  )
)

# 输出未知来源和海洋来源记录
non_country_records <- df %>%
  filter(
    Status %in% c(
      "Unknown geographic origin",
      "Marine geographic origin"
    )
  )

write_tsv(
  non_country_records,
  file.path(
    outdir,
    "non_country_records.tsv"
  )
)

# 保存清理后的完整元数据
write_tsv(
  df,
  file.path(
    outdir,
    "cleaned_geographic_metadata.tsv"
  )
)


# ============================================================
# 9. 统计各国家及地理区域的噬菌体记录数
# ============================================================

counts <- df %>%
  filter(Status == "Mapped") %>%
  count(
    ISO3,
    name = "Count",
    sort = TRUE
  ) %>%
  mutate(

    Country = countrycode(
      ISO3,
      origin = "iso3c",
      destination = "country.name",
      warn = FALSE
    ),

    Country = if_else(
      ISO3 == "ATA",
      "Antarctica",
      Country
    ),

    Continent = countrycode(
      ISO3,
      origin = "iso3c",
      destination = "continent",
      warn = FALSE
    ),

    Continent = if_else(
      ISO3 == "ATA",
      "Antarctica",
      Continent
    ),

    Percentage_mapped = Count / sum(Count) * 100,

    Percentage_total = Count / n_raw * 100

  ) %>%
  select(
    ISO3,
    Country,
    Continent,
    Count,
    Percentage_mapped,
    Percentage_total
  )

# 检查是否存在有效记录
if (nrow(counts) == 0) {
  stop("No valid geographic records available.")
}

# 检查统计一致性
stopifnot(
  sum(counts$Count) == sum(mapped)
)

# 输出国家及地理区域计数表
write_tsv(
  counts,
  file.path(
    outdir,
    "country_phage_counts.tsv"
  )
)

print(counts, n = 20)


# ============================================================
# 10. 地理信息质量控制
# ============================================================

n_mapped <- sum(mapped)

n_unmatched <- sum(problem)

n_unknown <- sum(
  df$Status == "Unknown geographic origin"
)

n_marine <- sum(
  df$Status == "Marine geographic origin"
)

n_candidate <- n_mapped + n_unmatched

n_antarctica <- sum(
  counts$Count[counts$ISO3 == "ATA"]
)

mapping_rate <- if (n_candidate > 0) {

  n_mapped / n_candidate * 100

} else {

  NA_real_
}

# 检查所有记录是否均有明确处理状态
stopifnot(
  n_raw ==
    n_mapped +
    n_unmatched +
    n_unknown +
    n_marine
)

qc_summary <- tibble(
  Metric = c(
    "Total input records",
    "Country-level candidate records",
    "Successfully mapped records",
    "Unmatched records",
    "Unknown geographic records",
    "Marine geographic records",
    "Mapped countries and geographic regions",
    "Antarctica records",
    "Country-level mapping rate (%)",
    "Mapped proportion of total records (%)"
  ),

  Value = c(
    n_raw,
    n_candidate,
    n_mapped,
    n_unmatched,
    n_unknown,
    n_marine,
    nrow(counts),
    n_antarctica,
    mapping_rate,
    n_mapped / n_raw * 100
  )
)

write_tsv(
  qc_summary,
  file.path(
    outdir,
    "geographic_QC_summary.tsv"
  )
)

cat("\n")
cat("========================================\n")
cat("Geographic mapping QC\n")
cat("========================================\n")
cat("Total records       :", n_raw, "\n")
cat("Mapped records      :", n_mapped, "\n")
cat("Unmatched records   :", n_unmatched, "\n")
cat("Unknown records     :", n_unknown, "\n")
cat("Marine records      :", n_marine, "\n")
cat("Countries / regions :", nrow(counts), "\n")
cat("Antarctica records  :", n_antarctica, "\n")
cat(
  "Mapping rate        :",
  sprintf("%.4f%%", mapping_rate),
  "\n"
)
cat("========================================\n")

# 严格质控
if (n_unmatched > 0) {

  msg <- sprintf(
    paste0(
      "%d records need review. ",
      "Mapping rate: %.4f%%. ",
      "See unmatched_countries.tsv."
    ),
    n_unmatched,
    mapping_rate
  )

  if (strict_matching) {

    stop(msg, call. = FALSE)

  } else {

    warning(msg, call. = FALSE)
  }
}


# ============================================================
# 11. 将噬菌体计数匹配至地图
# ============================================================

map_bg <- world_projected %>%
  left_join(
    counts %>%
      select(ISO3, Count),
    by = "ISO3"
  )

# 有记录的地理区域
map_with_records <- map_bg %>%
  filter(!is.na(Count))

# 无记录的地理区域
map_without_records <- map_bg %>%
  filter(is.na(Count))


# ============================================================
# 12. 设置连续对数色阶
# ============================================================

max_count <- max(counts$Count)

# 色阶最小值固定为 1
# 防止所有国家记录数均为 1 时色阶退化
fill_limits <- c(
  1,
  max(10, max_count)
)

# 自动生成 10 的整数次幂刻度
log_breaks <- 10^seq(
  from = 0,
  to = floor(log10(fill_limits[2]))
)

# 若数据范围较小，增加中间刻度
if (length(log_breaks) < 3) {

  log_breaks <- sort(
    unique(
      c(
        log_breaks,
        2,
        5,
        20,
        50
      )
    )
  )
}

log_breaks <- log_breaks[
  log_breaks >= fill_limits[1] &
    log_breaks <= fill_limits[2]
]


# ============================================================
# 13. 地图主题
# ============================================================

theme_map <- theme_void(
  base_size = base_size,
  base_family = font_family
) +
  theme(
    text = element_text(
      color = "#303030"
    ),

    plot.background = element_rect(
      fill = "white",
      color = NA
    ),

    panel.background = element_rect(
      fill = "white",
      color = NA
    ),

    legend.background = element_rect(
      fill = "white",
      color = NA
    ),

    legend.key = element_rect(
      fill = "white",
      color = NA
    ),

    legend.position = "right",
    legend.direction = "vertical",
    legend.box = "vertical",
    legend.box.just = "center",

    legend.title = element_text(
      size = 9,
      face = "plain",
      color = "#303030"
    ),

    legend.text = element_text(
      size = 8,
      color = "#404040"
    ),

    legend.spacing.x = grid::unit(
      0.4, "cm"
    ),

    legend.margin = margin(
      2, 3, 2, 3
    ),

    legend.box.margin = margin(
      3, 0, 0, 0
    ),

    plot.margin = margin(
      5, 5, 5, 5,
      unit = "mm"
    )
  )


# ============================================================
# 14. 绘制世界地图（修复图例兼容性问题）
# ============================================================

p_map <- ggplot() +

  # ----------------------------------------------------------
  # 图层 1：统一绘制所有国家和地理区域
  # ----------------------------------------------------------

  geom_sf(
    data = map_bg,
    aes(fill = Count),
    color = border_color,
    linewidth = border_width
  ) +

  # ----------------------------------------------------------
  # 暖色系连续对数色阶
  # ----------------------------------------------------------

  scale_fill_gradientn(
    colors = map_colors,

    trans = "log10",

    limits = fill_limits,

    breaks = log_breaks,

    labels = function(x) ifelse(x >= 1000, paste0(x / 1000, "k"), as.character(x)),

    na.value = no_data_color,

    name = "Number of\nphage records",

    guide = guide_colorbar(
      order = 1,

      direction = "vertical",

      title.position = "top",

      title.hjust = 0.5,

      label.position = "right",

      barwidth = grid::unit(
        0.25, "cm"
      ),

      barheight = grid::unit(
        2.8, "cm"
      ),

      ticks.colour = "#555555"
    )
  ) +

  # ----------------------------------------------------------
  # 图层 2：独立生成无记录地区的图例
  # NA 坐标确保不会在地图上绘制实际点
  # ----------------------------------------------------------

  geom_point(
    data = data.frame(
      x = NA_real_,
      y = NA_real_,
      Status = "No records"
    ),

    aes(
      x = x,
      y = y,
      shape = Status
    ),

    fill = no_data_color,

    color = "#B0B0B0",

    size = 2.5,

    stroke = 0.3,

    inherit.aes = FALSE,

    show.legend = TRUE,

    na.rm = TRUE
  ) +

  scale_shape_manual(
    name = NULL,

    values = c(
      "No records" = 22
    ),

    guide = guide_legend(
      order = 2,

      override.aes = list(
        alpha = 1,
        size = 2.5,
        fill = no_data_color,
        color = "#B0B0B0"
      )
    )
  ) +

  # ----------------------------------------------------------
  # Equal Earth 等积投影
  # ----------------------------------------------------------

  coord_sf(
    crs = st_crs(map_crs),
    datum = NA,
    expand = FALSE
  ) +

  labs(
    title = NULL,
    subtitle = NULL,
    x = NULL,
    y = NULL
  ) +

  # 全球投影下距离比例随位置变化，因此省略比例尺。
  theme_map


# ============================================================
# 显示地图
# ============================================================

if (interactive()) print(p_map)

# ============================================================
# 15. 可选：添加国家代表点
# ============================================================

# 由 show_country_points 控制显示。
# 代表点仅表示国家或地理区域，
# 不代表噬菌体的真实采样位置。

if (show_country_points) {

  country_geometry <- world_projected %>%

    filter(
      !is.na(ISO3),
      ISO3 %in% counts$ISO3
    ) %>%

    group_by(ISO3) %>%

    summarise(
      .groups = "drop"
    )

  # 提取各国家面积最大的多边形
  country_mainland <- country_geometry %>%

    st_cast(
      "POLYGON",
      warn = FALSE
    ) %>%

    mutate(
      Area = as.numeric(
        st_area(geometry)
      )
    ) %>%

    group_by(ISO3) %>%

    slice_max(
      order_by = Area,
      n = 1,
      with_ties = FALSE
    ) %>%

    ungroup()

  # 计算位于多边形内部的代表点
  country_centers <- st_point_on_surface(
    country_mainland
  )

  p_map <- p_map +

    geom_sf(
      data = country_centers,
      shape = 21,
      fill = "white",
      color = "#315F85",
      size = 1.1,
      stroke = 0.3,
      alpha = 1,
      show.legend = FALSE
    )
}


# ============================================================
# 16. 在 RStudio 中显示最终地图
# ============================================================

if (interactive()) print(p_map)


# ============================================================
# 17. 输出高质量论文图片
# ============================================================

# PDF：矢量格式
ggsave(

  device = grDevices::pdf,

  filename = file.path(
    outdir,
    "Figure_global_phage_distribution.pdf"
  ),

  plot = p_map,

  width = figure_width,

  height = figure_height,

  units = "mm",

  bg = "white"
)


# SVG：可编辑矢量格式
ggsave(

  filename = file.path(
    outdir,
    "Figure_global_phage_distribution.svg"
  ),

  plot = p_map,

  device = svglite::svglite,

  width = figure_width,

  height = figure_height,

  units = "mm",

  bg = "white"
)



# ============================================================
# 18. 保存软件版本及运行信息
# ============================================================

capture.output(
  sessionInfo(),
  file = file.path(
    outdir,
    "sessionInfo.txt"
  )
)

capture.output(
  sf::sf_extSoftVersion(),
  file = file.path(
    outdir,
    "spatial_software_versions.txt"
  )
)

cat("\n")
cat("========================================\n")
cat("Analysis completed successfully.\n")
cat("Output directory:", outdir, "\n")
cat("========================================\n")

# ============================================================
# 19. 新增蓝色冷色版本：复用暖色图的统计、色阶范围和布局。
# ============================================================
# 深色端与其他面板的 Defense 蓝色协调；低值使用浅蓝以区分无记录灰色。
map_colors_cool <- c(
  "#DBEAF3", "#B8D3E4", "#86B1CD",
  "#4F91B4", "#00688B", "#173E5C"
)
cool_fill_scale <- p_map$scales$get_scales("fill")$clone()
cool_fill_scale$palette <- scales::gradient_n_pal(map_colors_cool)
p_map_cool <- suppressMessages(p_map + cool_fill_scale)
if (interactive()) print(p_map_cool)

cool_outdir <- "Geographic_distribution_cool"
dir.create(cool_outdir, recursive = TRUE, showWarnings = FALSE)
for (ext in c("pdf", "svg", "png", "tiff")) {
  device <- switch(ext, pdf = grDevices::pdf, svg = svglite::svglite,
                   png = ragg::agg_png, tiff = ragg::agg_tiff)
  export_args <- list(
    filename = file.path(cool_outdir, paste0("Figure_global_phage_distribution_cool.", ext)),
    plot = p_map_cool, device = device,
    width = figure_width, height = figure_height, units = "mm",
    dpi = figure_dpi, bg = "white"
  )
  if (ext == "tiff") export_args$compression <- "lzw"
  do.call(ggsave, export_args)
}
writeLines(figure_caption, file.path(cool_outdir, "Figure_global_phage_distribution_caption.txt"))
