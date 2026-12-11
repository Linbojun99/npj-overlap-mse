# 14_figures.R — 正文图 1–6 与补充图 1–4（ggplot2）| Article Figs 1–6 and Supplementary Figs 1–4 (ggplot2)
#
# 需要 01–02、07（12 个配置）、08、09、11、12 与 13 的结果；本脚本只读取结果，不运行模型。
# Needs the results of steps 01–02, 07 (12 configurations), 08, 09, 11, 12 and 13; reads results only and runs no model.
# 版式：每个面板有完整外框与灰色标题条，图例在面板下方；分类色为深蓝、深红、赭黄、紫、绿，连续色用 ColorBrewer 色带。
# Style: each panel has a full frame and a grey strip naming it, and one legend sits below the panels; categories
# use navy, deep red, ochre, purple and green, and continuous scales use ColorBrewer palettes.
# 图 1a 的 EEZ 外框为可选项：设定 EEZ_SHP 指向 Marine Regions EEZ v12（0–360 经度版）并安装 sf。
# EEZ outlines in Fig. 1a are optional: set EEZ_SHP to the Marine Regions EEZ v12 shapefile (0–360 longitudes)
# and install sf. 地图上不画国与国之间的界线 | no line between States is drawn on a map. 图 2a 的陆地取自 maps 包 | the land of Fig. 2a comes from the maps package.
#   EEZ_SHP=/path/to/eez_v12_0_360.shp Rscript R/14_figures.R

source("R/00_settings.R")
suppressPackageStartupMessages({ library(ggplot2); library(patchwork); library(ggtext); library(grid) })

# ---- 0. 颜色、主题与图例 | colours, theme and legends ----
NAVY <- "#1F5673"; RED <- "#A31515"; OCHRE <- "#C98A00"; PURPLE <- "#6B4C8A"; GREEN <- "#2E7D4F"
STRIP <- "grey85"; BAND <- "grey95"
MP_LONG <- c("MP-A WCPFC TAC", "MP-B TAC for all five fleets", "MP-C TAC with deduction", "MP-D overlap effort limit")
MP <- c("MP-A", "MP-B", "MP-C", "MP-D")
MP_COL <- setNames(c(NAVY, RED, OCHRE, PURPLE), MP)
MP_SHAPE <- setNames(c(16, 15, 17, 18), MP)        # 圆、方、三角、菱形 | circle, square, triangle, diamond
SB <- "SB/SB<sub>F=0</sub>"                        # 标题条与轴标题按 Markdown 显示下标 | strips and axis titles render the subscript
FONT <- "Arial"

theme_paper <- theme_bw(base_size = 8, base_family = FONT) +
  theme(panel.grid = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.6),
        strip.background = element_rect(fill = STRIP, colour = "black", linewidth = 0.6),
        strip.text = element_markdown(face = "bold", size = 8.5, margin = margin(3.5, 2, 3.5, 2)),
        axis.text = element_text(colour = "black", size = 7.5),
        axis.title.x = element_markdown(size = 8.5, lineheight = 1.15), axis.title.y = element_markdown(size = 8.5, lineheight = 1.15),   # 两行标题的行距 | leading of two-line titles
        axis.ticks = element_line(colour = "black", linewidth = 0.4),
        legend.position = "none",
        plot.tag = element_text(face = "bold", size = 10),
        plot.margin = margin(3, 5, 3, 3))
# 每个面板的灰色标题条用单格分面画出：geom_blank 提供分面变量 lab = "x"，labeller 把它换成面板名称。
# Each panel's grey strip is a one-panel facet: geom_blank supplies the facet variable lab = "x", and the labeller
# turns it into the panel name.

# 底部图例用 grid 画，线、点与色块可放在同一行；先列出每张图的图例项，再在一个循环里画好。
# Bottom legends are drawn with grid so that lines, points and patches share one row; the keys of every figure
# are listed first and drawn in one loop.
key_mp <- list(list(label = "MP-A", col = NAVY, fill = NAVY, lty = 1, pch = 16), list(label = "MP-B", col = RED, fill = RED, lty = 1, pch = 15),
               list(label = "MP-C", col = OCHRE, fill = OCHRE, lty = 1, pch = 17), list(label = "MP-D", col = PURPLE, fill = PURPLE, lty = 1, pch = 18))
legend_keys <- list(
  Fig1 = list(list(label = "WCPFC", col = NAVY, lty = 1), list(label = "IATTC", col = RED, lty = 2),
              list(label = "Hooks", fill = PURPLE, rect = TRUE), list(label = "Albacore weight", fill = OCHRE, rect = TRUE),
              list(label = "Albacore number", fill = GREEN, rect = TRUE)),
  Fig2 = list(list(label = "HCR scalar", col = NAVY, lty = 1), list(label = "Control points of CMM 2025-01", col = "grey20", pch = 16),
              list(label = "Target reference point", col = "black", lty = 2, lwd = 1.1), list(label = "Implementation factor", fill = "white", rect = TRUE)),
  Fig3 = list(list(label = "MP-A", col = NAVY, lty = 1, lwd = 2.2), list(label = "MP-B", col = RED, lty = 1, lwd = 2.2),
              list(label = "Target reference point", col = "black", lty = 3, lwd = 1.5), list(label = "Quota", col = "black", lty = 2, lwd = 1.3)),
  FigS1 = list(list(label = "MP-C", col = OCHRE, lty = 1, lwd = 2.2), list(label = "MP-D", col = PURPLE, lty = 1, lwd = 2.2),
               list(label = "Target reference point", col = "black", lty = 3, lwd = 1.5), list(label = "Quota", col = "black", lty = 2, lwd = 1.3)),
  Fig5 = list(list(label = "Fixed shares, catch history reported accurately", col = "black", lty = 2, lwd = 1.4),
              list(label = "Fixed shares, catch history reported with error", col = NAVY, fill = NAVY, lty = 1, pch = 17),
              list(label = "Updated shares", col = RED, fill = RED, lty = 1, pch = 15)),
  MP = key_mp)                                       # 图 4、图 6、补充图 3–4 | Figs 4 and 6, Supplementary Figs 3–4
sym <- 0.30; gap <- 0.07; space <- 0.24              # 符号宽、符号与文字的间距、两项的间距（英寸）| symbol width and gaps (inches)
gp <- gpar(fontsize = 7.5, fontfamily = FONT)
# 文字宽度直接由字体度量算出（72 dpi 的字宽），不另开绘图设备：R 图形引擎按设备的内存地址缓存字高，
# 另开一个分辨率不同的设备，可能让之后的输出设备沿用错误的字高。
# Text widths come straight from the font metrics (widths at 72 dpi) without opening a graphics device: R's graphics
# engine caches character heights by the memory address of the device, so an extra device at another resolution
# could pass wrong heights on to the output device.
legends <- list()
for (fig in names(legend_keys)) {
  keys <- legend_keys[[fig]]
  labels <- character(length(keys))
  for (i in seq_along(keys)) labels[i] <- keys[[i]]$label
  text_w <- textshaping::text_width(labels, family = FONT, size = 7.5, res = 72) / 72   # 英寸 | inches
  x <- -(sum(sym + gap + text_w) + space * (length(keys) - 1)) / 2   # 整行置中 | centre the row
  y <- unit(0.5, "npc")
  grobs <- list()
  for (i in seq_along(keys)) {
    k <- keys[[i]]
    x0 <- unit(0.5, "npc") + unit(x, "in"); x1 <- unit(0.5, "npc") + unit(x + sym, "in"); xm <- unit(0.5, "npc") + unit(x + sym / 2, "in")
    if (!is.null(k$lty)) grobs[[length(grobs) + 1]] <- segmentsGrob(x0, y, x1, y, gp = gpar(col = k$col, lty = k$lty, lwd = if (is.null(k$lwd)) 1.8 else k$lwd, lineend = "butt"))
    if (!is.null(k$pch)) grobs[[length(grobs) + 1]] <- pointsGrob(xm, y, pch = k$pch, size = unit(5, "pt"), gp = gpar(col = k$col, fill = k$fill))
    if (!is.null(k$rect)) grobs[[length(grobs) + 1]] <- rectGrob(xm, y, width = unit(0.17, "in"), height = unit(0.115, "in"), gp = gpar(fill = k$fill, col = "black", lwd = 0.8))
    grobs[[length(grobs) + 1]] <- textGrob(k$label, x = unit(0.5, "npc") + unit(x + sym + gap, "in"), y = y, just = "left", gp = gp)
    x <- x + sym + gap + text_w[i] + space
  }
  legends[[fig]] <- wrap_elements(full = gTree(children = do.call(gList, grobs)))
}

# ================================================================ 图 1 | Figure 1
# a) 2015–2024 每个 5° 格的钩数与两个公约区边界；b、c) 重疊区份额；d) 五个船旗两组织数据的比值
# a) hooks per 5° cell in 2015–2024 with the two convention-area boundaries; b, c) overlap shares; d) ratios of the
#    two datasets for five flags
public <- read_csv(file.path(OUT, "02_overlap_share_by_year.csv"), show_col_types = FALSE)
flags <- read_csv(file.path(OUT, "02_flag_ratio_2015_2024.csv"), show_col_types = FALSE)
cells <- read_csv(file.path(OUT, "01_ll_long.csv"), col_select = c(rfmo, year, lat_sw, lon_sw, hooks), show_col_types = FALSE) |>
  filter(year >= 2015, year <= 2024) |> group_by(rfmo, lat_sw, lon_sw) |> summarise(hooks = sum(hooks), .groups = "drop") |>
  mutate(lon = lon_sw %% 360) |> select(rfmo, lat = lat_sw, lon, hooks) |>
  pivot_wider(names_from = rfmo, values_from = hooks, values_fill = 0) |> filter(WCPFC > 0 | IATTC > 0)
# 两个数据集都有的格分成两个三角形：左上 WCPFC，右下 IATTC | a cell in both datasets is split: WCPFC upper left, IATTC lower right
upper <- cbind(c(0, 0, 5), c(0, 5, 5)); lower <- cbind(c(0, 5, 5), c(0, 0, 5)); square <- cbind(c(0, 5, 5, 0), c(0, 0, 5, 5))
polygons <- list()
for (i in seq_len(nrow(cells))) {
  lat <- cells$lat[i]; lon <- cells$lon[i]; hw <- cells$WCPFC[i]; hi <- cells$IATTC[i]
  if (hw > 0 && hi > 0) {
    polygons[[length(polygons) + 1]] <- data.frame(id = paste0(i, "w"), x = lon + upper[, 1], y = lat + upper[, 2], hooks = hw / 1e6)
    polygons[[length(polygons) + 1]] <- data.frame(id = paste0(i, "i"), x = lon + lower[, 1], y = lat + lower[, 2], hooks = hi / 1e6)
  } else {
    polygons[[length(polygons) + 1]] <- data.frame(id = paste0(i, "s"), x = lon + square[, 1], y = lat + square[, 2], hooks = max(hw, hi) / 1e6)
  }
}
polygons <- bind_rows(polygons)
# EEZ 外框（可选）| EEZ outlines (optional)
outline <- NULL
eez_file <- Sys.getenv("EEZ_SHP", "")
if (nzchar(eez_file) && file.exists(eez_file) && requireNamespace("sf", quietly = TRUE)) {
  sf::sf_use_s2(FALSE)                               # 0–360 经度按平面坐标处理 | treat 0–360 longitudes as planar
  eez <- sf::st_read(eez_file, quiet = TRUE)
  box <- sapply(sf::st_geometry(eez), sf::st_bbox)
  eez <- eez[!(box["xmax", ] < 140 | box["xmin", ] > 290 | box["ymax", ] < -55 | box["ymin", ] > 5), ]   # 地图范围内 | within the map
  # 地图上不画国与国之间的界线：相邻的专属经济区合并成一个面，只画它的外缘。各面先简化到 0.01°，
  # 合并后外扩再内缩 0.05°，消去相邻两区之间的细缝；宽度小于 0.1° 的缺口与小岛的岸线随之消失
  # No line between States is drawn on a map: adjacent EEZs are merged into one area and only its outer limit is drawn.
  # The polygons are simplified to 0.01°, merged, and buffered out and back in by 0.05°, which closes the narrow gaps
  # between adjacent zones; gaps narrower than 0.1° and the coastlines of small islands go with them
  eez_area <- suppressWarnings(suppressMessages(sf::st_union(sf::st_make_valid(sf::st_simplify(sf::st_make_valid(sf::st_geometry(eez)), dTolerance = 0.01)))))
  eez_area <- suppressWarnings(suppressMessages(sf::st_buffer(sf::st_buffer(eez_area, 0.05), -0.05)))
  outline <- as.data.frame(sf::st_coordinates(sf::st_cast(eez_area, "MULTILINESTRING")))
  outline$piece <- interaction(outline[, setdiff(names(outline), c("X", "Y"))], drop = TRUE)              # 每段线一组 | one group per line piece
}
# 公约区边界：WCPFC 实线、IATTC 虚线，交集是重疊区 | convention-area boundaries: WCPFC solid, IATTC dashed; the intersection is the overlap area
RFMO_COL <- c(WCPFC = NAVY, IATTC = RED); RFMO_LTY <- c(WCPFC = "solid", IATTC = "dashed")
boundary <- rbind(data.frame(rfmo = "WCPFC", x = c(210, 210, 230, 230), y = c(0, -4, -4, -55)),
                  data.frame(rfmo = "IATTC", x = c(210, 210, 290), y = c(5, -50, -50)))
p1a <- ggplot() + geom_polygon(data = polygons, aes(x, y, group = id, fill = hooks))
if (!is.null(outline)) p1a <- p1a + geom_path(data = outline, aes(X, Y, group = piece), colour = "grey55", linewidth = 0.12)
p1a <- p1a +
  geom_path(data = boundary, aes(x, y, colour = rfmo, linetype = rfmo), linewidth = 0.85) +
  annotate("text", x = 220, y = -27, label = "Overlap\narea", fontface = "bold", size = 2.7, family = FONT, lineheight = 0.95) +
  scale_fill_distiller(palette = "Blues", direction = 1, trans = "sqrt", limits = c(0, NA), name = "Hooks (millions)",   # 平方根色标 | square-root scale
                       guide = guide_colourbar(barheight = unit(1.75, "in"), barwidth = unit(0.11, "in"), frame.colour = "black", ticks.colour = "black",
                                               title.position = "right", title.theme = element_text(angle = 90, size = 8.5, hjust = 0.5, family = FONT))) +
  scale_colour_manual(values = RFMO_COL, guide = "none") + scale_linetype_manual(values = RFMO_LTY, guide = "none") +
  scale_x_continuous(breaks = c(150, 180, 210, 240, 270), labels = c("150°E", "180°", "150°W", "120°W", "90°W"), expand = c(0, 0)) +
  scale_y_continuous(breaks = c(-50, -25, 0), labels = c("50°S", "25°S", "0°"), expand = c(0, 0)) +
  coord_fixed(xlim = c(140, 290), ylim = c(-55, 5)) + labs(x = NULL, y = NULL, tag = "a)") +
  geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = "Longline hooks, 2015–2024"))) +
  theme_paper + theme(legend.position = "right", legend.margin = margin(0, 0, 0, 2))
# b、c) 面积加权的重疊区份额 | b, c) area-weighted overlap shares
p1bc <- list()
for (j in 1:2) {
  d <- public |> filter(scheme == "area") |> mutate(value = 100 * .data[[c("share_hooks", "share_albmt")[j]]])
  p1bc[[j]] <- ggplot(d, aes(year, value, colour = rfmo, linetype = rfmo)) + geom_line(linewidth = 0.8) +
    scale_colour_manual(values = RFMO_COL) + scale_linetype_manual(values = RFMO_LTY) +
    scale_x_continuous(breaks = c(1990, 2000, 2010, 2020), limits = c(1990, 2024), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = "Year", y = "Overlap share (%)", tag = c("b)", "c)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = c("Hooks", "Albacore weight")[j]))) +
    theme_paper
}
# d) 十年在两个数据集中都有钩数的五个船旗：IATTC / WCPFC | d) five flags with hooks in both datasets in all ten years: IATTC / WCPFC
five <- c("Chinese Taipei", "French Polynesia", "China", "Korea", "Vanuatu")
QUANTITY <- c(hooks = "Hooks", alb_mt = "Albacore weight", alb_n = "Albacore number")
ratio <- flags |> filter(flag_label %in% five, !is.na(ratio)) |>
  mutate(row = match(flag_label, five), offset = c(hooks = -0.26, alb_mt = 0, alb_n = 0.26)[metric], quantity = factor(QUANTITY[metric], QUANTITY))
p1d <- ggplot(ratio) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = seq(1, 5, 2) - 0.46, ymax = seq(1, 5, 2) + 0.46, fill = BAND) +   # 交替底色只为对齐各行 | bands only align rows
  geom_rect(aes(xmin = pmin(1, ratio), xmax = pmax(1, ratio), ymin = row + offset - 0.13, ymax = row + offset + 0.13, fill = quantity), colour = "black", linewidth = 0.25) +
  geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.4) +
  scale_fill_manual(values = setNames(c(PURPLE, OCHRE, GREEN), QUANTITY)) +
  scale_x_continuous(breaks = seq(0.8, 1.8, 0.2), limits = c(0.8, 1.9), expand = c(0, 0)) +
  scale_y_reverse(breaks = 1:5, labels = five, limits = c(5.5, 0.5), expand = c(0, 0)) +
  labs(x = "Ratio of IATTC to WCPFC totals in the overlap area", y = NULL, tag = "d)") +
  geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = "Five flags, 2015–2024"))) +
  theme_paper + theme(axis.ticks.y = element_blank())
fig1 <- p1a / (p1bc[[1]] | p1bc[[2]]) / p1d / legends$Fig1 + plot_layout(heights = c(2.45, 1.5, 1.75, 0.16))
ggsave(file.path(FIG, "Fig1_public_data.png"), fig1, width = 7.2, height = 7.7, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "Fig1_public_data.pdf"), fig1, width = 7.2, height = 7.7, device = cairo_pdf, bg = "white")

# ================================================================ 图 2 | Figure 2
# a) 三个区域与五支船队的地图；b) 每年的闭环；c) 捕捞控制规则
# a) map of the three regions and the five fleets; b) annual closed loop; c) harvest control rule
#
# a) 的边界：WCPFC 公约区在南太平洋的东界沿 150°W 到 4°S、沿 4°S 到 130°W、再沿 130°W 向南；IATTC 公约区的西界为 150°W、
#    南界为 50°S；两者重疊的部分（4°S–50°S、150°W–130°W）是重疊区。R1 只属于 WCPFC 公约区：W 船队是 10°S 以南的渔业
#    （已通过的 MP 的适用范围），T 船队是赤道至 10°S 的 WCPFC 延绳钓渔业。R2 是重疊区（OW、OI 船队）。R3 只属于 IATTC 公约区
#    （E 船队）。模型的区域没有纬度结构：整个重疊区画为 R2，R1 与 R3 画到 50°S。
# Boundaries of panel a: the eastern boundary of the WCPFC Convention Area in the South Pacific runs along 150°W to 4°S,
#    along 4°S to 130°W and then south along 130°W; the IATTC Convention Area is bounded by 150°W in the west and 50°S in
#    the south; the part in both (4°S–50°S, 150°W–130°W) is the overlap area. R1 lies only in the WCPFC Convention Area:
#    fleet W is the fisheries south of 10°S (the area of application of the adopted MP) and fleet T the WCPFC longline
#    fishery between the equator and 10°S. R2 is the overlap area (fleets OW and OI). R3 lies only in the IATTC
#    Convention Area (fleet E). The regions of the model have no latitudinal structure: the whole overlap area is drawn
#    as R2, and R1 and R3 are drawn to 50°S.
FLEET_FILL <- c(W = PURPLE, T = GREEN, O = OCHRE, E = RED)   # 深蓝留给 c) 的曲线，同一张图内颜色不重复 | navy is kept for the curve of panel c, so no colour is used twice
areas <- rbind(data.frame(fleet = "W", x = c(140, 210, 210, 140), y = c(-10, -10, -50, -50)),               # 150°W 以西、10°S 以南 | west of 150°W, south of 10°S
               data.frame(fleet = "T", x = c(140, 210, 210, 140), y = c(0, 0, -10, -10)),                   # 150°W 以西、赤道至 10°S | west of 150°W, equator to 10°S
               data.frame(fleet = "O", x = c(210, 230, 230, 210), y = c(-4, -4, -50, -50)),                 # 重疊区 | the overlap area
               data.frame(fleet = "E", x = c(210, 290, 290, 230, 230, 210), y = c(0, 0, -50, -50, -4, -4))) # 重疊区以外的东太平洋 | EPO outside the overlap area
outlines <- rbind(data.frame(region = "R1", x = c(140, 210, 210, 140, 140), y = c(0, 0, -50, -50, 0)),
                  data.frame(region = "R2", x = c(210, 230, 230, 210, 210), y = c(-4, -4, -50, -50, -4)),
                  data.frame(region = "R3", x = c(210, 290, 290, 230, 230, 210, 210), y = c(0, 0, -50, -50, -4, -4, 0)))
# 陆地取自 maps 包的 world2（经度 0–360），只留地图范围内的多边形 | land from the world2 database of the maps package (longitudes 0–360), polygons within the map only
land <- map_data("world2")
in_map <- tapply(seq_len(nrow(land)), land$group, function(i) any(land$long[i] > 135 & land$long[i] < 295 & land$lat[i] > -60 & land$lat[i] < 10))
land <- land[land$group %in% names(in_map)[in_map], ]
region_names <- data.frame(x = c(193, 220, 258), y = c(-45, -44.3, -45), label = c("R1  WCPFC only", "R2\nOverlap area", "R3  EPO only"))
fleet_names <- data.frame(x = c(190, 172, 220, 255), y = c(-27, -5, -17, -27), label = c("Fleet W", "Fleet T", "Fleets\nOW and OI", "Fleet E"))
moves <- data.frame(x = c(203.5, 223.5), xend = c(216.5, 236.5), y = -33)                                   # 区域之间的鱼群移动 | movement between regions
tags_a <- data.frame(x = c(210, 230, 220, 186, 269), y = c(-29.3, -29.3, -8.2, -5, -27), label = c("S3", "S3", "S1", "S4", "S4"))   # 实施因子 | implementation factors
p2a <- ggplot() +
  geom_polygon(data = areas, aes(x, y, group = fleet, fill = fleet), alpha = 0.4) +
  geom_path(data = outlines, aes(x, y, group = region), linewidth = 0.55) +
  # W 与 T 船队的分界用细实线；虚线在本图只表示 c) 的目标参考点 | a thin solid line separates fleets W and T; in this figure a dashed line means the target reference point of panel c only
  annotate("segment", x = 140, xend = 210, y = -10, yend = -10, linewidth = 0.3) +
  # 陆地的边线与填色同色，国界线因此不显示 | the outline of the land has the colour of its fill, so no border between States shows
  geom_polygon(data = land, aes(long, lat, group = group), fill = "grey86", colour = "grey86", linewidth = 0.1) +
  geom_segment(data = moves, aes(x, y, xend = xend, yend = y), linewidth = 0.45, arrow = arrow(length = unit(1.6, "mm"), ends = "both", type = "closed")) +
  geom_text(data = region_names, aes(x, y, label = label), fontface = "bold", size = 3.0, family = FONT, lineheight = 0.95) +
  geom_text(data = fleet_names, aes(x, y, label = label), size = 2.65, family = FONT, lineheight = 0.95) +
  geom_label(data = tags_a, aes(x, y, label = label), fill = "white", colour = "black", fontface = "bold", size = 2.65, family = FONT,
             label.padding = unit(0.16, "lines"), label.r = unit(0, "lines"), linewidth = 0.3) +
  scale_fill_manual(values = FLEET_FILL) +
  scale_x_continuous(breaks = c(150, 180, 210, 230, 260), labels = c("150°E", "180°", "150°W", "130°W", "100°W"), expand = c(0, 0)) +
  scale_y_continuous(breaks = c(-50, -30, -10, -4, 0), labels = c("50°S", "30°S", "10°S", "4°S", "0°"), expand = c(0, 0)) +
  coord_fixed(xlim = c(140, 290), ylim = c(-55, 5)) + labs(x = NULL, y = NULL, tag = "a)") +
  geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = "Regions and fleets"))) +
  theme_paper
# b) 每年的闭环：四个方框与它们之间传递的量；S2 作用在上报渔获上 | b) the annual closed loop: four boxes and the quantities passed between them; S2 acts on the reported catch
cards <- data.frame(x = c(0.6, 6.5, 6.5, 0.6), y = c(3.2, 3.2, 0.6, 0.6), w = 2.9,
                    head = c("Operating model", "Observations", "Estimation method", "Management and fishing"),
                    body = c("Survival, recruitment and catch", "Reported catch and abundance indices", "Age-structured population update", "HCR, TAC, allocation, catch"))
band <- 0.42                                         # 方框顶部灰条的高度 | height of the grey band on top of each box
arrows <- data.frame(x = c(3.5, 7.95, 6.5, 2.05), y = c(3.7, 3.2, 1.1, 1.6), xend = c(6.5, 7.95, 3.5, 2.05), yend = c(3.7, 1.6, 1.1, 3.2))
notes <- data.frame(x = c(5, 8.1, 5, 2.2), y = c(3.47, 2.4, 0.85, 2.4), label = c("Catch and indices", "Reported catch\nand indices", "Estimated stock status", "Removals"), hjust = c(0.5, 0, 0.5, 0))
p2b <- ggplot() +
  geom_rect(data = cards, aes(xmin = x, xmax = x + w, ymin = y, ymax = y + 1), fill = "white", colour = "black", linewidth = 0.45) +
  geom_rect(data = cards, aes(xmin = x, xmax = x + w, ymin = y + 1 - band, ymax = y + 1), fill = STRIP, colour = "black", linewidth = 0.45) +
  geom_segment(data = cards, aes(x = x, xend = x + w, y = y + 1 - band, yend = y + 1 - band), linewidth = 0.8) +
  geom_text(data = cards, aes(x + w / 2, y + 1 - band / 2, label = head), fontface = "bold", size = 3.0, family = FONT) +
  geom_text(data = cards, aes(x + w / 2, y + (1 - band) / 2, label = body), size = 2.65, family = FONT) +
  geom_segment(data = arrows, aes(x, y, xend = xend, yend = yend), linewidth = 0.45, arrow = arrow(length = unit(1.8, "mm"), type = "closed")) +
  annotate("label", x = 5.0, y = 4.02, label = "S2", fill = "white", colour = "black", fontface = "bold", size = 2.65, family = FONT,
           label.padding = unit(0.16, "lines"), label.r = unit(0, "lines"), linewidth = 0.3) +
  geom_text(data = notes, aes(x, y, label = label, hjust = hjust), size = 2.65, family = FONT, lineheight = 0.95) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.4, 4.4), expand = FALSE) + labs(tag = "b)") + theme_void() +
  theme(plot.tag = element_text(face = "bold", size = 10, family = FONT))
# HCR（CMM 2025-01）：0.37 以下 0.20；0.37–0.94 曲率 10 的指数段；0.94–1.29 为 1.09；1.59 时 1.29
# HCR (CMM 2025-01): 0.20 below 0.37; exponential section with curvature 10 from 0.37 to 0.94; 1.09 from 0.94 to 1.29; 1.29 at 1.59
curve <- data.frame(status = seq(0, 2, length.out = 801))
curve$scalar <- ifelse(curve$status < 0.37, 0.20,
                ifelse(curve$status < 0.94, 0.20 + 0.89 * (1 - exp(-10 * (curve$status - 0.37))) / (1 - exp(-5.7)),
                ifelse(curve$status <= 1.29, 1.09,
                ifelse(curve$status < 1.59, 1.09 + 0.20 * (curve$status - 1.29) / 0.30, 1.29))))
control <- data.frame(status = c(0.37, 0.94, 1.29, 1.59), scalar = c(0.20, 1.09, 1.09, 1.29))
p2c <- ggplot(curve, aes(status, scalar)) + geom_vline(xintercept = 0.96, linetype = "dashed", linewidth = 0.4) +
  geom_line(colour = NAVY, linewidth = 0.85) + geom_point(data = control, colour = "grey20", size = 1.9) +
  scale_x_continuous(limits = c(0, 2), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 1.45), expand = c(0, 0)) +
  labs(x = "Relative stock status", y = "HCR scalar", tag = "c)") +
  geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = "Harvest control rule"))) +
  theme_paper
fig2 <- p2a / p2b / (plot_spacer() | p2c | plot_spacer()) / legends$Fig2 + plot_layout(heights = c(3.0, 2.4, 1.5, 0.16)) &
  theme(plot.background = element_rect(fill = "white", colour = NA))
fig2[[3]] <- fig2[[3]] + plot_layout(widths = c(0.55, 1, 0.55))   # HCR 面板置中 | centre the HCR panel
ggsave(file.path(FIG, "Fig2_design.png"), fig2, width = 7.2, height = 7.8, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "Fig2_design.pdf"), fig2, width = 7.2, height = 7.8, device = cairo_pdf, bg = "white")

# ================================================================ 图 3 与补充图 1 | Figure 3 and Supplementary Figure 1
# 情景 C07（全部因子关闭）第 1 个重复：SB/SB_F=0 与目标参考点，W、OW 船队的渔获与配额；该情景是确定性的
# Replicate 1 of scenario C07 (all factors off): SB/SB_F=0 with the target reference point, and catch and quota of
# fleets W and OW; the scenario is deterministic
traj <- read_csv(file.path(OUT, "07_reference", "first_replicate_trajectories.csv"), show_col_types = FALSE) |> filter(case_id == "C07")
for (fig in c("Fig3", "FigS1")) {
  idx <- if (fig == "Fig3") 1:2 else 3:4             # 图 3：MP-A、MP-B；补充图 1：MP-C、MP-D | Fig. 3: MP-A, MP-B; Supp. Fig. 1: MP-C, MP-D
  panels <- list()
  for (i in idx) {
    d <- traj |> filter(mp == MP_LONG[i]) |> arrange(year)
    xlab <- if (i == idx[2]) "Projection year" else NULL                  # 只有下一行写 x 轴标题 | x title on the lower row only
    k <- (match(i, idx) - 1) * 3                                          # 该行第一个面板之前的面板数 | panels before this row
    panels[[k + 1]] <- ggplot(d, aes(year)) + geom_line(aes(y = 100 * target_D), linetype = "dotted", linewidth = 0.7) +
      geom_line(aes(y = 100 * D), colour = MP_COL[[i]], linewidth = 1) +
      scale_x_continuous(breaks = c(1, 5, 10, 15, 20), limits = c(1, 20), expand = c(0, 0)) +
      scale_y_continuous(limits = c(40.2, 46), expand = c(0, 0)) +
      labs(x = xlab, y = paste0(SB, " (%)"), tag = paste0(letters[k + 1], ")")) +
      geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = paste0(MP[i], ", ", SB)))) +
      theme_paper
    for (j in 1:2) {
      fleet <- c("W", "OW")[j]
      # 实线 = 渔获，虚线阶梯 = 配额，都以历史期最后一年总渔获的百分比表示 | solid = catch, dashed steps = quota, % of the total catch in the final year of the history
      panels[[k + 1 + j]] <- ggplot(d, aes(year)) +
        geom_line(aes(y = 100 * .data[[paste0("C_", fleet)]] / last_total_catch), colour = MP_COL[[i]], linewidth = 1) +
        geom_step(aes(y = 100 * .data[[paste0("attempted_TAC_", fleet)]] / last_total_catch), linetype = "dashed", linewidth = 0.6) +
        scale_x_continuous(breaks = c(1, 5, 10, 15, 20), limits = c(1, 20), expand = c(0, 0)) +
        scale_y_continuous(limits = c(0, c(90, 12)[j]), expand = c(0, 0)) +
        labs(x = xlab, y = if (j == 1) "% of the total catch in<br>the final year of the history" else NULL, tag = paste0(letters[k + 1 + j], ")")) +
        geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = paste0(MP[i], ", fleet ", fleet)))) +
        theme_paper
    }
  }
  figure <- wrap_plots(panels, ncol = 3) / legends[[fig]] + plot_layout(heights = c(1, 0.045))
  name <- if (fig == "Fig3") "Fig3_reference" else "FigS1_reference_CD"
  ggsave(file.path(FIG, paste0(name, ".png")), figure, width = 7.2, height = 5.0, dpi = 450, device = ragg::agg_png, bg = "white")
  ggsave(file.path(FIG, paste0(name, ".pdf")), figure, width = 7.2, height = 5.0, device = cairo_pdf, bg = "white")
}

# ================================================================ 图 4 | Figure 4
# 参考配置下实施因子对 SB/SB_F=0 与渔获的效应（08），含随机误差（12）
# effects of the implementation factors in the reference case (step 08), with the random error of step 12
marg <- read_csv(file.path(OUT, "08_analysis", "marginal.csv"), show_col_types = FALSE) |> filter(config_id == "reference") |>
  select(mp, contrast, metric, estimate, mcse)
random_error <- read_csv(file.path(OUT, "12_random_error", "effects.csv"), show_col_types = FALSE) |> filter(level == "random_error") |>
  transmute(mp, contrast = "random_error", metric, estimate, mcse)
factor_rows <- c("S1+" = "S1 Choice of applicable measures", "S2-" = "S2 Under-reporting", "S2+" = "S2 Over-reporting", "random_error" = "S2 Random error",
                 "S3+" = "S3 Time-varying movement", "S4E" = "S4 Catch outside the MP\n(fleet E capacity +3% per year)",
                 "S4T" = "S4 Catch outside the MP\n(fleet T capacity +3% per year)")
effects4 <- bind_rows(marg, random_error) |> filter(contrast %in% names(factor_rows), metric %in% c("mean_D", "relative_catch")) |>
  mutate(row = match(contrast, names(factor_rows)), mp = MP[match(mp, MP_LONG)], estimate = 100 * estimate, mcse = 100 * mcse)
p4 <- list()
for (j in 1:2) {
  df <- filter(effects4, metric == c("mean_D", "relative_catch")[j])
  df$y <- df$row + (as.integer(factor(df$mp, MP)) - 2.5) * 0.19       # 一行内四个 MP 上下错开 | the four MPs offset within a row
  # 由零到符号的线段、符号与 ±1.96 MCSE | a line from zero to the symbol, the symbol and ±1.96 MCSE
  p4[[j]] <- ggplot(df) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = seq(1, 7, 2) - 0.46, ymax = seq(1, 7, 2) + 0.46, fill = BAND) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
    geom_segment(aes(x = 0, xend = estimate, y = y, yend = y, colour = mp), linewidth = 0.75, lineend = "butt") +
    geom_errorbar(aes(xmin = estimate - 1.96 * mcse, xmax = estimate + 1.96 * mcse, y = y, colour = mp), orientation = "y", width = 0.08, linewidth = 0.4) +
    geom_point(aes(estimate, y, colour = mp, shape = mp), size = 1.7) +
    scale_colour_manual(values = MP_COL) + scale_shape_manual(values = MP_SHAPE) +
    scale_y_reverse(breaks = 1:7, labels = if (j == 1) factor_rows else NULL, limits = c(7.5, 0.5), expand = c(0, 0)) +
    labs(x = c("Change (percentage points)", "Change (% of the total catch in<br>the final year of the history)")[j], y = NULL, tag = c("a)", "b)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = c(SB, "Catch")[j]))) +
    theme_paper + theme(axis.ticks.y = element_blank())
}
fig4 <- (p4[[1]] | p4[[2]]) / legends$MP + plot_layout(heights = c(1, 0.05))
ggsave(file.path(FIG, "Fig4_factor_effects.png"), fig4, width = 7.2, height = 4.9, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "Fig4_factor_effects.pdf"), fig4, width = 7.2, height = 4.9, device = cairo_pdf, bg = "white")
write_csv(effects4 |> transmute(panel = ifelse(metric == "mean_D", "a", "b"), factor = contrast, mp, estimate, mcse), file.path(FIG, "Fig4_factor_effects_data.csv"))

# ================================================================ 图 5 | Figure 5
# 上报误差与分配规则（13），S1、S3、S4 都关：TAC 的两种范围（上排 W、OW 船队；下排五支船队的 TAC）
# × 三种分配规则 × 四个上报水平。红色方块 = 按上报渔获更新的份额；蓝色三角 = 固定份额，渔获历史含上报误差；
# 虚线 = 固定份额，渔获历史准确上报（四个上报水平之间相差不到 0.02，不画符号）。前两种规则画连线、±1.96 MCSE 与符号。
# 每排的名称写在该排最右面板右侧的标题条上（同 facet_grid 的右侧标题条）。
# Reporting error and the allocation rules (step 13) with S1, S3 and S4 off: two scopes of the TAC (top row,
# fleets W and OW; bottom row, TAC for all five fleets) × three rules × four reporting levels. Red squares =
# shares updated from reported catch; navy triangles = fixed shares, catch history reported with error; dashed
# line = fixed shares, catch history reported accurately (the four levels differ by less than 0.02, so it carries
# no symbols). The first two rules are drawn with a line, ±1.96 MCSE and symbols. The name of each row is on a
# strip to the right of its last panel, as the right-hand strips of facet_grid.
levels5 <- read_csv(file.path(OUT, "13_allocation_rules", "levels_other_factors_off.csv"), show_col_types = FALSE)
level_names <- c(under_reporting = "Under", accurate = "Accurate", random_error = "Random error", over_reporting = "Over")   # x 轴顺序 | x-axis order
level_axis <- scale_x_continuous(breaks = 1:4, labels = level_names, limits = c(0.5, 4.5), expand = c(0, 0))
RULE_COL <- c(updated = RED, fixed_error = NAVY, fixed_accurate = "black")
RULE_SHAPE <- c(updated = 15, fixed_error = 17)
scopes5 <- c(A = "TAC for fleets W and OW", B = "TAC for all five fleets")                   # 两排 | the two rows
metrics5 <- c("mean_D", "relative_catch", "uncaught_quota_ratio")                                  # 三列 | the three columns
titles5 <- c(SB, "Catch", "Uncaught part of the TAC")
ylabs5 <- c(paste0(SB, " (%)"), "% of the total catch in<br>the final year of the history", "% of the TAC")
p5 <- list()
for (i in 1:2) {
  for (j in 1:3) {
    d <- levels5 |> filter(scope == names(scopes5)[i], metric == metrics5[j]) |>
      transmute(rule, x = match(level, names(level_names)), value = 100 * mean, se = 100 * mcse) |> arrange(rule, x)
    span <- diff(range(d$value))
    marked <- filter(d, rule != "fixed_accurate")                      # 画符号的两种规则 | the two rules drawn with symbols
    p <- ggplot(d, aes(x, value, colour = rule)) +
      geom_line(data = filter(d, rule == "fixed_accurate"), linetype = "dashed", linewidth = 0.6) +
      geom_line(data = marked, linewidth = 0.75) +
      geom_errorbar(data = marked, aes(ymin = value - 1.96 * se, ymax = value + 1.96 * se), width = 0.08, linewidth = 0.4) +
      geom_point(data = filter(d, rule == "updated"), aes(shape = rule), size = 2.3) + geom_point(data = filter(d, rule == "fixed_error"), aes(shape = rule), size = 2.2) +
      scale_colour_manual(values = RULE_COL) + scale_shape_manual(values = RULE_SHAPE) + level_axis +
      scale_y_continuous(limits = c(min(d$value) - 0.12 * span, max(d$value) + 0.12 * span), expand = c(0, 0)) +
      labs(x = if (i == 2) "Reporting of overlap catch" else NULL, y = ylabs5[j], tag = paste0(letters[3 * (i - 1) + j], ")"))
    # 标题条：前两列只有面板名称；第三列另在右侧加该排的名称
    # strips: the panel name in the first two columns; the third column adds the name of the row on the right
    if (j < 3) p <- p + geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = titles5[j])))
    if (j == 3) p <- p + geom_blank(data = data.frame(lab = "x", row = "y"), inherit.aes = FALSE) +
      facet_grid(row ~ lab, labeller = labeller(lab = as_labeller(c(x = titles5[j])), row = as_labeller(c(y = scopes5[[i]]))))
    # 刻度文字倾斜，四个上报水平排在同一行 | slanted tick labels, so that the four reporting levels sit in one row
    p5[[3 * (i - 1) + j]] <- p + theme_paper + theme(axis.text.x = element_text(angle = 30, hjust = 1, vjust = 1))
  }
}
fig5 <- (p5[[1]] | p5[[2]] | p5[[3]]) / (p5[[4]] | p5[[5]] | p5[[6]]) / legends$Fig5 + plot_layout(heights = c(1, 1, 0.07))
ggsave(file.path(FIG, "Fig5_reporting.png"), fig5, width = 7.2, height = 5.9, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "Fig5_reporting.pdf"), fig5, width = 7.2, height = 5.9, device = cairo_pdf, bg = "white")
fig5_data <- levels5 |> transmute(scope = scopes5[scope], rule, level, metric, percent = 100 * mean, mcse = 100 * mcse)
write_csv(fig5_data, file.path(FIG, "Fig5_reporting_data.csv"))

# ================================================================ 图 6 | Figure 6
# MP 范围外的渔获（S4 的全部水平，11）：E 船队（重疊区以外的东太）与 T 船队（赤道至 10°S 的中西太延绳钓），
# 容量每年 −3% 或 +3%，相对两支船队容量都不变
# Catch outside the scope of the MP (all levels of S4, step 11): fleet E (EPO outside the overlap area) and fleet T
# (WCPFC longline fishery between the equator and 10°S), capacity −3% or +3% per year, against constant capacity of
# both fleets
ext_rows <- data.frame(E_level = c(-1, 1, 0, 0, -1, 1), T_level = c(0, 0, -1, 1, -1, 1),
                       label = c("Fleet E, −3% per year", "Fleet E, +3% per year", "Fleet T, −3% per year", "Fleet T, +3% per year",
                                 "Both fleets, −3% per year", "Both fleets, +3% per year"))
ext_rows$row <- seq_len(nrow(ext_rows))
ext <- read_csv(file.path(OUT, "11_external_catch", "reference", "marginal_effects.csv"), show_col_types = FALSE) |> inner_join(ext_rows, by = c("E_level", "T_level")) |>
  mutate(estimate = 100 * effect, mcse = 100 * mcse)
p6 <- list()
for (j in 1:3) {
  df <- filter(ext, metric == c("mean_D", "relative_catch_MP_fleets", "relative_catch")[j])
  df$y <- df$row + (as.integer(factor(df$mp, MP)) - 2.5) * 0.19
  p6[[j]] <- ggplot(df) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = seq(1, 6, 2) - 0.46, ymax = seq(1, 6, 2) + 0.46, fill = BAND) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
    geom_segment(aes(x = 0, xend = estimate, y = y, yend = y, colour = mp), linewidth = 0.75, lineend = "butt") +
    geom_errorbar(aes(xmin = estimate - 1.96 * mcse, xmax = estimate + 1.96 * mcse, y = y, colour = mp), orientation = "y", width = 0.08, linewidth = 0.4) +
    geom_point(aes(estimate, y, colour = mp, shape = mp), size = 1.7) +
    scale_colour_manual(values = MP_COL) + scale_shape_manual(values = MP_SHAPE) +
    scale_y_reverse(breaks = 1:6, labels = if (j == 1) ext_rows$label else NULL, limits = c(6.5, 0.5), expand = c(0, 0)) +
    labs(x = c("Change<br>(percentage points)", "Change (% of the total catch in<br>the final year of the history)", "Change (% of the total catch in<br>the final year of the history)")[j], y = NULL,
         tag = c("a)", "b)", "c)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) +
    facet_wrap(~lab, labeller = as_labeller(c(x = c(SB, "Catch of fleets W and OW", "Total catch")[j]))) +
    theme_paper + theme(axis.ticks.y = element_blank())
}
fig6 <- (p6[[1]] | p6[[2]] | p6[[3]]) / legends$MP + plot_layout(heights = c(1, 0.055))
ggsave(file.path(FIG, "Fig6_external_catch.png"), fig6, width = 7.2, height = 4.1, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "Fig6_external_catch.pdf"), fig6, width = 7.2, height = 4.1, device = cairo_pdf, bg = "white")
write_csv(ext |> filter(metric %in% c("mean_D", "relative_catch_MP_fleets", "relative_catch")) |> transmute(metric, level = label, mp, estimate, mcse),
          file.path(FIG, "Fig6_external_catch_data.csv"))

# ================================================================ 补充图 2 | Supplementary Figure 2
# 参考配置的全部 36 个情景，相对同一 MP 下全部因子关闭的情景之差（配对，300 个重复的均值）
# All 36 scenarios of the reference case as differences from the scenario with all factors off under the same MP (paired, mean of 300 replicates)
paired <- read_csv(file.path(OUT, "08_analysis", "paired.csv"), show_col_types = FALSE)
REPORTING <- c("-1" = "under-reporting", "0" = "accurate", "1" = "over-reporting")
GROWTH <- c(off = "off", E = "fleet E", T = "fleet T")                    # S4 的三个水平，也是行的顺序 | the three levels of S4, also the order of the rows
scen <- paired |> filter(config_id == "reference", metric %in% c("mean_D", "relative_catch")) |>
  mutate(mp = factor(MP[match(mp, MP_LONG)], MP), estimate = 100 * estimate, S4 = factor(S4, names(GROWTH)))
case_order <- scen |> distinct(case_id, S1, S2, S3, S4) |> arrange(S3, S4, S2, S1) |>
  mutate(label = paste0("S1 ", ifelse(S1 == 1, "on", "off"), ", S2 ", REPORTING[as.character(S2)], ", S3 ", ifelse(S3 == 1, "on", "off"),
                        ", S4 ", GROWTH[as.character(S4)]),
         row = row_number())
stopifnot(nrow(case_order) == 36)
scen <- scen |> inner_join(select(case_order, case_id, row, label), by = "case_id")
pS2 <- list()
for (j in 1:2) {
  d <- filter(scen, metric == c("mean_D", "relative_catch")[j])
  lim <- max(abs(d$estimate))                        # 两个面板各自对称的色标 | a symmetric colour scale for each panel
  pS2[[j]] <- ggplot(d, aes(mp, row, fill = estimate)) + geom_tile() +
    scale_fill_distiller(palette = "RdBu", direction = 1, limits = c(-lim, lim), name = c("Change\n(percentage points)", "Change (% of the total catch in\nthe final year of the history)")[j],
                         guide = guide_colourbar(barwidth = unit(1.7, "in"), barheight = unit(0.09, "in"), title.position = "bottom", frame.colour = "black",
                                                 ticks.colour = "black", title.theme = element_text(size = 8.5, hjust = 0.5, family = FONT))) +
    scale_x_discrete(expand = c(0, 0)) + scale_y_reverse(breaks = case_order$row, labels = if (j == 1) case_order$label else NULL, expand = c(0, 0)) +
    labs(x = NULL, y = NULL, tag = c("a)", "b)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = c(SB, "Catch")[j]))) +
    theme_paper + theme(legend.position = "bottom", axis.ticks.y = element_blank(), legend.margin = margin(0, 0, 0, 0))
}
figS2 <- pS2[[1]] | pS2[[2]]
ggsave(file.path(FIG, "FigS2_all_scenarios.png"), figS2, width = 7.2, height = 8.6, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "FigS2_all_scenarios.pdf"), figS2, width = 7.2, height = 8.6, device = cairo_pdf, bg = "white")

# ================================================================ 补充图 3 | Supplementary Figure 3
# 三个重叠区过程同时开启的情景（S1 开、多报、S3 开、S4 关，C34）在 12 个配置中相对 C07 的效应；前 6 行为参考配置与生物学配置
# The three overlap-area processes together (S1 on, over-reporting, S3 on, S4 off; C34) against C07 in the 12 configurations; the first
# six rows are the reference case and the biological configurations
config_rows <- c(reference = "Reference case", adult_M_0.24 = "Adult M = 0.24 per year", adult_M_0.36 = "Adult M = 0.36 per year",
                 adult_M_0.54 = "Adult M = 0.54 per year", steepness_0.65 = "Steepness h = 0.65", steepness_0.95 = "Steepness h = 0.95",
                 connectivity_0.5 = "Connectivity × 0.5", connectivity_2 = "Connectivity × 2", selectivity_2.5 = "Selectivity a50 = 2.5",
                 selectivity_4.5 = "Selectivity a50 = 4.5", errors = "Errors in history\nand projection",
                 movement_information = "Movement information\nin estimation")
combined <- paired |> filter(S1 == 1, S2 == 1, S3 == 1, S4 == "off", metric %in% c("mean_D", "relative_catch")) |>
  mutate(row = match(config_id, names(config_rows)), mp = MP[match(mp, MP_LONG)], estimate = 100 * estimate, mcse = 100 * mcse)
pS3 <- list()
for (j in 1:2) {
  df <- filter(combined, metric == c("mean_D", "relative_catch")[j])
  df$y <- df$row + (as.integer(factor(df$mp, MP)) - 2.5) * 0.17
  pS3[[j]] <- ggplot(df) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = seq(1, 12, 2) - 0.46, ymax = seq(1, 12, 2) + 0.46, fill = BAND) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
    geom_hline(yintercept = 6.5, linewidth = 0.4) +    # 生物学配置与其他配置之间 | between the biological and the other configurations
    geom_segment(aes(x = 0, xend = estimate, y = y, yend = y, colour = mp), linewidth = 0.75, lineend = "butt") +
    geom_errorbar(aes(xmin = estimate - 1.96 * mcse, xmax = estimate + 1.96 * mcse, y = y, colour = mp), orientation = "y", width = 0.08, linewidth = 0.4) +
    geom_point(aes(estimate, y, colour = mp, shape = mp), size = 1.7) +
    scale_colour_manual(values = MP_COL) + scale_shape_manual(values = MP_SHAPE) +
    scale_y_reverse(breaks = 1:12, labels = if (j == 1) config_rows else NULL, limits = c(12.5, 0.5), expand = c(0, 0)) +
    labs(x = c("Change (percentage points)", "Change (% of the total catch in<br>the final year of the history)")[j], y = NULL, tag = c("a)", "b)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) + facet_wrap(~lab, labeller = as_labeller(c(x = c(SB, "Catch")[j]))) +
    theme_paper + theme(axis.ticks.y = element_blank())
}
figS3 <- (pS3[[1]] | pS3[[2]]) / legends$MP + plot_layout(heights = c(1, 0.035))
ggsave(file.path(FIG, "FigS3_configurations.png"), figS3, width = 7.2, height = 6.4, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "FigS3_configurations.pdf"), figS3, width = 7.2, height = 6.4, device = cairo_pdf, bg = "white")

# ================================================================ 补充图 4 | Supplementary Figure 4
# S3 开时，估计方法得到实际移动减去使用平均移动（对 S1、S2、S4 在重复内平均）
# With S3 on, the estimation method given the realized movement minus mean movement (averaged over S1, S2 and S4 within replicate)
info <- read_csv(file.path(OUT, "08_analysis", "information.csv"), show_col_types = FALSE) |> filter(S3 == 1) |>
  mutate(mp = MP[match(mp, MP_LONG)], row = match(mp, MP), estimate = 100 * estimate, mcse = 100 * mcse)
pS4 <- list()
for (j in 1:2) {
  df <- filter(info, metric == c("mean_D", "estimation_rmse_fixed")[j])
  df$y <- df$row                                     # 每行一个 MP | one MP per row
  pS4[[j]] <- ggplot(df) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = seq(1, 4, 2) - 0.46, ymax = seq(1, 4, 2) + 0.46, fill = BAND) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
    geom_segment(aes(x = 0, xend = estimate, y = y, yend = y, colour = mp), linewidth = 0.75, lineend = "butt") +
    geom_errorbar(aes(xmin = estimate - 1.96 * mcse, xmax = estimate + 1.96 * mcse, y = y, colour = mp), orientation = "y", width = 0.08, linewidth = 0.4) +
    geom_point(aes(estimate, y, colour = mp, shape = mp), size = 1.7) +
    scale_colour_manual(values = MP_COL) + scale_shape_manual(values = MP_SHAPE) +
    scale_y_reverse(breaks = 1:4, labels = MP, limits = c(4.5, 0.5), expand = c(0, 0)) +
    labs(x = "Change (percentage points)", y = NULL, tag = c("a)", "b)")[j]) +
    geom_blank(data = data.frame(lab = "x"), inherit.aes = FALSE) +
    facet_wrap(~lab, labeller = as_labeller(c(x = c(SB, paste0("Error of estimated ", SB))[j]))) +
    theme_paper + theme(axis.ticks.y = element_blank())
}
figS4 <- (pS4[[1]] | pS4[[2]]) / legends$MP + plot_layout(heights = c(1, 0.09))
ggsave(file.path(FIG, "FigS4_movement_information.png"), figS4, width = 7.2, height = 2.9, dpi = 450, device = ragg::agg_png, bg = "white")
ggsave(file.path(FIG, "FigS4_movement_information.pdf"), figS4, width = 7.2, height = 2.9, device = cairo_pdf, bg = "white")
cat("14 done:", FIG, "\n")
