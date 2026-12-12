# 08_effects.R — 配对效应、边际效应、补充表 6、9 与 16，以及正文中的数字（图 4、5，补充图 2–4，补充表 6–10、16、17）
# 08_effects.R — paired effects, marginal effects, Supplementary Tables 6, 9 and 16, and the numbers quoted in the
#                Article (Figs 4 and 5, Supplementary Figs 2–4, Supplementary Tables 6–10, 16 and 17)
#
# 需要 07 对 12 个配置各运行一次（N_REP 相同）| needs step 07 run once for each of the 12 configurations (same N_REP)
# 配对：同一 MP、同一重复内比较（随机数相同）；效应先在重复内平均，再跨重复求均值与 MCSE。
# Pairing: compare within the same MP and replicate (same random numbers); average within replicate,
# then take the mean and Monte Carlo standard error (MCSE) across replicates.

source("R/00_settings.R")
FACTORS <- c("S1", "S2", "S3", "S4")
dest <- file.path(OUT, "08_analysis"); dir.create(dest, showWarnings = FALSE)

# ---- 1. 读入 12 个配置 | read the 12 configurations ----
metrics_all <- list()
for (cid in CONFIGS$config_id) {
  f <- file.path(OUT, paste0("07_", cid), "replicate_metrics.csv.gz")
  if (!file.exists(f)) stop("先运行 07 | run step 07 first: CONFIG=", cid)
  x <- read.csv(gzfile(f)); x$config_id <- cid
  metrics_all[[cid]] <- x
}
all_metrics <- bind_rows(metrics_all)
cat("replicates per configuration:", max(all_metrics$rep), "| trajectories:", nrow(all_metrics), "\n")

# ---- 2. 绝对水平：每个配置 × 情景 × MP 的均值（补充表 7、9、10，图 5）----
# ---- 2. absolute levels per configuration × scenario × MP (Supplementary Tables 7, 9 and 10, Fig. 5) ----
num <- setdiff(names(all_metrics)[sapply(all_metrics, is.numeric)], c("rep", FACTORS, "E_level", "T_level"))
absolute <- all_metrics |>
  pivot_longer(all_of(num), names_to = "metric", values_to = "value") |>
  group_by(config_id, case_id, mp, S1, S2, S3, S4, metric) |>
  # 未受配额约束的船队没有配额指标（NA），跳过 | fleets without a quota have no quota metrics (NA); skip them
  summarise(estimate = mean(value, na.rm = TRUE), n_rep = sum(!is.na(value)),
            mcse = sd(value, na.rm = TRUE) / sqrt(sum(!is.na(value))), .groups = "drop")

# ---- 3. 相对情景 C07（S1–S4 全关）的配对效应（补充图 2、3，补充表 17）----
# ---- 3. paired effects against C07 (Supplementary Figs 2 and 3, Supplementary Table 17) ----
# outside_W_fraction 是 OI 与 E 船队占总渔获的比例，不含 T 船队 | outside_W_fraction is the share of fleets OI and E in
# total catch, without fleet T
outcomes <- c("mean_D", "D_overlap", "relative_catch", "mae_target", "outside_W_fraction")
paired <- list()
for (o in outcomes) {
  ref <- all_metrics[all_metrics$case_id == "C07", c("config_id", "mp", "rep", o)]
  names(ref)[4] <- "ref"
  z <- left_join(all_metrics[c("config_id", "case_id", "mp", "rep", FACTORS, o)], ref, by = c("config_id", "mp", "rep"))
  z$delta <- z[[o]] - z$ref
  paired[[o]] <- z |> group_by(config_id, case_id, mp, S1, S2, S3, S4) |>
    summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(metric = o)
}
paired <- bind_rows(paired)

# ---- 4. 边际效应：因子的某一水平 vs 基准水平，其他因子固定，在重复内对其他因子平均（图 4，补充表 8、16）----
# ---- 4. marginal effects: a level of a factor vs its baseline level with the others fixed, averaged over the others
#         within replicate (Fig. 4, Supplementary Tables 8 and 16) ----
# S1、S3：开 vs 关；S2：少报或多报 vs 准确上报；S4：E 或 T 船队容量增长 vs 两支船队容量不变
# S1 and S3: on vs off; S2: under- or over-reporting vs accurate reporting; S4: growth in the capacity of fleet E or of
# fleet T vs constant capacity of both fleets
contrast_levels <- data.frame(contrast = c("S1+", "S2-", "S2+", "S3+", "S4E", "S4T"), factor = c("S1", "S2", "S2", "S3", "S4", "S4"),
                        level = c("1", "-1", "1", "1", "E", "T"), base = c("0", "0", "0", "0", "off", "off"))
marginal <- list()
for (i in seq_len(nrow(contrast_levels))) for (o in c("mean_D", "D_overlap", "relative_catch", "mae_target")) {
  f <- contrast_levels$factor[i]
  keys <- c("config_id", "mp", "rep", setdiff(FACTORS, f))
  base <- all_metrics[all_metrics[[f]] == contrast_levels$base[i], c(keys, o)]; names(base)[ncol(base)] <- "base"
  z <- inner_join(all_metrics[all_metrics[[f]] == contrast_levels$level[i], c(keys, o)], base, by = keys)
  z$delta <- z[[o]] - z$base
  marginal[[paste(contrast_levels$contrast[i], o)]] <- z |>
    group_by(config_id, mp, rep) |> summarise(delta = mean(delta), .groups = "drop") |>   # 重复内 | within replicate
    group_by(config_id, mp) |>
    summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(contrast = contrast_levels$contrast[i], metric = o)
}
marginal <- bind_rows(marginal)

# ---- 5. 估计方法得到真实移动信息时的变化（补充图 4）| change when the EM receives realized movement (Supplementary Fig. 4) ----
info_metrics <- c("mean_D", "relative_catch", "estimation_rmse_fixed", "estimation_bias_fixed")
info <- inner_join(metrics_all$movement_information[c("mp", "rep", FACTORS, info_metrics)],
                   metrics_all$reference[c("mp", "rep", FACTORS, info_metrics)],
                   by = c("mp", "rep", FACTORS), suffix = c("_observed", "_mean"))
information <- list()
for (o in info_metrics) {
  info$delta <- info[[paste0(o, "_observed")]] - info[[paste0(o, "_mean")]]
  information[[o]] <- info |> group_by(mp, rep, S3) |> summarise(delta = mean(delta), .groups = "drop") |>
    group_by(mp, S3) |> summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(metric = o)
}
information <- bind_rows(information)

# ---- 6. 保存（±1.96 MCSE）| save (±1.96 MCSE) ----
for (tab in c("absolute", "paired", "marginal", "information")) {
  x <- get(tab); x$lower <- x$estimate - 1.96 * x$mcse; x$upper <- x$estimate + 1.96 * x$mcse
  write.csv(x, file.path(dest, paste0(tab, ".csv")), row.names = FALSE)
}

# ---- 7. 正文中的数字 | numbers quoted in the Article ----
cat("\n== marginal effects, reference case: SB/SB_F=0 (percentage points) and catch (% of the total catch in the final year of the history) ==\n")
print(as.data.frame(marginal |> filter(config_id == "reference", metric %in% c("mean_D", "relative_catch")) |>
  mutate(value = round(100 * estimate, 2), mp = substr(mp, 1, 4)) |>
  select(metric, contrast, mp, value) |> pivot_wider(names_from = mp, values_from = value) |> arrange(metric, contrast)))

cat("\n== Fig. 5d–f: MP-B with S1, S3 and S4 off (C01 under-reporting, C07 accurate, C13 over-reporting), percent ==\n")
print(as.data.frame(absolute |> filter(config_id == "reference", mp == "MP-B TAC for all five fleets", case_id %in% c("C01", "C07", "C13"),
                                       metric %in% c("mean_D", "relative_catch", "mae_target")) |>
  mutate(value = round(100 * estimate, 2)) |> select(case_id, metric, value) |> pivot_wider(names_from = metric, values_from = value)))

cat("\n== Supplementary Fig. 3, Table 17: the three overlap-area processes together (C34) vs all factors off (C07), change in SB/SB_F=0 (percentage points) ==\n")
print(as.data.frame(paired |> filter(case_id == "C34", metric == "mean_D") |>
  mutate(value = round(100 * estimate, 2), mp = substr(mp, 1, 4)) |> select(config_id, mp, value) |>
  pivot_wider(names_from = mp, values_from = value)))

cat("\ntrajectories ever below the 20% limit reference point:", sum(all_metrics$P_ever_LRP),
    "of", nrow(all_metrics), "| lowest mean SB/SB_F=0:", round(min(all_metrics$mean_D), 4), "\n")

# ---- 8. 补充表 9：参考配置下时变移动（S3）关与开时的配额使用 | Supplementary Table 9: quota use with S3 off and on, reference case ----
# 第 2 节的均值（第 11–20 年与重复）再对 S1、S2、S4 的 18 种组合平均；未捕获的 TAC 是总配额中没有被捕获的百分比。
# The means of section 2 (years 11–20 and replicates) are averaged over the 18 combinations of S1, S2 and S4; the
# uncaught part of the TAC is the percentage of the total quota that is not caught.
t9 <- absolute |>
  filter(config_id == "reference", metric %in% c("quota_fully_caught_W", "quota_fully_caught_OW", "uncaught_quota_ratio", "relative_catch")) |>
  group_by(mp, S3, metric) |> summarise(value = 100 * mean(estimate), n_cells = n(), .groups = "drop")
stopifnot(all(t9$n_cells == 18))                       # 2 × 3 × 3 个组合 | 2 × 3 × 3 combinations
table9 <- t9 |> select(-n_cells) |> pivot_wider(names_from = metric, values_from = value) |> arrange(mp, S3) |>
  transmute(MP = substr(mp, 1, 4), `S3 Time-varying movement` = ifelse(S3 == 1, "On", "Off"),
            `Years in which fleet W takes its full quota (%)` = sprintf("%.1f", quota_fully_caught_W),
            `Years in which fleet OW takes its full quota (%)` = sprintf("%.1f", quota_fully_caught_OW),
            `Uncaught part of the TAC (%)` = sprintf("%.2f", uncaught_quota_ratio),
            `Catch (% of the total catch in the final year of the history)` = sprintf("%.1f", relative_catch))
write.csv(table9, file.path(dest, "supplementary_table_9.csv"), row.names = FALSE)
cat("\n== Supplementary Table 9: quota use with S3 off and on, reference case (percent) ==\n")
print(setNames(as.data.frame(table9), c("MP", "S3", "W full quota", "OW full quota", "uncaught TAC", "catch")), right = FALSE)

# ---- 9. 补充表 16：12 个配置中各因子对 SB/SB_F=0 的效应（百分点）----
# ---- 9. Supplementary Table 16: effect of each factor on SB/SB_F=0 in the 12 configurations (percentage points) ----
# 第 4 节的边际效应；四舍五入为 0 的值不带正负号 | marginal effects of section 4; values that round to zero are unsigned
config_labels <- c(reference = "Reference case", adult_M_0.24 = "Adult M = 0.24 yr⁻¹", adult_M_0.36 = "Adult M = 0.36 yr⁻¹",
                   adult_M_0.54 = "Adult M = 0.54 yr⁻¹", steepness_0.65 = "Steepness h = 0.65", steepness_0.95 = "Steepness h = 0.95",
                   connectivity_0.5 = "Connectivity × 0.5", connectivity_2 = "Connectivity × 2", selectivity_2.5 = "Selectivity a50 = 2.5",
                   selectivity_4.5 = "Selectivity a50 = 4.5", errors = "Errors in history and projection",
                   movement_information = "Movement information in estimation")
contrast_labels <- c("S1+" = "S1 Choice of applicable measures", "S2-" = "S2 Under-reporting", "S2+" = "S2 Over-reporting",
                     "S3+" = "S3 Time-varying movement", "S4E" = "S4 Catch outside the MP, fleet E", "S4T" = "S4 Catch outside the MP, fleet T")
t16 <- marginal |> filter(metric == "mean_D") |>
  mutate(value = sprintf("%+.2f", 100 * estimate), value = ifelse(as.numeric(value) == 0, "0.00", value))
table16 <- t16 |>
  transmute(Configuration = factor(config_labels[config_id], config_labels), MP = substr(mp, 1, 4),
            contrast = factor(contrast_labels[contrast], contrast_labels), value) |>
  pivot_wider(names_from = contrast, values_from = value, names_sort = TRUE) |> arrange(Configuration, MP)
write.csv(table16, file.path(dest, "supplementary_table_16.csv"), row.names = FALSE)
cat("\n== Supplementary Table 16: effects on SB/SB_F=0 (percentage points) in the 12 configurations ==\n")
print(setNames(as.data.frame(table16), c("configuration", "MP", "S1", "S2 under", "S2 over", "S3", "S4 fleet E", "S4 fleet T")), right = FALSE)
# 表注中的检查 | the checks stated in the table note
tested <- t16 |> filter((contrast %in% c("S2-", "S2+") & mp %in% c("MP-B TAC for all five fleets", "MP-C TAC with deduction")) | contrast %in% c("S4E", "S4T"))
tested_S3 <- t16 |> filter(contrast == "S3+")
cat("largest MCSE:", round(100 * max(t16$mcse), 3), "percentage points | reporting error under MP-B and MP-C, and S4:",
    sum(abs(tested$estimate) > 1.96 * tested$mcse), "of", nrow(tested), "intervals of ±1.96 MCSE exclude zero | S3:",
    sum(abs(tested_S3$estimate) > 1.96 * tested_S3$mcse), "of", nrow(tested_S3), "\n")
print(as.data.frame(tested_S3 |> filter(abs(estimate) <= 1.96 * mcse) |> transmute(config_id, mp = substr(mp, 1, 4), value)))   # S3 的区间含零的格 | cells of S3 whose interval includes zero

# ---- 10. 报告误差对 SB/SB_F=0 估计值偏差的效应（正文结果与补充表 8 的表注）----
# ---- 10. effect of reporting error on the bias of the estimate of SB/SB_F=0 (Article Results, note of Supplementary Table 8) ----
# 偏差 = 第 11–20 年估计值与真实值之差的均值，两者用同一个固定的未捕捞水平（06 的 estimation_bias_fixed）。
# 少报或多报与准确上报配对，其余因子固定，先在重复内对其余因子平均。
# Bias = mean difference between the estimated and the true value over years 11–20, both with the same fixed unfished
# level (estimation_bias_fixed of step 06). Under- or over-reporting is paired with accurate reporting with the other
# factors fixed, and averaged over the other factors within replicate.
bias_keys <- c("config_id", "mp", "rep", "S1", "S3", "S4")
bias_base <- all_metrics[all_metrics$S2 == 0, c(bias_keys, "estimation_bias_fixed")]; names(bias_base)[ncol(bias_base)] <- "accurate"
estimate_bias <- list()
for (level in c(-1, 1)) {
  z <- inner_join(all_metrics[all_metrics$S2 == level, c(bias_keys, "estimation_bias_fixed")], bias_base, by = bias_keys)
  estimate_bias[[as.character(level)]] <- z |>
    group_by(config_id, mp, rep) |>                                     # 重复内 | within replicate
    summarise(delta = mean(estimation_bias_fixed - accurate), accurate = mean(accurate), .groups = "drop") |>
    group_by(config_id, mp) |>
    summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), bias_accurate = mean(accurate), .groups = "drop") |>
    mutate(contrast = ifelse(level == -1, "S2-", "S2+"))
}
estimate_bias <- bind_rows(estimate_bias)
write.csv(estimate_bias, file.path(dest, "estimate_bias.csv"), row.names = FALSE)
cat("\n== bias of the estimate of SB/SB_F=0, reference case: change with under-reporting (S2-) and over-reporting (S2+), percentage points ==\n")
print(as.data.frame(estimate_bias |> filter(config_id == "reference") |>
  transmute(mp = substr(mp, 1, 4), contrast, change = round(100 * estimate, 2), mcse = round(100 * mcse, 3),
            accurate_reporting = round(100 * bias_accurate, 2)) |> arrange(mp, contrast)))

# ---- 11. 补充表 6：配对对比的最大 MCSE，以及重复数的事后核对（补充说明 4）----
# ---- 11. Supplementary Table 6: largest MCSE of the paired contrasts, and the check of the number of replicates
#          (Supplementary Note 4) ----
# 在每个配置、每个候选 MP 内按重复配对：(a) 每个情景与 S1–S4 全关的情景比较；(b) 一个因子的每个非基准水平与其
# 基准水平比较，其余三个因子固定。对三个结果分别取这些对比、四个候选 MP 和 12 个配置中最大的 MCSE。
# Within each configuration and candidate MP the scenarios are paired by replicate: (a) each scenario against the
# scenario with S1–S4 off; (b) each non-baseline level of one factor against its baseline level with the other three
# factors fixed. For each of the three outcomes the largest MCSE is taken across these contrasts, the four candidate
# MPs and the 12 configurations.
precision_outcomes <- c(mean_D = "SB/SB_F=0", D_overlap = "SB/SB_F=0 in the overlap region", relative_catch = "Catch")
precision_target <- c(mean_D = 0.001, D_overlap = 0.002, relative_catch = 0.002)   # 精度目标，比值单位 | precision targets as ratios
baseline_level <- c(S1 = "0", S2 = "0", S3 = "0", S4 = "off")
largest_mcse <- required_replicates <- setNames(numeric(3), names(precision_outcomes))
n_first <- min(50, max(all_metrics$rep))               # 用前 50 个重复核对重复数 | the first 50 replicates check the number
for (cid in unique(all_metrics$config_id)) for (m in unique(all_metrics$mp)) {
  g <- all_metrics[all_metrics$config_id == cid & all_metrics$mp == m, c("rep", FACTORS, names(precision_outcomes))]
  g <- g[order(g$rep), ]
  cells <- split(g, paste(g$S1, g$S2, g$S3, g$S4))      # 36 个情景，各按重复排序 | 36 scenarios, each ordered by replicate
  stopifnot(length(cells) == 36)
  for (k in names(cells)) {
    levels_k <- strsplit(k, " ")[[1]]
    references <- paste(baseline_level, collapse = " ")                 # (a) 全关 | all factors off
    for (i in seq_along(FACTORS)) if (levels_k[i] != baseline_level[i]) {   # (b) 一个因子回到基准水平 | one factor back to its baseline
      one_back <- levels_k; one_back[i] <- baseline_level[i]
      references <- c(references, paste(one_back, collapse = " "))
    }
    for (r in setdiff(unique(references), k)) {
      stopifnot(identical(cells[[k]]$rep, cells[[r]]$rep))              # 同一重复配对 | paired by the same replicate
      delta <- as.matrix(cells[[k]][names(precision_outcomes)]) - as.matrix(cells[[r]][names(precision_outcomes)])
      largest_mcse <- pmax(largest_mcse, apply(delta, 2, sd) / sqrt(nrow(delta)))
      # 所需重复数 = 1.25 × 前 50 个重复的配对差的方差 / 精度目标的平方
      # required number = 1.25 × variance of the paired differences in the first 50 replicates / squared precision target
      required_replicates <- pmax(required_replicates, 1.25 * apply(delta[seq_len(n_first), , drop = FALSE], 2, var) / precision_target^2)
    }
  }
}
table6 <- data.frame(Outcome = unname(precision_outcomes), `Largest MCSE` = sprintf("%.3f", 100 * largest_mcse),
                     `Precision target` = sprintf("%.3f", 100 * precision_target),
                     Unit = c("percentage points", "percentage points", "% of the total catch in the final year of the history"),
                     check.names = FALSE)
write.csv(table6, file.path(dest, "supplementary_table_6.csv"), row.names = FALSE)
cat("\n== Supplementary Table 6: largest MCSE against the precision targets ==\n")
print(table6, right = FALSE)
# 规则：向上取整到 50 的倍数，范围 300–2,000 | rule: round up to a multiple of 50 within 300–2,000
largest_requirement <- ceiling(max(required_replicates))
cat("replicates required from the first", n_first, "replicates, by outcome:", round(required_replicates, 3),
    "| largest:", largest_requirement, "| by the rule:", min(2000, max(300, 50 * ceiling(largest_requirement / 50))), "\n")
cat("08 done:", dest, "\n")
