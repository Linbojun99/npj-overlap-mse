# 11_external_catch.R — MP 范围外渔获（S4）的补充水平（补充说明 7、图 6、补充表 14 和 15）
# 11_external_catch.R — the supplementary levels of catch outside the MP (S4)
#                       (Supplementary Note 7, Fig. 6, Supplementary Tables 14 and 15)
#
# 主实验（07）的 S4 有三个水平：E、T 两支船队容量不变，E 船队容量每年 +3%，T 船队容量每年 +3%。这里补上其余水平：
# 每个模型配置中 E 或 T 的容量每年 −3%（另一支不变）；参考配置另加两支船队同时变化的四个组合，成为 3 × 3。
# 各水平 × S1–S3 的 12 个组合 × 4 个候选 MP × N_REP 个重复，随机数与主实验相同。
# 效应是相对两支船队容量都不变的水平之差，在同一配置、S1–S3 组合、MP 与重复内配对。
# 需要先对同一配置运行 07（N_REP 相同）。
# S4 has three levels in the main experiment (step 07): constant capacity of fleets E and T, capacity of fleet E +3% per
# year, and capacity of fleet T +3% per year. This step adds the other levels: in every model configuration the capacity
# of fleet E or of fleet T declines by 3% per year while the other stays constant, and the reference case adds the four
# combinations in which both change (3 × 3). Levels × 12 combinations of S1–S3 × 4 candidate MPs × N_REP replicates,
# with the random numbers of the main experiment. Effects are differences from the level in which both capacities are
# constant, paired within configuration, combination of S1–S3, MP and replicate.
# Needs step 07 for the same configuration first (same N_REP).
#   CONFIG=reference N_REP=20 Rscript R/11_external_catch.R     # 快速查看 | quick look
#   CONFIG=reference N_REP=300 Rscript R/11_external_catch.R    # 论文设置（约 13 分钟）| as in the Article (about 13 min)
#   CONFIG=errors N_REP=300 Rscript R/11_external_catch.R       # 其余 11 个配置各运行一次（并行时约 8 分钟）| once for each of the other 11 configurations (about 8 min in parallel)

if (!exists("CONFIG")) CONFIG <- Sys.getenv("CONFIG", "reference")
if (!exists("N_REP"))  N_REP  <- as.integer(Sys.getenv("N_REP", "20"))
RUN_CELLS <- NULL
source("R/00_settings.R")
source("R/03_parameters.R"); source("R/04_initialise.R"); source("R/05_history.R")

# ---- 1. S4 的补充水平 | the supplementary levels of S4 ----
# −1 = 每年 −3%，0 = 不变，+1 = 每年 +3%。前两行在每个配置中运行，后四行只在参考配置中运行。
# −1 = −3% per year, 0 = constant, +1 = +3% per year. The first two rows are run in every configuration and the last
# four in the reference case only.
levels_S4 <- data.frame(S4 = c("E-", "T-", "E-T-", "E+T-", "E-T+", "E+T+"),
                        E_level = c(-1, 0, -1, 1, -1, 1), T_level = c(0, -1, -1, -1, 1, 1))
if (CONFIG != "reference") levels_S4 <- levels_S4[1:2, ]
# 每个水平与 S1–S3 的 12 个组合交叉，加入情景表 | each level is crossed with the 12 combinations of S1–S3 and added to the design
combinations <- design[design$S4 == "off", c("case_id", "S1", "S2", "S3")]
added <- list()
for (li in seq_len(nrow(levels_S4))) {
  added[[li]] <- data.frame(case_id = paste0(combinations$case_id, "_", levels_S4$S4[li]), S1 = combinations$S1, S2 = combinations$S2,
                            S3 = combinations$S3, S4 = levels_S4$S4[li], E_level = levels_S4$E_level[li], T_level = levels_S4$T_level[li])
}
added <- bind_rows(added)
design <- rbind(design, added)

# ---- 2. 闭环（06）| closed loop (step 06) ----
RUN_CELLS <- added$case_id
RUN_MPS <- mps
FIXED_SHARES <- FALSE; RANDOM_ERROR <- FALSE          # 分配规则与上报误差同主实验 | allocation rules and reporting error as in the main experiment
source("R/06_closed_loop.R")
dest <- file.path(OUT, "11_external_catch", CONFIG); dir.create(dest, recursive = TRUE, showWarnings = FALSE)
con <- gzfile(file.path(dest, "replicate_metrics.csv.gz"), "wt"); write.csv(metrics, con, row.names = FALSE, na = ""); close(con)
write.csv(diagnostics, file.path(dest, "diagnostics.csv"), row.names = FALSE, na = "")
cat("trajectories ever below the 20% limit reference point:", sum(metrics$P_ever_LRP), "of", nrow(metrics), "\n")

# ---- 3. 并入主实验的三个水平 | join the three levels of the main experiment ----
main <- read.csv(gzfile(file.path(OUT, paste0("07_", CONFIG), "replicate_metrics.csv.gz"))) |> filter(rep <= N_REP)
stopifnot(max(main$rep) == N_REP)
outcomes <- c("mean_D", "relative_catch_MP_fleets", "relative_catch", "mae_target", "relative_catch_T")
keys <- c("mp", "rep", "S1", "S2", "S3")
all_levels <- bind_rows(main[c(keys, "E_level", "T_level", outcomes)], metrics[c(keys, "E_level", "T_level", outcomes)])
all_levels$mp <- substr(all_levels$mp, 1, 4)

# ---- 4. 效应：相对两支船队容量都不变，同一组合、MP、重复内配对（补充表 14、图 6）----
# ---- 4. effects relative to constant capacity of both fleets, paired within combination, MP and replicate
#         (Supplementary Table 14, Fig. 6) ----
constant <- all_levels |> filter(E_level == 0, T_level == 0) |>
  select(all_of(keys), D0 = mean_D, MP0 = relative_catch_MP_fleets, C0 = relative_catch, AE0 = mae_target)
eff <- all_levels |> filter(E_level != 0 | T_level != 0) |> inner_join(constant, by = keys) |>
  transmute(mp, E_level, T_level, rep,
            mean_D = mean_D - D0, relative_catch_MP_fleets = relative_catch_MP_fleets - MP0,
            relative_catch = relative_catch - C0, mae_target = mae_target - AE0) |>
  pivot_longer(c(mean_D, relative_catch_MP_fleets, relative_catch, mae_target), names_to = "metric") |>
  group_by(mp, E_level, T_level, metric, rep) |> summarise(value = mean(value), n_cells = n(), .groups = "drop")   # 12 个组合内平均 | over the 12 combinations
stopifnot(all(eff$n_cells == 12))
eff <- eff |> group_by(mp, E_level, T_level, metric) |>
  summarise(effect = mean(value), mcse = sd(value) / sqrt(n()), n_rep = n(), .groups = "drop")
write.csv(eff, file.path(dest, "marginal_effects.csv"), row.names = FALSE)
cat("\nchange in SB/SB_F=0 (percentage points):\n")
print(as.data.frame(eff |> filter(metric == "mean_D") |>
  mutate(points = round(100 * effect, 2), level = paste0("E", E_level, " T", T_level)) |>
  select(level, mp, points) |> pivot_wider(names_from = mp, values_from = points)))

# 其他因子都关闭（S1、S2、S3 关）时各水平的效应：T 船队的渔获、W 与 OW 船队的渔获、总渔获和 SB/SB_F=0
# （结果中“MP-B 与 MP-C 只能部分抵消”一段的 T 船队数值、补充说明 7）
# effects of each level with the other factors off (S1, S2 and S3 off): catch of fleet T, catch of fleets W and OW,
# total catch and SB/SB_F=0 (the values for fleet T in the Results paragraph on partial offsetting, Supplementary Note 7)
off_constant <- all_levels |> filter(S1 == 0, S2 == 0, S3 == 0, E_level == 0, T_level == 0) |>
  select(mp, rep, D0 = mean_D, T0 = relative_catch_T, MP0 = relative_catch_MP_fleets, C0 = relative_catch)
off_eff <- all_levels |> filter(S1 == 0, S2 == 0, S3 == 0, E_level != 0 | T_level != 0) |> inner_join(off_constant, by = c("mp", "rep")) |>
  group_by(mp, E_level, T_level) |>
  summarise(mean_D = mean(mean_D - D0), relative_catch_T = mean(relative_catch_T - T0),
            relative_catch_MP_fleets = mean(relative_catch_MP_fleets - MP0), relative_catch = mean(relative_catch - C0), .groups = "drop")
write.csv(off_eff, file.path(dest, "effects_other_factors_off.csv"), row.names = FALSE)
cat("\ngrowth of fleet T with the other factors off (percentage points; % of the total catch in the final year of the history):\n")
print(as.data.frame(off_eff |> filter(E_level == 0, T_level == 1) |> mutate(across(mean_D:relative_catch, ~ round(100 * .x, 2)))))

# ---- 5. 补充表 15：已运行的各配置下 SB/SB_F=0 的变化（百分点）----
# ---- 5. Supplementary Table 15: change in SB/SB_F=0 (percentage points) in the configurations run so far ----
table15 <- list()
for (id in CONFIGS$config_id) {
  file15 <- file.path(OUT, "11_external_catch", id, "marginal_effects.csv")
  if (!file.exists(file15)) next
  table15[[id]] <- read.csv(file15) |> filter(metric == "mean_D", xor(E_level != 0, T_level != 0)) |>
    mutate(config_id = id, points = round(100 * effect, 2),
           level = paste0("fleet_", ifelse(E_level != 0, "E", "T"), ifelse(E_level + T_level < 0, "_minus_3", "_plus_3"))) |>
    select(config_id, mp, level, points)
}
table15 <- bind_rows(table15) |> pivot_wider(names_from = level, values_from = points) |>
  select(config_id, mp, fleet_E_minus_3, fleet_E_plus_3, fleet_T_minus_3, fleet_T_plus_3)
write.csv(table15, file.path(OUT, "11_external_catch", "supplementary_table_15.csv"), row.names = FALSE)
print(as.data.frame(table15 |> filter(config_id == CONFIG)))
cat("11 done:", dest, "\n")
