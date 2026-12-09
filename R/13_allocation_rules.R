# 13_allocation_rules.R — 补充实验：TAC 的两种范围 × 三种分配规则（补充说明 6、补充表 13、图 5）
# 13_allocation_rules.R — supplementary experiment: two scopes of the TAC × three allocation rules
#                    (Supplementary Note 6, Supplementary Table 13, Fig. 5)
#
# 09 的固定份额由准确上报的渔获算出。这里把上报误差放进算份额所用的渔获历史（历史最后 3 年），并在两种 TAC 范围下
# 比较三种分配规则：
#   范围 A  TAC 适用于 W、OW 船队（MP-A 的范围），份额为这两支船队的份额
#   范围 B  五支船队的 TAC（MP-B），份额为 W、重疊区两支船队合计、E、T 的份额，重疊区配额按容量分给 OW、OI
#   规则 fixed_accurate  份额固定为历史最后 3 年上报渔获的份额，这 3 年准确上报
#   规则 fixed_error     同样 3 年，但 OW、OI 的渔获乘 (1 + b)；b 按本情景的上报水平，u 取这 3 年的随机数
#   规则 updated         每次决策按前 3 年上报渔获重新计算份额
# 预测期内，情景照常施加同一上报水平；在两种固定规则下它只进入估计方法。
# 范围 B 的 updated 就是 07 与 12 的 MP-B，范围 B 的 fixed_accurate 就是 09；这里只运行尚未有结果的 180 个组合
# （N_REP = 300 时共 54,000 条轨迹），再与已有结果合并。需要先运行 07（CONFIG=reference）、09 与 12（N_REP 相同）。
# The fixed shares of step 09 are calculated from accurately reported catch. Here the reporting error is placed in
# the catch history from which the shares are calculated (the last 3 historical years), and three allocation
# rules are compared under two scopes of the TAC:
#   scope A  TAC for fleets W and OW (the scope of MP-A), with the shares of these two fleets
#   scope B  TAC for all five fleets (MP-B), with the shares of fleet W, the two overlap fleets together, fleet E
#            and fleet T, and the allocation of the overlap fleets divided between fleets OW and OI by capacity
#   rule fixed_accurate  shares fixed at the shares of the catch reported over the last 3 historical years,
#                        which are reported accurately
#   rule fixed_error     the same years with the catch of fleets OW and OI multiplied by (1 + b); b follows the
#                        reporting level of the scenario and uses the draws u of those years
#   rule updated         shares recalculated at each decision from the catch reported over the preceding 3 years
# In the projection the scenario applies the same reporting level as usual; under the two fixed rules it reaches
# the estimation method only.
# Scope B with updated shares is MP-B of steps 07 and 12, and scope B with fixed_accurate is step 09; only the 180
# combinations without results are run here (54,000 trajectories with N_REP = 300) and then joined with the
# existing results. Needs steps 07 (CONFIG=reference), 09 and 12 first (same N_REP).
#   N_REP=300 Rscript R/13_allocation_rules.R      # 约 8 分钟 | about 8 min

if (!exists("N_REP")) N_REP <- as.integer(Sys.getenv("N_REP", "300"))
CONFIG <- "reference"
RUN_CELLS <- NULL
source("R/00_settings.R")
source("R/03_parameters.R"); source("R/04_initialise.R"); source("R/05_history.R")
level_names <- c("under_reporting", "accurate", "over_reporting")       # S2 = −1、0、+1 | S2 = −1, 0, +1
dest <- file.path(OUT, "13_allocation_rules"); dir.create(dest, showWarnings = FALSE)

# ---- 1. 渔获历史给出的份额 | the shares given by the catch history ----
# 每个重复、每个上报水平：历史最后 3 年的渔获，OW、OI 乘 (1 + b)，每年一个 b（与 06 的算式相同）
# for each replicate and reporting level: the catch of the last 3 historical years, with fleets OW and OI
# multiplied by (1 + b), one b per year (the formula of step 06)
last_three_years <- (n_hist - cycle + 1):n_hist
share_rows <- list()
for (lev in c("accurate", "under_reporting", "over_reporting", "random_error")) for (r in seq_len(N_REP)) {
  u_years <- draws[[r]]$reporting_u[last_three_years]
  b_years <- c(0, 0, 0)
  if (lev == "under_reporting") b_years <- -abs(misreporting) * (.5 + u_years)            # −0.125 至 −0.375 | −0.125 to −0.375
  if (lev == "over_reporting")  b_years <- abs(misreporting) * (.5 + u_years)             # +0.125 至 +0.375 | +0.125 to +0.375
  if (lev == "random_error")  b_years <- abs(misreporting) * (.5 + (3 * u_years - 2))   # −0.375 至 +0.375 | −0.375 to +0.375
  catch_years <- init[[r]]$catch_history
  catch_years[, c("OW", "OI")] <- catch_years[, c("OW", "OI")] * (1 + b_years)
  share_years <- colSums(catch_years) / sum(catch_years)
  share_rows[[length(share_rows) + 1]] <- data.frame(
    level = lev, rep = r, W = share_years[["W"]], overlap = share_years[["OW"]] + share_years[["OI"]], E = share_years[["E"]], T = share_years[["T"]],
    OW_of_W_and_OW = share_years[["OW"]] / (share_years[["W"]] + share_years[["OW"]]),   # 范围 A 中 OW 的份额 | share of fleet OW under scope A
    mean_error = mean(b_years))
}
shares <- bind_rows(share_rows)
share_summary <- shares |> group_by(level) |>
  summarise(W = mean(W), overlap = mean(overlap), E = mean(E), T = mean(T), OW_min = min(OW_of_W_and_OW), OW_max = max(OW_of_W_and_OW),
            OW_of_W_and_OW = mean(OW_of_W_and_OW), mean_error = mean(mean_error), .groups = "drop")
# MP-A 的平衡渔获份额中 OW 的份额，供对照 | the share of fleet OW in the shares of equilibrium catch of MP-A, for comparison
share_summary$OW_equilibrium <- share_ref[["OW"]] / (share_ref[["W"]] + share_ref[["OW"]])
write.csv(share_summary, file.path(dest, "shares_of_the_catch_history.csv"), row.names = FALSE)
cat("\n== shares of the catch history (proportions) ==\n"); print(as.data.frame(share_summary), digits = 4)

# ---- 2. 九次闭环运行（06）| nine closed-loop runs (step 06) ----
# 每一行是一次运行：范围、规则、是否为随机误差。随机误差只用准确上报的 12 个情景（同 12）；
# fixed_error 在准确上报时与 fixed_accurate 相同，所以只跑少报与多报的 24 个情景。
# Each row is one run: scope, rule and whether the error is the random error. Random error uses the 12 scenarios with
# accurate reporting (as in step 12); with accurate reporting fixed_error equals fixed_accurate, so it is run in
# the 24 scenarios with under- and over-reporting only.
runs <- data.frame(
  scope    = c("A", "A", "A", "A", "A", "A", "B", "B", "B"),
  rule     = c("fixed_accurate", "fixed_accurate", "fixed_error", "fixed_error", "updated", "updated",
               "fixed_accurate", "fixed_error", "fixed_error"),
  random_error = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE))
run_metrics <- list()
for (run_i in seq_len(nrow(runs))) {
  run_scope <- runs$scope[run_i]; run_rule <- runs$rule[run_i]
  RANDOM_ERROR <- runs$random_error[run_i]
  RUN_CELLS <- design$case_id                                            # 全部 36 个情景 | all 36 scenarios
  if (run_rule == "fixed_error") RUN_CELLS <- design$case_id[design$S2 != 0]
  if (RANDOM_ERROR) RUN_CELLS <- design$case_id[design$S2 == 0]
  HISTORY_ERROR <- run_rule == "fixed_error"                             # 误差是否进入渔获历史 | error in the catch history or not
  if (run_scope == "A") {
    RUN_MPS <- "MP-A WCPFC TAC"                                          # TAC 只给 W、OW | TAC for fleets W and OW
    SHARES_W_OW <- if (run_rule == "updated") "updated" else "fixed"
    FIXED_SHARES <- FALSE
  } else {
    RUN_MPS <- "MP-B TAC for all five fleets"                            # 五支船队的 TAC | TAC for all five fleets
    SHARES_W_OW <- "equilibrium"
    FIXED_SHARES <- TRUE                                                 # 两种固定规则 | both fixed rules
  }
  cat("\n==== run", run_i, "of", nrow(runs), "| scope", run_scope, "| rule", run_rule, "| random error", RANDOM_ERROR, "====\n")
  source("R/06_closed_loop.R")
  metrics$scope <- run_scope; metrics$rule <- run_rule
  metrics$level <- if (RANDOM_ERROR) "random_error" else level_names[match(metrics$S2, c(-1, 0, 1))]
  metrics$S2 <- NULL
  run_metrics[[run_i]] <- metrics
}
new_runs <- bind_rows(run_metrics)
stopifnot(nrow(new_runs) == 180 * N_REP, all(is.finite(new_runs$mean_D)))
con <- gzfile(file.path(dest, "replicate_metrics.csv.gz"), "wt"); write.csv(new_runs, con, row.names = FALSE, na = ""); close(con)
cat("SB/SB_F=0 below the limit reference point in any year of the evaluation period:", sum(new_runs$P_ever_LRP), "of", nrow(new_runs), "trajectories\n")

# ---- 3. 并入已有结果 | join the existing results ----
# 范围 B 的 updated：07 的 MP-B（三个上报水平）与 12 的 MP-B（随机误差）；范围 B 的 fixed_accurate：09。
# 准确上报时两种固定规则是同一次运行，把该水平复制给 fixed_error，供配对使用。
# Scope B with updated shares: MP-B of step 07 (three reporting levels) and of step 12 (random error); scope B
# with fixed_accurate: step 09. With accurate reporting the two fixed rules are the same run, so that level is
# copied to fixed_error for the pairing.
outcomes <- c("mean_D", "relative_catch", "uncaught_quota_ratio", "quota_fully_caught_W", "quota_fully_caught_OW")
columns <- c("scope", "rule", "level", "rep", "S1", "S3", "S4", outcomes)
main <- read.csv(gzfile(file.path(OUT, "07_reference", "replicate_metrics.csv.gz"))) |> filter(mp == "MP-B TAC for all five fleets", rep <= N_REP)
random_error <- read.csv(gzfile(file.path(OUT, "12_random_error", "replicate_metrics.csv.gz"))) |> filter(mp == "MP-B TAC for all five fleets", rep <= N_REP)
fixed <- read.csv(gzfile(file.path(OUT, "09_fixed_shares", "replicate_metrics.csv.gz"))) |> filter(rep <= N_REP)
stopifnot(max(main$rep) == N_REP, max(random_error$rep) == N_REP, max(fixed$rep) == N_REP)
main$scope <- "B"; main$rule <- "updated"; main$level <- level_names[match(main$S2, c(-1, 0, 1))]
random_error$scope <- "B"; random_error$rule <- "updated"; random_error$level <- "random_error"
fixed$scope <- "B"; fixed$rule <- "fixed_accurate"; fixed$level <- level_names[match(fixed$S2, c(-1, 0, 1))]
all_runs <- bind_rows(new_runs[columns], main[columns], random_error[columns], fixed[columns])
accurate_fixed <- all_runs[all_runs$rule == "fixed_accurate" & all_runs$level == "accurate", ]
accurate_fixed$rule <- "fixed_error"
all_runs <- bind_rows(all_runs, accurate_fixed)
# 2 种范围 × 3 种规则 × 4 个上报水平 × 12 种 S1、S3、S4 组合 | 2 scopes × 3 rules × 4 reporting levels × 12 combinations of S1, S3 and S4
stopifnot(nrow(all_runs) == 2 * 3 * 4 * 12 * N_REP, !any(duplicated(all_runs[c("scope", "rule", "level", "rep", "S1", "S3", "S4")])))

# ---- 4. 三个误差水平相对准确上报的效应（补充表 13）| effects of the three error levels against accurate reporting (Supplementary Table 13) ----
# 同一范围、规则、重复与 S1、S3、S4 组合内相减，先在重复内对 12 种组合平均，再跨重复求均值与 MCSE
# differences within scope, rule, replicate and combination of S1, S3 and S4 are averaged over the 12 combinations
# within replicate, then the mean and MCSE are taken across replicates
keys <- c("scope", "rule", "rep", "S1", "S3", "S4")
accurate <- all_runs[all_runs$level == "accurate", ]
effects <- list(); effects_S1 <- list()
for (lev in c("under_reporting", "over_reporting", "random_error")) for (o in outcomes) {
  base <- accurate[c(keys, o)]; names(base)[ncol(base)] <- "base"
  z <- inner_join(all_runs[all_runs$level == lev, c(keys, o)], base, by = keys)
  stopifnot(nrow(z) == 6 * 12 * N_REP)                                   # 每种范围与规则、每个重复各 12 对 | 12 pairs per scope, rule and replicate
  z$delta <- z[[o]] - z$base
  effects[[paste(lev, o)]] <- z |>
    group_by(scope, rule, rep) |> summarise(delta = mean(delta), .groups = "drop") |>          # 重复内 | within replicate
    group_by(scope, rule) |> summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(level = lev, metric = o)
  # S1 关与开时分别计算（重复内对 S3、S4 的 6 种组合平均）| separately with S1 off and on (6 combinations of S3 and S4 within replicate)
  effects_S1[[paste(lev, o)]] <- z |>
    group_by(scope, rule, S1, rep) |> summarise(delta = mean(delta), .groups = "drop") |>
    group_by(scope, rule, S1) |> summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(level = lev, metric = o)
}
effects <- bind_rows(effects); effects_S1 <- bind_rows(effects_S1)
write.csv(effects, file.path(dest, "effects.csv"), row.names = FALSE)
write.csv(effects_S1, file.path(dest, "effects_by_S1.csv"), row.names = FALSE)

# ---- 5. S1 在每个上报水平下的效应 | the effect of S1 at each reporting level ----
# S1 开减 S1 关，同一范围、规则、上报水平、重复与 S3、S4 组合内配对
# S1 on minus S1 off, paired within scope, rule, reporting level, replicate and combination of S3 and S4
keys_S1 <- c("scope", "rule", "level", "rep", "S3", "S4")
S1_effect <- list()
for (o in c("mean_D", "relative_catch")) {
  base <- all_runs[all_runs$S1 == 0, c(keys_S1, o)]; names(base)[ncol(base)] <- "base"
  z <- inner_join(all_runs[all_runs$S1 == 1, c(keys_S1, o)], base, by = keys_S1)
  z$delta <- z[[o]] - z$base
  S1_effect[[o]] <- z |>
    group_by(scope, rule, level, rep) |> summarise(delta = mean(delta), .groups = "drop") |>
    group_by(scope, rule, level) |> summarise(estimate = mean(delta), n_rep = n(), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
    mutate(metric = o)
}
S1_effect <- bind_rows(S1_effect)
write.csv(S1_effect, file.path(dest, "S1_effect_by_level.csv"), row.names = FALSE)

# ---- 6. S1、S3、S4 都关时各上报水平的均值（图 5）| means of the reporting levels with S1, S3 and S4 off (Fig. 5) ----
levels_off <- all_runs[all_runs$S1 == 0 & all_runs$S3 == 0 & all_runs$S4 == "off", c("scope", "rule", "level", outcomes)] |>
  pivot_longer(all_of(outcomes), names_to = "metric") |>
  group_by(scope, rule, level, metric) |> summarise(mean = mean(value), n_rep = n(), mcse = sd(value) / sqrt(n()), .groups = "drop")
write.csv(levels_off, file.path(dest, "levels_other_factors_off.csv"), row.names = FALSE)

# ---- 7. 补充表 13 | Supplementary Table 13 ----
# 均值 ± MCSE（百分点或历史期最后一年总渔获的 %）。绝对值不到 0.005 的效应保留两位有效数字，小于 1e-12 的记为 0。
# Mean ± MCSE (percentage points or % of the total catch in the final year of the history). Effects below 0.005 in absolute value keep two
# significant digits, and values below 1e-12 are shown as 0.
rows13 <- c(mean_D = "SB/SB_F=0 (percentage points)", relative_catch = "Catch (% of the total catch in the final year of the history)",
            uncaught_quota_ratio = "Uncaught part of the TAC (percentage points)")
table13 <- effects |> filter(metric %in% names(rows13)) |>
  mutate(value = 100 * estimate, se = 100 * mcse,
         large = paste(sprintf("%+.2f", value), "±", ifelse(round(se, 2) == 0, "<0.01", sprintf("%.2f", se))),
         small = paste0(ifelse(value > 0, "+", "-"), formatC(signif(abs(value), 2), digits = 2, format = "fg", flag = "#"), " ± ",
                        formatC(signif(se, 2), digits = 2, format = "fg", flag = "#")),
         cell = ifelse(abs(value) >= 0.005, large, ifelse(abs(value) < 1e-12, "0", small)),
         scope = factor(c(A = "Fleets W and OW", B = "All five fleets")[scope], c("Fleets W and OW", "All five fleets")),   # 行序同补充表 13 | row order as in Supplementary Table 13
         reporting = factor(c(under_reporting = "Under-reporting", over_reporting = "Over-reporting", random_error = "Random error")[level],
                            c("Under-reporting", "Over-reporting", "Random error")),
         outcome = factor(rows13[metric], rows13)) |>
  select(scope, reporting, outcome, rule, cell) |> pivot_wider(names_from = rule, values_from = cell) |>
  arrange(scope, reporting, outcome) |> select(scope, reporting, outcome, fixed_accurate, fixed_error, updated)
write.csv(table13, file.path(dest, "supplementary_table_13.csv"), row.names = FALSE)
cat("\n== Supplementary Table 13: effects of reporting error under three allocation rules and two scopes of the TAC ==\n")
print(as.data.frame(table13), right = FALSE)

# ---- 8. 正文引用的数值 | the values quoted in the Article ----
cat("\n== TAC for fleets W and OW, under-reported catch history: effect with S1 off and on (percentage points or %) ==\n")
print(as.data.frame(effects_S1 |> filter(scope == "A", level == "under_reporting", metric %in% c("mean_D", "relative_catch")) |>
  mutate(value = round(100 * estimate, 2)) |> select(rule, metric, S1, value) |> pivot_wider(names_from = S1, values_from = value, names_prefix = "S1_")))
cat("\n== effect of S1 on SB/SB_F=0 (percentage points) ==\n")
print(as.data.frame(S1_effect |> filter(metric == "mean_D") |> mutate(value = round(100 * estimate, 2)) |>
  select(scope, rule, level, value) |> pivot_wider(names_from = level, values_from = value)))
cat("\n== S1, S3 and S4 off (percent) ==\n")
print(as.data.frame(levels_off |> mutate(value = round(100 * mean, 2)) |> select(scope, rule, level, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |> arrange(scope, rule, level)))
cat("13 done:", dest, "\n")
