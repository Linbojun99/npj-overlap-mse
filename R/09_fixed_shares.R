# 09_fixed_shares.R — 补充实验：MP-B 的固定份额（补充说明 6、补充表 12、图 5）
# 09_fixed_shares.R — supplementary experiment: MP-B with fixed shares (Supplementary Note 6, Supplementary
#                     Table 12, Fig. 5)
#
# MP-B 每 3 年按最近 3 年上报渔获份额重新分配四支船队的 TAC。这里把份额固定在预测开始时的值（历史最后 3 年），
# 其余（HCR、TAC 换算、重疊区按容量分配、上报误差进入估计方法）不变。需要先运行 07（CONFIG=reference）。
# MP-B re-divides the TAC for all four fleets every 3 years by the shares of the catch reported over the last 3 years. Here the shares are frozen at
# their values at the start of the projection (last 3 historical years); everything else is unchanged.
# Needs step 07 for CONFIG=reference first.
# 这里算份额的 3 年渔获历史准确上报；13 把上报误差放进这段渔获历史。
# The catch history of these 3 years is reported accurately here; step 13 places the reporting error in it.
#   N_REP=300 Rscript R/09_fixed_shares.R      # 约 5 分钟 | about 5 min

if (!exists("N_REP")) N_REP <- as.integer(Sys.getenv("N_REP", "300"))
CONFIG <- "reference"
RUN_CELLS <- NULL
source("R/00_settings.R")
RUN_CELLS <- design$case_id                       # 全部 24 个情景 | all 24 scenarios
RUN_MPS <- "MP-B TAC for all four fleets"                       # 只跑 MP-B | MP-B only
FIXED_SHARES <- TRUE                              # 06 中 MP-B 的分配改用固定份额 | step 06 uses the fixed shares for MP-B
RANDOM_ERROR <- FALSE                           # 上报误差与主实验相同 | reporting error as in the main experiment
HISTORY_ERROR <- FALSE                            # 算份额的渔获历史准确上报 | the catch history behind the shares is reported accurately

# ---- 1. 运行 03–06 | run steps 03–06 ----
source("R/03_parameters.R"); source("R/04_initialise.R"); source("R/05_history.R")
cat("fixed shares of replicate 1 (W, OW, OI, E):",
    round(colSums(init[[1]]$catch_history) / sum(init[[1]]$catch_history), 4), "\n")
source("R/06_closed_loop.R")
fixed <- metrics
dest <- file.path(OUT, "09_fixed_shares"); dir.create(dest, showWarnings = FALSE)
con <- gzfile(file.path(dest, "replicate_metrics.csv.gz"), "wt"); write.csv(fixed, con, row.names = FALSE, na = ""); close(con)

# ---- 2. 按上报渔获更新的份额 vs 固定份额的边际效应（补充表 12）| marginal effects, updated vs fixed shares (Supplementary Table 12) ----
updated <- read.csv(gzfile(file.path(OUT, "07_reference", "replicate_metrics.csv.gz"))) |>
  filter(mp == "MP-B TAC for all four fleets", rep <= N_REP)
stopifnot(max(updated$rep) == N_REP)
effects <- list()
for (variant in c("updated", "fixed")) {
  m <- if (variant == "updated") updated else fixed
  for (f in c("S1", "S2", "S3", "S4")) for (o in c("mean_D", "relative_catch", "mae_target")) {
    keys <- c("rep", setdiff(c("S1", "S2", "S3", "S4"), f))
    base <- m[m[[f]] == 0, c(keys, o)]; names(base)[ncol(base)] <- "base"
    z <- inner_join(m[m[[f]] != 0, c(keys, f, o)], base, by = keys)
    z$delta <- z[[o]] - z$base
    effects[[length(effects) + 1]] <- z |> group_by(rep, level = .data[[f]]) |> summarise(delta = mean(delta), .groups = "drop") |>
      group_by(level) |> summarise(estimate = mean(delta), mcse = sd(delta) / sqrt(n()), .groups = "drop") |>
      mutate(variant = variant, factor = paste0(f, ifelse(level > 0, "+", "-")), metric = o)
  }
}
# 百分点或历史期最后一年总渔获的 %；小于 1e-12 的数值误差记为 0 | percentage points or % of the total catch in the final year of the history; |x| < 1e-12 shown as 0
effects <- bind_rows(effects) |> mutate(value = ifelse(abs(estimate) < 1e-12, 0, signif(100 * estimate, 3)))
write.csv(effects, file.path(dest, "effects_updated_vs_fixed.csv"), row.names = FALSE)
print(as.data.frame(effects |> select(factor, metric, variant, value) |> pivot_wider(names_from = variant, values_from = value)))
cat("09 done:", dest, "\n")
