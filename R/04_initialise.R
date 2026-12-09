# 04_initialise.R — 未捕捞平衡、可捕系数校准、T 船队的容量、平衡渔获的份额（由参数推得的量）
# 04_initialise.R — unfished equilibrium, catchability calibration, capacity of fleet T, shares of equilibrium catch
#                   (derived quantities)
#
# 一年的种群更新顺序（全文相同）| order of one annual population step (same everywhere):
#   移动 move → 产卵潜力 spawning potential → 捕捞与自然死亡 fishing and natural mortality
#   → Beverton–Holt 补充 recruitment → 增龄 ageing (12+ 累积 accumulates)

if (!exists("sel")) source("R/03_parameters.R")
Mmat <- matrix(M, 3, A, byrow = TRUE)                  # 每区同一 M 向量 | same M vector in every region

# ---- 1. 未捕捞平衡：每年补充 R0，跑 400 年 | unfished equilibrium: recruitment R0 each year, 400 years ----
N <- matrix(0, 3, A); N[, 1] <- R0 * recruit_share
for (i in 1:400) {
  Nm <- t(movement) %*% N                              # 移动 | movement
  Z <- outer(rep(0, 3), sel) + Mmat                    # 无捕捞 | no fishing
  surv <- Nm * exp(-Z)
  N <- matrix(0, 3, A)
  N[, 2:A] <- surv[, 1:(A - 1)]                        # 增龄 | ageing
  N[, A] <- N[, A] + surv[, A]                         # 12+ 组累积 | plus group
  N[, 1] <- R0 * recruit_share                         # 补充 | recruitment
}
N0 <- N
SB0_area <- as.numeric(N0 %*% (mat * w))               # 各区未捕捞产卵潜力 | unfished spawning potential by region
SB0 <- sum(SB0_area)
cat("unfished spawning potential SB0 =", SB0, "| by region:", round(SB0_area, 1), "\n")

# ---- 2. 校准可捕系数 q：固定努力量下长期平衡耗竭 = 0.45 ----
# ---- 2. calibrate catchability q: long-run depletion at fixed effort = 0.45 ----
# 对每个候选 q，从未捕捞状态以 F = q × 容量跑 400 年，取产卵潜力 / SB0。W 与 T 的选择性相同，这里按四组的容量计算。
# For each trial q, run 400 years from unfished at F = q × capacity and take spawning potential / SB0. Fleets W and
# T have the same selectivity, so the capacity of the four groups is used here.
steady_depletion <- function(q) {                      # uniroot 需要一个函数 | uniroot needs a function
  N <- N0
  for (i in 1:400) {
    Nm <- t(movement) %*% N
    SB <- as.numeric(Nm %*% (mat * w))
    Fy <- q * effort_end
    F_area <- c(sum(Fy[group_area == 1]), sum(Fy[group_area == 2]), sum(Fy[group_area == 3]))
    Z <- outer(F_area, sel) + Mmat
    rec <- 4 * h * R0 * sum(SB) / (SB0 * (1 - h) + sum(SB) * (5 * h - 1)) * 1
    surv <- Nm * exp(-Z)
    N <- matrix(0, 3, A); N[, 2:A] <- surv[, 1:(A - 1)]; N[, A] <- N[, A] + surv[, A]
    N[, 1] <- rec * recruit_share
  }
  N
}
q_end <- uniroot(function(q) sum(as.numeric(steady_depletion(q) %*% (mat * w))) / SB0 - start_depletion,
                 c(.001, 3), tol = 1e-10)$root
q_initial <- q_end / effort_creep^(n_hist - 1)          # 历史第 1 年的 q | q in the first history year
# 历史期努力量每年除以 1.01，抵消 q 增长，使历史 F 不变 | history effort offsets catchability growth, F constant
history_effort <- outer(effort_creep^(n_hist - seq_len(n_hist)), effort_end)
colnames(history_effort) <- groups
N_start <- steady_depletion(q_end)                     # 历史第 1 年的种群 | population at the start of the history
cat("q_end =", q_end, "| q_initial =", q_initial, "\n")

# ---- 3. T 船队在 R1 容量中的比例：使 T 的历史渔获 = 12% ×（R1 与 R2 的渔获）----
# ---- 3. fraction of the capacity in R1 that belongs to fleet T: its catch in the history = 12% × (catch of R1 and R2) ----
# 历史阶段的 F 不变，所以用历史第 1 年的平衡状态算一次即可；T 占 WT 组容量的 t_fraction，W 占其余。
# 这样分不改变 R1 的捕捞死亡，历史种群与 T 的比例无关。
# Fishing mortality is constant over the history, so one calculation at the fished equilibrium of the first history year
# is enough. Fleet T has the fraction t_fraction of the capacity of group WT and fleet W has the rest. The division
# leaves the fishing mortality in R1 unchanged, so the population in the history does not depend on it.
Nm <- t(movement) %*% N_start
Fy <- q_end * effort_end
F_area <- c(sum(Fy[group_area == 1]), sum(Fy[group_area == 2]), sum(Fy[group_area == 3]))
Z <- outer(F_area, sel) + Mmat
g <- c(sum(sel / Z[1, ] * (-expm1(-Z[1, ])) * Nm[1, ] * w),             # 每单位 F 的渔获 | catch per unit F
       sum(sel / Z[2, ] * (-expm1(-Z[2, ])) * Nm[2, ] * w),
       sum(sel / Z[3, ] * (-expm1(-Z[3, ])) * Nm[3, ] * w))
catch_start <- setNames(Fy * g[group_area], groups)   # 四组的平衡渔获 | equilibrium catch of the four groups
t_fraction <- unname(t_share * sum(catch_start[c("WT", "OW", "OI")]) / catch_start[["WT"]])
# 五支船队在历史末年的相对容量（表 3：0.857、0.2、0.1、0.3、0.143）
# relative capacity of the five fleets at the end of the history (Table 3: 0.857, 0.2, 0.1, 0.3, 0.143)
capacity_end <- c(W = effort_end[["WT"]] * (1 - t_fraction), OW = effort_end[["OW"]], OI = effort_end[["OI"]],
                  E = effort_end[["E"]], T = t_fraction * effort_end[["WT"]])
cat("fraction of the capacity in R1 that belongs to fleet T =", t_fraction, "\n"); print(round(capacity_end, 3))

# ---- 4. 平衡渔获的份额：平衡耗竭 0.56 时各船队渔获占比（MP-A、C、D 的分配比例）----
# ---- 4. shares of equilibrium catch: catch shares at equilibrium depletion 0.56 (allocation of MP-A, C, D) ----
equilibrium_catch <- function(scale) {                 # 300 年后的产卵潜力与四组的渔获 | spawning potential and catch of the four groups after 300 years
  N <- N0
  for (i in 1:300) {
    Nm <- t(movement) %*% N
    SB <- as.numeric(Nm %*% (mat * w))
    Fy <- q_end * effort_end * scale
    F_area <- c(sum(Fy[group_area == 1]), sum(Fy[group_area == 2]), sum(Fy[group_area == 3]))
    Z <- outer(F_area, sel) + Mmat
    g <- c(sum(sel / Z[1, ] * (-expm1(-Z[1, ])) * Nm[1, ] * w),     # 每单位 F 的渔获 | catch per unit F
           sum(sel / Z[2, ] * (-expm1(-Z[2, ])) * Nm[2, ] * w),
           sum(sel / Z[3, ] * (-expm1(-Z[3, ])) * Nm[3, ] * w))
    catch <- Fy * g[group_area]                        # Baranov 渔获 | Baranov catch
    rec <- 4 * h * R0 * sum(SB) / (SB0 * (1 - h) + sum(SB) * (5 * h - 1)) * 1
    surv <- Nm * exp(-Z)
    N <- matrix(0, 3, A); N[, 2:A] <- surv[, 1:(A - 1)]; N[, A] <- N[, A] + surv[, A]
    N[, 1] <- rec * recruit_share
  }
  list(SB = SB, catch = setNames(catch, groups))
}
scale <- uniroot(function(x) sum(equilibrium_catch(x)$SB) / SB0 - illustrative_target, c(.001, 3), tol = 1e-8)$root
eq <- equilibrium_catch(scale)
C_target <- sum(eq$catch)
group_share <- eq$catch / C_target                     # 四组在平衡渔获中的份额 | shares of the four groups in equilibrium catch
# WT 组的份额按容量比例分给 W 与 T | the share of group WT is divided between fleets W and T by capacity
share_ref <- setNames(c(group_share[[1]] * (1 - t_fraction), as.numeric(group_share[2:4]), group_share[[1]] * t_fraction), fleets)
managed_share <- sum(share_ref[c("W", "OW")])          # MP 管理的份额（W+OW，不含 T）| share managed through the MP (W+OW, without T)
overlap_effort_cap <- overlap_cap_fraction * sum(capacity_end[c("OW", "OI")])   # MP-D 上限 | MP-D cap
print(round(share_ref, 4))
cat("MP-D overlap effort limit =", overlap_effort_cap, "\n")

cat("04 done\n")
