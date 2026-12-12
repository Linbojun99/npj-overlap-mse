# 03_parameters.R — 操作模型、估计方法与 HCR 的全部参数（表 3、补充表 4–5）
# 03_parameters.R — all parameters of the operating model, estimation method and HCR (Table 3, Supplementary Tables 4–5)

source("R/00_settings.R")

# ---- 1. 生活史：12 个年龄组，末组 12+（SPC 2024 诊断模型）| life history: 12 age classes, last is 12+ (SPC 2024 diagnostic model) ----
bio <- fromJSON(file.path(DATA, "biology_at_age.json"))
mort <- read.csv(file.path(DATA, "natural_mortality_steepness.csv"))
mort <- mort[mort$biology == cfg$biology, ]             # 本配置的 M 与 h | M and h of this configuration
age <- as.integer(bio$age)
A   <- length(age)
w   <- bio$weight_t                                     # 年龄别平均体重（吨）| mean weight at age (t)
mat <- bio$reproductive_potential                       # 性比 × 成熟度 | sex ratio × maturity
M   <- mort$M                                           # 年龄别自然死亡（年⁻¹）| natural mortality at age (yr⁻¹)
h   <- unique(mort$h)                                   # Beverton–Holt 陡度 | steepness
R0  <- 1e6                                              # 未捕捞补充量（数值尺度）| unfished recruitment (numerical scale)
stopifnot(A == 12, length(M) == A, length(h) == 1)

# ---- 2. 选择性：所有船队共用 logistic，中点 3.5 岁（敏感性 2.5、4.5）| selectivity: one logistic for all fleets, midpoint 3.5 (2.5, 4.5) ----
midpoint <- c(common = 3.5, younger = 2.5, older = 4.5)[[cfg$selectivity]]
sel <- plogis((age - midpoint) / .6)

# ---- 3. 三个区域与移动 | three regions and movement ----
# R1 仅 WCPFC 公约区，R2 重疊区，R3 仅 IATTC 公约区（东太）| R1 WCPFC only, R2 overlap area, R3 EPO only
recruit_share <- c(.8, .1, .1)                          # 补充量的区域分配 | regional split of recruitment
# 年移动概率：行 = 出发区，列 = 到达区 | annual movement probabilities: rows = origin, columns = destination
movement_base <- matrix(c(.90, .10, 0,
                          .15, .75, .10,
                          0,   .15, .85), 3, byrow = TRUE)
k_conn <- cfg$connectivity                              # 连通度倍数（0.5、1、2）| connectivity scale (0.5, 1, 2)
movement <- diag(3) + k_conn * (movement_base - diag(3))  # P(k) = I + k (P − I)，方程 4 | equation 4
# S3：环境状态 −1/0/+1 使 R1→R2、R2→R3 的概率各变 ±0.04、±0.03
# S3: state −1/0/+1 shifts the R1→R2 and R2→R3 probabilities by ±0.04 and ±0.03
movement_shift <- k_conn * c(.04, .03)
env_transition <- rbind(c(.4, .5, .1), c(.25, .5, .25), c(.1, .5, .4))   # 行 = 上一年状态 | rows = previous state
estimation_movement <- cfg$estimation_movement          # mean：估计方法用平均移动 | mean: the EM uses mean movement

# ---- 4. 五支船队 | five fleets ----
# W、T：R1。W 为已通过的 MP 管理的渔业（10°S 以南）；T 为赤道至 10°S 的 WCPFC 延绳钓渔业，该 MP 不管理
# OW、OI：R2，分别适用 WCPFC、IATTC 措施；E：R3
# W and T: R1. W is the fisheries that the adopted MP manages (south of 10°S); T is the WCPFC longline fishery
# between the equator and 10°S, which that MP does not manage
# OW and OI: R2 under WCPFC and IATTC measures; E: R3
fleets <- c("W", "OW", "OI", "E", "T")
fleet_area <- c(1L, 2L, 2L, 3L, 1L)
# W 与 T 同在 R1、选择性相同；模型把两者的渔获合为一组观测，因此容量、观测误差与实施误差按四组给出：
# WT（W 与 T 合计）、OW、OI、E
# Fleets W and T fish R1 with the same selectivity, and the model observes their catch as one group, so capacity,
# observation error and implementation error are given for four groups: WT (fleets W and T together), OW, OI and E
groups <- c("WT", "OW", "OI", "E")
group_area <- c(1L, 2L, 2L, 3L)
fleet_group <- c(1L, 2L, 3L, 4L, 1L)                    # 每支船队所在的组 | group of each fleet
effort_end <- c(WT = 1, OW = .2, OI = .1, E = .3)       # 历史末年各组的相对容量 | relative capacity of the groups at the end of the history
# T 的历史渔获占 R1 与 R2 渔获的 12%（WCPFC22-2025-21 第 7 页）；04 由此推得 T 在 R1 容量中的比例（0.143）
# The catch of fleet T is 12% of the catch of R1 and R2 in the history (WCPFC22-2025-21, p. 7); step 04 derives from it
# the fraction of the capacity in R1 that belongs to fleet T (0.143)
t_share <- .12
effort_creep <- 1.01                                    # 可捕系数每年增长 1% | catchability growth 1% per year
capacity_growth <- .03                                  # S4：E 或 T 的容量每年变化 3% | S4: the capacity of fleet E or of fleet T changes by 3% per year

# ---- 5. 时间 | time ----
n_hist <- 30L; n_proj <- 20L                            # 模拟历史 30 年，预测 20 年 | 30-year simulated history, 20-year projection
history_years <- 1995:2024                              # 历史年的日历标签 | calendar labels of the history
evaluation_years <- 11:20                               # 评估期 = 预测第 11–20 年 | evaluation period
cycle <- 3L                                             # 管理期 3 年（CMM 2025-01）| 3-year management period

# ---- 6. HCR（CMM 2025-01 附件 I）| harvest control rule (CMM 2025-01 Annex I) ----
# 控制点（相对资源状态，系数）| control points (relative stock status, scalar)
hcr_points <- rbind(c(.37, .20), c(.94, 1.09), c(1.29, 1.09), c(1.59, 1.29))
hcr_curvature <- 10                                     # 0.37–0.94 之间的指数段 | exponential section between 0.37 and 0.94
change_bounds <- c(.95, 1.10)                           # 渔获最大变幅 −5%/+10% | maximum change in catch, −5%/+10%
state_reference_years <- 2017:2019                      # 相对状态的分母 | denominator of relative status
catch_reference_years <- 2020:2022                      # 基线渔获的年份 | years of the baseline catch
target_relative <- .96                                  # 目标 = 0.96 × 2017–2019 耗竭 | target = 0.96 × 2017–2019 depletion
unfished_window <- 10L                                  # 未捕捞参照：前 10 年平均 | unfished reference: preceding 10-year mean
limit_reference <- .20                                  # 限制参考点 | limit reference point
diagnostic_threshold <- .42                             # 诊断阈值 | diagnostic threshold

# ---- 7. 初始化与估计方法 | initialisation and estimation method ----
start_depletion <- .45                                  # 历史末年的耗竭 | depletion at the end of the history
illustrative_target <- .56                              # 定平衡渔获份额的平衡耗竭 | equilibrium depletion for the shares of equilibrium catch
index_gain <- .5                                        # 估计方法的指数修正权重 | index weight in the estimation method
em_Fmax <- 6                                            # 估计方法的 F 上限 | F bound in the estimation method

# ---- 8. 实施因子 | implementation factors ----
misreporting <- .25                                     # S2：中心 ±25%，每年乘 U(0.5, 1.5) | centre ±25%, times U(0.5, 1.5) each year
n_segments <- 60L                                       # 重疊区容量分为 60 段 | 60 segments of capacity in the overlap area
min_measure_years <- 3L                                 # 至少 3 年才能更换（IATTC C-12-11）| at least 3 years between changes
switch_cost <- .05; switch_intercept <- -2; switch_slope <- 6   # 更换措施的 logit | logit of changing measures
switch_strength <- .3                                   # 概率上限 | probability ceiling
overlap_cap_fraction <- .9448275862068966               # MP-D 重疊区努力量限制 / 容量 | MP-D overlap effort limit / capacity

# ---- 9. 误差（参考配置为零）| errors (zero in the reference case) ----
# 对数正态乘子 exp(σz − σ²/2)，均值为 1 | lognormal multipliers with mean one
if (cfg$errors == "illustrative") {
  sigma_R <- .4; sigma_catch <- .05; sigma_index <- .15; sigma_impl <- .10
} else {
  sigma_R <- 0;  sigma_catch <- 0;   sigma_index <- 0;   sigma_impl <- 0
}

# ---- 10. 四个候选 MP | four candidate MPs ----
mps <- c("MP-A WCPFC TAC", "MP-B TAC for all five fleets", "MP-C TAC with deduction", "MP-D overlap effort limit")

# ---- 11. 查看 | look ----
print(data.frame(age, weight_t = w, maturity = round(mat, 4), M, selectivity = round(sel, 4)))
cat("steepness h =", h, "| adult mean M (ages 4–12) =", round(mean(M[4:12]), 4), "\n")
print(movement)
cat("03 done: CONFIG =", CONFIG, "\n")
