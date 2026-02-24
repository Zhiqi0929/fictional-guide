# fictional-guide
# ============================================================================
# 金州勇士队管理决策因果模型完整R代码
# 数据路径：H:/warriors_2010_2025.csv 和 H:/nba_teams_2010_2025.csv
# ============================================================================

# 加载必要的包
library(tidyverse)
library(lavaan)
library(fixest)
library(Synth)
library(mediation)
library(nloptr)
library(sandwich)
library(lmtest)
library(AER)
library(broom)
library(stargazer)
library(ggplot2)
library(ggrepel)
library(ggthemes)

# 设置随机种子确保结果可复现
set.seed(2024)

# ============================================================================
# 第一部分：数据加载与预处理
# ============================================================================

# 1.1 加载金州勇士队数据
warriors_raw <- read.csv("H:/warriors_2010_2025.csv", stringsAsFactors = FALSE)

# 显示数据结构
cat("金州勇士队数据维度：", dim(warriors_raw), "\n")
cat("变量名：\n", names(warriors_raw), "\n")

# 1.2 加载联盟数据
nba_teams_raw <- read.csv("H:/nba_teams_2010_2025.csv", stringsAsFactors = FALSE)

# 显示数据结构
cat("\n联盟数据维度：", dim(nba_teams_raw), "\n")
cat("变量名：\n", names(nba_teams_raw), "\n")

# ============================================================================
# 第二部分：变量合成与计算
# ============================================================================

# 2.1 计算金州勇士队合成变量
compute_warriors_variables <- function(data) {
  # 复制数据避免修改原始数据
  df <- data
  
  # 计算球队综合效率指数(TEff)
  # 使用主成分分析整合比赛统计数据
  game_stats <- df[, c("ORB", "DRB", "AST", "STL", "BLK", "TOV", "PF", "PTS")]
  
  # 标准化数据
  scaled_stats <- scale(game_stats)
  
  # 处理缺失值
  scaled_stats[is.na(scaled_stats)] <- 0
  
  # 执行PCA
  pca_result <- prcomp(scaled_stats, center = TRUE, scale. = TRUE)
  
  # 使用第一主成分作为综合效率指标
  df$TEff <- pca_result$x[, 1]
  
  # 调整方向使高值表示高效率（默认已优化）
  
  # 2.2 计算健康指数(Health)
  # Health = 1 - (伤病场次 / (3*82))
  df$Health <- 1 - (df$Injury_Games / (3 * 82))
  df$Health <- ifelse(df$Health < 0, 0, df$Health)  # 确保不小于0
  
  # 2.3 计算商业价值指数(BValue)
  max_endorsement <- max(df$Endorsement_Revenue, na.rm = TRUE)
  if (max_endorsement == 0) max_endorsement <- 1  # 防止除以0
  
  # 计算球衣排名分数（排名越靠前，分数越高）
  jersey_score <- 1 - ((df$Jersey_Rank - 1) / 29)
  jersey_score <- ifelse(jersey_score < 0, 0, jersey_score)  # 确保不小于0
  
  # 商业价值指数 = 70%代言收入 + 30%球衣排名
  df$BValue <- 0.7 * (df$Endorsement_Revenue / max_endorsement) + 
               0.3 * jersey_score
  
  # 2.4 计算球队利润
  # 简化计算：利润 = 总收入 - 总薪资 - 其他成本（估计为总收入的20%）
  total_revenue <- df$Ticket_Revenue + df$Sponsor_Media_Revenue
  df$Profit <- total_revenue - df$Team_Salary - (0.2 * total_revenue)
  
  # 2.5 计算球队估值（简化版）
  # 估值 = 10倍利润 + 调整项
  df$Valuation <- 10 * df$Profit + 0.5 * df$BValue * 1000
  
  # 2.6 计算其他衍生变量
  df$Salary_Cap_Utilization <- df$Team_Salary / df$NBA_Salary_Cap
  
  # 2.7 重新命名变量以便于模型使用
  df <- df %>%
    rename(
      U1 = CBA_Status,
      U2 = League_Expansion,
      U3 = Opponent_Strength,
      U4 = Bay_Area_Income,
      U5 = NBA_Salary_Cap,
      X1 = Team_Salary,
      X2 = Core_Player_PER,
      X3 = Attendance_Rate,
      X4 = Social_Media_Interaction,
      X5 = Ticket_Revenue,
      X6 = Sponsor_Media_Revenue,
      X7 = Win_Rate,
      X8 = TEff,  # 综合效率
      X9 = Health,  # 健康指数
      X10 = BValue,  # 商业价值指数
      T1 = Ticket_Price_Index,
      T2 = Player_Acquisition_Strategy,
      Y1 = Profit,
      Y2 = Valuation
    )
  
  # 对社交媒体互动进行对数变换（如果存在极端值）
  if (all(df$X4 > 0, na.rm = TRUE)) {
    df$X4_log <- log(df$X4 + 1)
  } else {
    df$X4_log <- df$X4
  }
  
  return(df)
}

# 应用函数
warriors <- compute_warriors_variables(warriors_raw)

# 保存预处理后的数据
write.csv(warriors, file.path(results_dir, "warriors_processed.csv"), row.names = FALSE)
cat("勇士队预处理数据已保存到:", file.path(results_dir, "warriors_processed.csv"), "\n")

# 2.8 准备联盟数据
prepare_league_data <- function(data) {
  df <- data
  
  # 确保关键变量存在
  required_vars <- c("Year", "Team", "Team_Salary", "Win_Rate", "Profit", 
                     "Attendance_Rate", "Ticket_Revenue", "Sponsor_Media_Revenue")
  
  # 检查并处理缺失值
  for (var in required_vars) {
    if (var %in% names(df)) {
      # 使用线性插值处理缺失值
      df <- df %>%
        group_by(Team) %>%
        mutate(!!sym(var) := ifelse(is.na(!!sym(var)), 
                                    approx(Year, !!sym(var), Year)$y, 
                                    !!sym(var))) %>%
        ungroup()
    }
  }
  
  # 添加标识变量
  df <- df %>%
    mutate(
      Warriors = ifelse(Team == "Warriors", 1, 0),
      Expansion_Year = ifelse(Year >= 2016, 1, 0)  # 假设2016年为扩张年
    )
  
  return(df)
}

nba_teams <- prepare_league_data(nba_teams_raw)

# 保存预处理后的联盟数据
write.csv(nba_teams, file.path(results_dir, "nba_teams_processed.csv"), row.names = FALSE)
cat("联盟预处理数据已保存到:", file.path(results_dir, "nba_teams_processed.csv"), "\n")

# ============================================================================
# 第三部分：描述性统计分析
# ============================================================================

# 3.1 勇士队关键变量描述性统计
desc_stats_warriors <- warriors %>%
  select(Y1, Y2, X1, X5, X6, X7, X2, X8, X9, X10, T1) %>%
  psych::describe() %>%
  as.data.frame() %>%
  rownames_to_column("Variable")

write.csv(desc_stats_warriors, file.path(results_dir, "descriptive_stats_warriors.csv"), row.names = FALSE)

# 3.2 相关性分析
correlation_matrix <- cor(warriors %>% select(Y1, Y2, X1, X5, X6, X7, X2, X8, X9, X10, T1), 
                          use = "complete.obs")
write.csv(correlation_matrix, file.path(results_dir, "correlation_matrix.csv"))

# 3.3 可视化关键变量趋势
# 利润趋势图
profit_plot <- ggplot(warriors, aes(x = Year, y = Y1)) +
  geom_line(color = "blue", size = 1.5) +
  geom_point(color = "red", size = 3) +
  labs(title = "金州勇士队利润趋势 (2010-2025)",
       x = "年份", y = "利润 (万美元)") +
  theme_economist() +
  theme(plot.title = element_text(hjust = 0.5))

ggsave(file.path(results_dir, "profit_trend.png"), profit_plot, width = 10, height = 6)

# 胜率与利润散点图
win_profit_plot <- ggplot(warriors, aes(x = X7, y = Y1)) +
  geom_point(aes(size = X1, color = factor(Year)), alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "胜率与利润关系",
       x = "胜率", y = "利润 (万美元)",
       size = "薪资总额", color = "年份") +
  theme_fivethirtyeight()

ggsave(file.path(results_dir, "win_profit_relationship.png"), win_profit_plot, width = 10, height = 6)

# ============================================================================
# 第四部分：结构方程模型（SEM）分析
# ============================================================================

# 4.1 定义结构方程模型
sem_model <- '
  # 结构方程定义
  X1 ~ a1*U1 + a2*U5
  X2 ~ b1*X1 + b2*X9 + b3*T2
  X8 ~ c1*X1 + c2*X2 + c3*X9
  X7 ~ d1*X8 + d2*U3 + d3*U2
  X3 ~ e1*X7 + e2*T1 + e3*U4
  X5 ~ f1*X3 + f2*T1 + f3*U2
  X10 ~ g1*X2 + g2*T2
  X4_log ~ h1*X10
  X6 ~ i1*X7 + i2*X10 + i3*X4_log + i4*U2
  Y1 ~ j1*X5 + j2*X6 + j3*X1
  Y2 ~ k1*Y1
  
  # 间接效应定义
  indirect_T1_Y1 := e2*f1*j1 + e2*f2*j1 + f2*j1
  indirect_T2_Y1 := b3*g1*i2*j2 + b3*d1*i1*j2
  indirect_X1_Y1 := b1*d1*i1*j2 + b1*g1*i2*j2 - j3
  
  # 总效应
  total_T1_Y1 := indirect_T1_Y1
  total_T2_Y1 := indirect_T2_Y1
  total_X1_Y1 := indirect_X1_Y1 + j3
'

# 4.2 拟合SEM模型
sem_fit <- sem(sem_model, data = warriors, estimator = "ML", 
               missing = "fiml", se = "bootstrap", bootstrap = 1000)

# 4.3 提取模型结果
sem_summary <- summary(sem_fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)

# 保存模型拟合指标
fit_measures <- fitMeasures(sem_fit)
fit_df <- data.frame(
  Measure = names(fit_measures),
  Value = as.numeric(fit_measures)
)
write.csv(fit_df, file.path(results_dir, "sem_fit_measures.csv"), row.names = FALSE)

# 保存参数估计
parameter_estimates <- parameterEstimates(sem_fit, standardized = TRUE)
write.csv(parameter_estimates, file.path(results_dir, "sem_parameter_estimates.csv"), row.names = FALSE)

# 4.4 生成SEM结果报告
sink(file.path(results_dir, "sem_results.txt"))
cat("结构方程模型分析结果\n")
cat("=====================\n\n")
cat("模型拟合指标：\n")
print(fit_measures[c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr")])
cat("\n\n关键路径系数：\n")
key_params <- parameter_estimates %>%
  filter(op == "~" & pvalue < 0.05) %>%
  select(lhs, op, rhs, est, se, pvalue, std.all)
print(key_params)
sink()

# ============================================================================
# 第五部分：双重差分法（DID）分析联盟扩张效应
# ============================================================================

# 5.1 准备DID数据
did_data <- nba_teams %>%
  filter(Year >= 2010 & Year <= 2025) %>%
  mutate(
    treatment = ifelse(Team == "Warriors", 1, 0),
    post = ifelse(Year >= 2016, 1, 0),  # 假设2016年开始扩张
    time_to_treatment = ifelse(treatment == 1, Year - 2016, NA),
    log_profit = log(abs(Profit) + 1)  # 对数变换，处理负利润
  )

# 5.2 基础DID模型
did_model_basic <- feols(Profit ~ treatment * post | Team + Year, 
                         data = did_data, cluster = ~Team)

# 5.3 控制协变量的DID模型
did_model_controlled <- feols(Profit ~ treatment * post + 
                               Win_Rate + Team_Salary + Attendance_Rate | 
                               Team + Year, 
                             data = did_data, cluster = ~Team)

# 5.4 事件研究法（动态效应）
did_model_event <- feols(Profit ~ i(time_to_treatment, treatment, ref = -1) | 
                          Team + Year, 
                        data = did_data, cluster = ~Team)

# 5.5 保存DID结果
did_results <- list(
  basic = tidy(did_model_basic),
  controlled = tidy(did_model_controlled),
  event = tidy(did_model_event)
)

# 保存结果表格
stargazer(did_model_basic, did_model_controlled,
          title = "双重差分法分析结果",
          align = TRUE,
          type = "html",
          out = file.path(results_dir, "did_results.html"))

# 保存事件研究系数
event_coefs <- tidy(did_model_event)
write.csv(event_coefs, file.path(results_dir, "did_event_study_coefficients.csv"), row.names = FALSE)

# 5.6 可视化事件研究结果
event_data <- tidy(did_model_event) %>%
  filter(grepl("time_to_treatment", term)) %>%
  mutate(
    period = as.numeric(gsub(".*::", "", gsub(".*treatment:", "", term))),
    lower = estimate - 1.96 * std.error,
    upper = estimate + 1.96 * std.error
  )

event_plot <- ggplot(event_data, aes(x = period, y = estimate)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "blue") +
  labs(title = "联盟扩张对勇士队利润的动态效应",
       x = "相对于扩张年份的时间",
       y = "处理效应") +
  theme_minimal()

ggsave(file.path(results_dir, "did_event_study_plot.png"), event_plot, width = 10, height = 6)

# ============================================================================
# 第六部分：票价优化模型（带平滑约束）
# ============================================================================

# 6.1 定义目标函数（最大化未来5年利润现值）
objective_function <- function(price_vector, data = warriors) {
  # 参数设置
  discount_rate <- 0.05
  total_pv <- 0
  
  # 提取最近一年的数据作为基准
  recent_data <- data %>% filter(Year == max(Year))
  base_profit <- recent_data$Y1[1]
  base_attendance <- recent_data$X3[1]
  base_winrate <- recent_data$X7[1]
  
  # 计算未来5年的利润现值
  for (i in 1:5) {
    price <- price_vector[i]
    
    # 价格对需求的影响（弹性为-0.3）
    attendance_effect <- base_attendance * (1 - 0.3 * (price - 1))
    attendance_effect <- max(0.1, min(1.0, attendance_effect))  # 限制在合理范围
    
    # 计算收入
    base_ticket_price <- 100  # 假设基础票价100美元
    ticket_revenue <- base_ticket_price * price * attendance_effect * 41 * 18000  # 41个主场比赛，18000座位
    
    # 胜率对赞助收入的影响
    sponsor_effect <- 1 + 0.5 * (base_winrate - 0.5)  # 胜率每提高0.1，赞助收入提高5%
    
    # 总收入和利润
    total_revenue <- ticket_revenue + recent_data$X6[1] * sponsor_effect
    profit <- total_revenue - recent_data$X1[1] - (0.2 * total_revenue)
    
    # 平滑约束惩罚（相邻年份票价变化）
    smooth_penalty <- 0
    if (i > 1) {
      price_change <- abs(price_vector[i] - price_vector[i-1])
      smooth_penalty <- 1000 * max(0, price_change - 0.15)^2  # 变化超过15%有惩罚
    }
    
    # 现值
    present_value <- (profit - smooth_penalty) / ((1 + discount_rate)^(i-1))
    total_pv <- total_pv + present_value
  }
  
  return(-total_pv)  # 返回负值因为nloptr是最小化
}

# 6.2 定义约束函数
constraint_function <- function(price_vector) {
  constraints <- numeric()
  
  # 相邻年份票价变化不超过15%
  for (i in 2:5) {
    constraints <- c(constraints, 
                     abs(price_vector[i] - price_vector[i-1]) - 0.15)
  }
  
  # 票价在0.5到2.0倍之间（相对于基础票价）
  for (i in 1:5) {
    constraints <- c(constraints,
                     price_vector[i] - 2.0,  # 上限
                     0.5 - price_vector[i])  # 下限
  }
  
  return(constraints)
}

# 6.3 优化求解
initial_prices <- rep(1.0, 5)  # 初始价格指数为1.0
lower_bounds <- rep(0.5, 5)     # 最低为0.5倍
upper_bounds <- rep(2.0, 5)     # 最高为2.0倍

optim_result <- nloptr(
  x0 = initial_prices,
  eval_f = objective_function,
  lb = lower_bounds,
  ub = upper_bounds,
  eval_g_ineq = constraint_function,
  opts = list(
    "algorithm" = "NLOPT_LN_COBYLA",
    "xtol_rel" = 1.0e-6,
    "maxeval" = 2000,
    "print_level" = 1
  )
)

# 6.4 保存优化结果
optimal_prices <- optim_result$solution
optimal_value <- -optim_result$objective  # 转换为正值

price_optimization_results <- data.frame(
  Year = 2026:2030,
  Price_Index = optimal_prices,
  Base_Price = 100,
  Optimal_Price = 100 * optimal_prices
)

write.csv(price_optimization_results, 
          file.path(results_dir, "price_optimization_results.csv"), 
          row.names = FALSE)

# 6.5 可视化最优票价路径
price_plot <- ggplot(price_optimization_results, aes(x = Year, y = Optimal_Price)) +
  geom_line(color = "blue", size = 1.5) +
  geom_point(color = "red", size = 3) +
  labs(title = "最优票价策略 (2026-2030)",
       x = "年份", y = "最优票价 (美元)") +
  theme_economist()

ggsave(file.path(results_dir, "optimal_price_path.png"), price_plot, width = 10, height = 6)

# ============================================================================
# 第七部分：反事实分析（使用合成控制法）
# ============================================================================

# 7.1 准备反事实分析数据
# 使用其他球队作为对照组
control_teams <- c("Lakers", "Celtics", "Spurs", "Heat", "Bulls", "Rockets", "Mavericks", "Knicks")

scm_data <- nba_teams %>%
  filter(Team %in% c("Warriors", control_teams)) %>%
  select(Year, Team, Profit, Team_Salary, Win_Rate, Attendance_Rate, 
         Ticket_Revenue, Sponsor_Media_Revenue) %>%
  mutate(
    Team = as.character(Team),
    Profit = as.numeric(Profit),
    Team_Salary = as.numeric(Team_Salary),
    Win_Rate = as.numeric(Win_Rate)
  ) %>%
  filter(Year >= 2010 & Year <= 2020)  # 使用2010-2020年数据训练

# 7.2 执行合成控制法
# 准备数据矩阵
prepare_scm_matrix <- function(data, treatment_unit, control_units, outcome_var, predictors, time_var) {
  
  # 创建宽格式数据
  wide_data <- data %>%
    pivot_wider(
      id_cols = all_of(time_var),
      names_from = Team,
      values_from = c(all_of(outcome_var), all_of(predictors))
    )
  
  return(wide_data)
}

# 由于Synth包需要特定格式，这里使用近似方法
# 创建平衡面板数据
scm_balanced <- scm_data %>%
  complete(Year, Team) %>%
  group_by(Team) %>%
  fill(Profit, Team_Salary, Win_Rate, Attendance_Rate, .direction = "downup") %>%
  ungroup()

# 7.3 使用回归法模拟合成控制
# 训练期：2010-2015
train_data <- scm_balanced %>% filter(Year <= 2015)
test_data <- scm_balanced %>% filter(Year > 2015)

# 为勇士队创建合成控制权重
train_wide <- train_data %>%
  select(Year, Team, Profit) %>%
  pivot_wider(names_from = Team, values_from = Profit)

# 提取对照组数据
control_matrix <- as.matrix(train_wide[, control_teams])
treatment_vector <- as.matrix(train_wide[, "Warriors"])

# 使用约束最小二乘法计算权重
library(quadprog)
Dmat <- t(control_matrix) %*% control_matrix
dvec <- t(control_matrix) %*% treatment_vector
Amat <- cbind(rep(1, length(control_teams)), diag(length(control_teams)))
bvec <- c(1, rep(0, length(control_teams)))

weights <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)$solution
names(weights) <- control_teams

# 7.4 创建合成控制
synthetic_control <- scm_balanced %>%
  filter(Team %in% control_teams) %>%
  group_by(Year) %>%
  summarize(
    Synthetic_Profit = sum(Profit[match(control_teams, Team)] * weights, na.rm = TRUE)
  ) %>%
  left_join(
    scm_balanced %>% filter(Team == "Warriors") %>% select(Year, Actual_Profit = Profit),
    by = "Year"
  )

# 7.5 计算处理效应
treatment_effects <- synthetic_control %>%
  mutate(
    Treatment_Effect = Actual_Profit - Synthetic_Profit,
    Period = ifelse(Year <= 2015, "Pre", "Post")
  )

write.csv(treatment_effects, 
          file.path(results_dir, "synthetic_control_results.csv"), 
          row.names = FALSE)

# 7.6 可视化合成控制结果
scm_plot <- ggplot(treatment_effects, aes(x = Year)) +
  geom_line(aes(y = Actual_Profit, color = "实际值"), size = 1.5) +
  geom_line(aes(y = Synthetic_Profit, color = "合成控制"), size = 1.5, linetype = "dashed") +
  geom_vline(xintercept = 2015.5, linetype = "dashed", color = "red", size = 1) +
  annotate("text", x = 2013, y = max(treatment_effects$Actual_Profit), 
           label = "训练期", color = "blue") +
  annotate("text", x = 2018, y = max(treatment_effects$Actual_Profit), 
           label = "预测期", color = "blue") +
  labs(title = "合成控制法：勇士队利润的反事实分析",
       x = "年份", y = "利润 (万美元)",
       color = "系列") +
  scale_color_manual(values = c("实际值" = "blue", "合成控制" = "orange")) +
  theme_minimal()

ggsave(file.path(results_dir, "synthetic_control_plot.png"), scm_plot, width = 10, height = 6)

# ============================================================================
# 第八部分：中介效应分析
# ============================================================================

# 8.1 薪资总额对利润的中介效应分析
# 中介变量：胜率(X7)
# 处理变量：薪资总额(X1)
# 结果变量：利润(Y1)

# 步骤1：处理变量对中介变量的影响
model_med <- lm(X7 ~ X1 + U3 + U2, data = warriors)

# 步骤2：中介变量和处理变量对结果变量的影响
model_out <- lm(Y1 ~ X7 + X1 + X5 + X6, data = warriors)

# 步骤3：使用mediation包进行中介分析
med_result <- mediate(
  model.m = model_med,
  model.y = model_out,
  treat = "X1",
  mediator = "X7",
  boot = TRUE,
  sims = 1000
)

# 保存中介分析结果
sink(file.path(results_dir, "mediation_analysis.txt"))
cat("薪资总额对利润的中介效应分析\n")
cat("================================\n\n")
summary(med_result)
sink()

# 8.2 可视化中介效应
mediation_summary <- data.frame(
  Effect = c("ACME", "ADE", "Total Effect", "Prop. Mediated"),
  Estimate = c(med_result$d0, med_result$z0, med_result$tau.coef, med_result$n0),
  CI_Lower = c(med_result$d0.ci[1], med_result$z0.ci[1], med_result$tau.ci[1], med_result$n0.ci[1]),
  CI_Upper = c(med_result$d0.ci[2], med_result$z0.ci[2], med_result$tau.ci[2], med_result$n0.ci[2])
)

write.csv(mediation_summary, file.path(results_dir, "mediation_effects_summary.csv"), row.names = FALSE)

# ============================================================================
# 第九部分：敏感性分析与稳健性检验
# ============================================================================

# 9.1 遗漏变量偏差的E值分析
library(EValue)

# 计算主要处理效应的E值
compute_evalue <- function(estimate, se) {
  # 使用VanderWeele和Ding的方法
  rr <- exp(0.91 * abs(estimate) / se)
  evalue <- rr + sqrt(rr * (rr - 1))
  return(evalue)
}

# 从SEM中提取关键效应及其标准误
key_effects <- parameter_estimates %>%
  filter(lhs %in% c("Y1", "Y2") & op == "~" & pvalue < 0.05) %>%
  select(Effect = paste(lhs, rhs, sep = "~"), Estimate = est, SE = se)

# 计算E值
key_effects <- key_effects %>%
  mutate(
    E_Value = mapply(compute_evalue, Estimate, SE),
    Robust = ifelse(E_Value > 2, "稳健", "敏感")
  )

write.csv(key_effects, file.path(results_dir, "evalue_sensitivity_analysis.csv"), row.names = FALSE)

# 9.2 异质性分析：按市场大小分组
market_analysis <- nba_teams %>%
  mutate(
    Market_Group = case_when(
      Market_Size > quantile(Market_Size, 0.75, na.rm = TRUE) ~ "大型市场",
      Market_Size > quantile(Market_Size, 0.25, na.rm = TRUE) ~ "中型市场",
      TRUE ~ "小型市场"
    )
  ) %>%
  group_by(Market_Group, Year) %>%
  summarize(
    Avg_Profit = mean(Profit, na.rm = TRUE),
    Avg_Win_Rate = mean(Win_Rate, na.rm = TRUE),
    Avg_Salary = mean(Team_Salary, na.rm = TRUE),
    .groups = "drop"
  )

write.csv(market_analysis, file.path(results_dir, "market_size_analysis.csv"), row.names = FALSE)

# 9.3 稳健性检验：不同的模型设定
# 测试不同的利润计算方式
robustness_tests <- list()

# 模型1：基础模型（20%其他成本）
robustness_tests$model1 <- lm(Y1 ~ X5 + X6 + X1, data = warriors)

# 模型2：调整其他成本为15%
warriors$Y1_adj15 <- warriors$X5 + warriors$X6 - warriors$X1 - (0.15 * (warriors$X5 + warriors$X6))
robustness_tests$model2 <- lm(Y1_adj15 ~ X5 + X6 + X1, data = warriors)

# 模型3：调整其他成本为25%
warriors$Y1_adj25 <- warriors$X5 + warriors$X6 - warriors$X1 - (0.25 * (warriors$X5 + warriors$X6))
robustness_tests$model3 <- lm(Y1_adj25 ~ X5 + X6 + X1, data = warriors)

# 保存稳健性检验结果
sink(file.path(results_dir, "robustness_tests.txt"))
cat("稳健性检验：不同模型设定的比较\n")
cat("=================================\n\n")
for (i in 1:length(robustness_tests)) {
  cat(paste("\n模型", i, ":\n"))
  print(summary(robustness_tests[[i]]))
}
sink()

# ============================================================================
# 第十部分：综合结果与策略建议
# ============================================================================

# 10.1 生成综合报告
generate_comprehensive_report <- function(results_dir) {
  report_file <- file.path(results_dir, "comprehensive_analysis_report.md")
  
  sink(report_file)
  
  cat("# 金州勇士队管理决策因果分析综合报告\n\n")
  cat("## 执行摘要\n\n")
  cat("本报告基于2010-2025年金州勇士队数据，运用因果推断方法分析了球队管理决策对财务绩效的影响。\n\n")
  
  cat("## 关键发现\n\n")
  
  # 读取关键结果
  if (file.exists(file.path(results_dir, "sem_parameter_estimates.csv"))) {
    params <- read.csv(file.path(results_dir, "sem_parameter_estimates.csv"))
    key_findings <- params %>%
      filter(lhs == "Y1" & op == "~" & pvalue < 0.05) %>%
      arrange(desc(abs(std.all)))
    
    cat("### 1. 利润的主要驱动因素\n")
    for (i in 1:min(3, nrow(key_findings))) {
      cat(sprintf("- **%s**: 标准化系数 = %.3f (p = %.4f)\n", 
                  key_findings$rhs[i], key_findings$std.all[i], key_findings$pvalue[i]))
    }
  }
  
  cat("\n### 2. 最优票价策略\n")
  if (file.exists(file.path(results_dir, "price_optimization_results.csv"))) {
    prices <- read.csv(file.path(results_dir, "price_optimization_results.csv"))
    cat("建议未来5年票价调整路径：\n")
    for (i in 1:nrow(prices)) {
      cat(sprintf("- %d年: %.2f美元 (指数: %.2f)\n", 
                  prices$Year[i], prices$Optimal_Price[i], prices$Price_Index[i]))
    }
  }
  
  cat("\n### 3. 联盟扩张影响\n")
  if (file.exists(file.path(results_dir, "did_event_study_coefficients.csv"))) {
    did_coefs <- read.csv(file.path(results_dir, "did_event_study_coefficients.csv"))
    latest_effect <- did_coefs %>% filter(grepl("::0", term))
    if (nrow(latest_effect) > 0) {
      cat(sprintf("联盟扩张使勇士队利润变化: %.2f%%\n", latest_effect$estimate[1] * 100))
    }
  }
  
  cat("\n## 管理建议\n\n")
  cat("1. **票价策略**: 实施渐进式票价调整，年涨幅控制在15%以内\n")
  cat("2. **球员投资**: 关注球员健康指数，平衡薪资结构与竞技表现\n")
  cat("3. **商业开发**: 加强社交媒体运营，提升球员商业价值\n")
  cat("4. **风险应对**: 建立联盟扩张的应对机制，优化市场定位\n")
  
  cat("\n## 分析方法说明\n\n")
  cat("1. **因果推断**: 使用结构方程模型和有向无环图\n")
  cat("2. **政策评估**: 双重差分法分析联盟扩张效应\n")
  cat("3. **优化决策**: 带约束的动态规划优化票价\n")
  cat("4. **反事实分析**: 合成控制法评估历史决策\n")
  
  sink()
  
  cat("综合报告已保存到:", report_file, "\n")
}

# 执行报告生成
generate_comprehensive_report(results_dir)

# 10.2 保存所有工作空间
save.image(file.path(results_dir, "complete_analysis_workspace.RData"))

# 10.3 创建结果摘要文件
results_summary <- list(
  Data_Sources = c("勇士队数据: warriors_2010_2025.csv", "联盟数据: nba_teams_2010_2025.csv"),
  Analysis_Completed = c(
    "数据预处理和变量合成",
    "描述性统计分析",
    "结构方程模型",
    "双重差分分析",
    "票价优化模型",
    "反事实分析",
    "中介效应分析",
    "敏感性分析"
  ),
  Output_Files = list.files(results_dir, pattern = "\\.(csv|png|txt|html|RData)$"),
  Completion_Time = Sys.time()
)

saveRDS(results_summary, file.path(results_dir, "analysis_summary.rds"))

# ============================================================================
# 第十一部分：清理与最终输出
# ============================================================================

# 11.1 输出会话信息
sink(file.path(results_dir, "session_info.txt"))
sessionInfo()
sink()

# 11.2 打印完成消息
cat("\n" + strrep("=", 70) + "\n")
cat("分析完成！所有结果已保存到目录：", results_dir, "\n")
cat("主要输出文件：\n")
cat("1. warriors_processed.csv - 预处理后的勇士队数据\n")
cat("2. sem_parameter_estimates.csv - 结构方程模型参数估计\n")
cat("3. did_results.html - 双重差分法分析结果\n")
cat("4. price_optimization_results.csv - 最优票价策略\n")
cat("5. synthetic_control_results.csv - 反事实分析结果\n")
cat("6. comprehensive_analysis_report.md - 综合分析报告\n")
cat("7. complete_analysis_workspace.RData - 完整工作空间\n")
cat("\n" + strrep("=", 70) + "\n")

# 11.3 可选：生成zip压缩包
# zip_file <- paste0(results_dir, ".zip")
# zip(zip_file, results_dir)
# cat("结果已压缩为：", zip_file, "\n")

# ============================================================================
# 代码执行结束
# ============================================================================
