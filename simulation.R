# 完整的CAT算法终止规则比较模拟 - 300考生50次重复版本
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)

# 1. 读取题库数据
read_item_bank <- function(file_path) {
  data <- read_excel(file_path)
  
  item_bank <- list()
  for (i in 1:nrow(data)) {
    item_bank[[i]] <- list(
      id = data$题号[i],
      content = data$题目[i],
      difficulty = data$难度[i],
      correct_answer = as.character(data$答案[i]),
      answer_analysis = data$`答案与解析`[i]
    )
  }
  return(item_bank)
}

# 2. EAP估计函数
eap_estimation <- function(responses, difficulties) {
  d <- -difficulties
  a <- rep(1, length(difficulties))
  c <- rep(0, length(difficulties))
  
  posterior_dist <- function(theta, d, a, c, responses) {
    pd <- dnorm(theta)
    for (i in 1:length(responses)) {
      z <- a[i] * theta + d[i]
      p_correct <- 1 / (1 + exp(-z))
      if (responses[i]) {
        pd <- pd * p_correct
      } else {
        pd <- pd * (1 - p_correct)
      }
    }
    return(pd)
  }
  
  theta_grid <- seq(-6, 6, 0.2)
  posterior_values <- sapply(theta_grid, function(theta) {
    posterior_dist(theta, d, a, c, responses)
  })
  
  eap <- sum(posterior_values * theta_grid) / sum(posterior_values)
  psd <- sqrt(sum(posterior_values * (theta_grid - eap)^2) / sum(posterior_values))
  
  return(list(theta_hat = eap, se = psd))
}

# 3. CAT算法核心函数
select_next_item <- function(remaining_items, current_ability) {
  if (length(remaining_items) == 0) return(NULL)
  difficulties <- sapply(remaining_items, function(item) item$difficulty)
  best_index <- which.min(abs(difficulties - current_ability))
  return(remaining_items[[best_index]])
}

select_initial_item <- function(item_bank) {
  difficulties <- sapply(item_bank, function(item) item$difficulty)
  initial_index <- which.min(abs(difficulties))
  return(item_bank[[initial_index]])
}

# 4. 不同终止规则
should_stop_fixed_length_10 <- function(se, items_answered, max_items = 10) {
  items_answered >= max_items
}

should_stop_fixed_length_15 <- function(se, items_answered, max_items = 15) {
  items_answered >= max_items
}

should_stop_precision_04 <- function(se, items_answered, se_threshold = 0.4, max_items = 37) {
  se < se_threshold || items_answered >= max_items
}

should_stop_precision_045 <- function(se, items_answered, se_threshold = 0.45, max_items = 37) {
  se < se_threshold || items_answered >= max_items
}

should_stop_composite_04_25 <- function(se, items_answered, se_threshold = 0.4, max_items = 25) {
  se < se_threshold || items_answered >= max_items
}

should_stop_composite_05_25 <- function(se, items_answered, se_threshold = 0.5, max_items = 25) {
  se < se_threshold || items_answered >= max_items
}

# 5. CAT模拟函数（优化版，关闭绘图功能）
run_cat_simulation_fast <- function(item_bank, true_ability, stop_rule, rule_params) {
  
  # 初始化
  remaining_items <- item_bank
  answered_items <- list()
  responses <- logical(0)
  difficulties <- numeric(0)
  
  # 选择初始题
  current_item <- select_initial_item(item_bank)
  remaining_items <- remaining_items[sapply(remaining_items, function(x) x$id != current_item$id)]
  
  # CAT主循环
  max_items <- ifelse(!is.null(rule_params$max_items), rule_params$max_items, 37)
  
  for (step in 1:max_items) {
    # 模拟答题（基于真实能力和题目难度）
    prob_correct <- 1 / (1 + exp(-(true_ability - current_item$difficulty)))
    is_correct <- runif(1) < prob_correct
    
    # 记录答题结果
    answered_items <- c(answered_items, list(current_item))
    responses <- c(responses, is_correct)
    difficulties <- c(difficulties, current_item$difficulty)
    
    # 更新能力估计
    estimation <- eap_estimation(responses, difficulties)
    current_ability_est <- estimation$theta_hat
    current_se <- estimation$se
    
    # 检查终止条件
    should_stop <- switch(stop_rule,
                          "fixed_length_10" = should_stop_fixed_length_10(current_se, step, rule_params$max_items),
                          "fixed_length_15" = should_stop_fixed_length_15(current_se, step, rule_params$max_items),
                          "precision_04" = should_stop_precision_04(current_se, step, rule_params$se_threshold, rule_params$max_items),
                          "precision_045" = should_stop_precision_045(current_se, step, rule_params$se_threshold, rule_params$max_items),
                          "composite_04_25" = should_stop_composite_04_25(current_se, step, rule_params$se_threshold, rule_params$max_items),
                          "composite_05_25" = should_stop_composite_05_25(current_se, step, rule_params$se_threshold, rule_params$max_items)
    )
    
    if (should_stop) {
      break
    }
    
    # 选择下一题
    if (length(remaining_items) > 0) {
      current_item <- select_next_item(remaining_items, current_ability_est)
      if (is.null(current_item)) break
      remaining_items <- remaining_items[sapply(remaining_items, function(x) x$id != current_item$id)]
    } else {
      break
    }
  }
  
  # 计算误差指标
  bias <- current_ability_est - true_ability
  abs_error <- abs(bias)
  sq_error <- bias^2
  
  # 返回结果
  return(list(
    true_ability = true_ability,
    final_ability = current_ability_est,
    final_se = current_se,
    items_answered = length(answered_items),
    bias = bias,
    abs_error = abs_error,
    sq_error = sq_error,
    stop_rule = stop_rule
  ))
}

# 6. 大规模模拟函数
run_large_scale_simulation <- function(item_bank, n_students = 300, n_replications = 50) {
  set.seed(123)  # 设置随机种子以保证结果可重复
  
  # 生成考生能力值（在-6到6之间均匀分布）
  true_abilities <- runif(n_students, -6, 6)
  
  # 定义六种终止规则
  stop_rules <- list(
    list(name = "fixed_length_10", params = list(max_items = 10)),
    list(name = "fixed_length_15", params = list(max_items = 15)),
    list(name = "precision_04", params = list(se_threshold = 0.4, max_items = 37)),
    list(name = "precision_045", params = list(se_threshold = 0.45, max_items = 37)),
    list(name = "composite_04_25", params = list(se_threshold = 0.4, max_items = 25)),
    list(name = "composite_05_25", params = list(se_threshold = 0.5, max_items = 25))
  )
  
  # 创建进度条
  total_sims <- n_students * length(stop_rules) * n_replications
  cat(paste("开始大规模模拟...\n"))
  cat(paste("考生数量:", n_students, "\n"))
  cat(paste("重复次数:", n_replications, "\n"))
  cat(paste("终止规则:", length(stop_rules), "种\n"))
  cat(paste("总模拟次数:", total_sims, "\n"))
  
  # 存储所有结果
  all_results <- data.frame()
  sim_count <- 0
  
  # 开始模拟
  for (student_idx in 1:n_students) {
    true_ability <- true_abilities[student_idx]
    
    for (rule_idx in 1:length(stop_rules)) {
      stop_rule <- stop_rules[[rule_idx]]$name
      rule_params <- stop_rules[[rule_idx]]$params
      
      # 重复模拟
      for (rep in 1:n_replications) {
        sim_count <- sim_count + 1
        
        # 每1000次模拟显示一次进度
        if (sim_count %% 1000 == 0) {
          cat(sprintf("进度: %.1f%% (%d/%d)\n", 
                      sim_count/total_sims*100, sim_count, total_sims))
        }
        
        # 运行模拟
        result <- run_cat_simulation_fast(item_bank, true_ability, stop_rule, rule_params)
        
        # 添加到结果数据框
        all_results <- rbind(all_results, data.frame(
          student_id = student_idx,
          replication = rep,
          true_ability = true_ability,
          final_ability = result$final_ability,
          final_se = result$final_se,
          items_answered = result$items_answered,
          bias = result$bias,
          abs_error = result$abs_error,
          sq_error = result$sq_error,
          stop_rule = result$stop_rule,
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  cat("模拟完成!\n")
  return(all_results)
}

# 7. 分析比较函数
analyze_results <- function(all_results) {
  cat("=== 终止规则性能比较分析 ===\n\n")
  
  # 按终止规则分组计算统计量
  rule_stats <- all_results %>%
    group_by(stop_rule) %>%
    summarise(
      平均题数 = mean(items_answered),
      题数标准差 = sd(items_answered),
      平均标准误 = mean(final_se),
      标准误标准差 = sd(final_se),
      平均绝对误差 = mean(abs_error),
      绝对误差标准差 = sd(abs_error),
      均方根误差 = sqrt(mean(sq_error)),
      平均偏差 = mean(bias),
      偏差标准差 = sd(bias),
      相关系数 = cor(true_ability, final_ability),
      模拟次数 = n()
    ) %>%
    arrange(平均绝对误差)
  
  # 打印详细统计
  print(rule_stats)
  
  # 按能力水平分组分析
  cat("\n=== 按能力水平分组分析 ===\n")
  
  # 将能力分为5个区间
  all_results$ability_level <- cut(all_results$true_ability, 
                                   breaks = c(-6, -3, -1, 1, 3, 6),
                                   labels = c("很低(-6~-3)", "较低(-3~-1)", "中等(-1~1)", "较高(1~3)", "很高(3~6)"))
  
  level_stats <- all_results %>%
    group_by(stop_rule, ability_level) %>%
    summarise(
      平均绝对误差 = mean(abs_error),
      平均题数 = mean(items_answered),
      平均标准误 = mean(final_se),
      n = n()
    ) %>%
    arrange(ability_level, 平均绝对误差)
  
  print(as.data.frame(level_stats))
  
  # 生成排名表
  cat("\n=== 终止规则综合排名 ===\n")
  
  # 计算综合得分（基于平均绝对误差和平均题数）
  rule_stats$综合得分 <- (rule_stats$平均绝对误差 / max(rule_stats$平均绝对误差) * 0.7 + 
                        rule_stats$平均题数 / max(rule_stats$平均题数) * 0.3)
  rule_stats$排名 <- rank(rule_stats$综合得分)
  
  rank_table <- rule_stats %>%
    select(stop_rule, 平均绝对误差, 平均题数, 平均标准误, 综合得分, 排名) %>%
    arrange(排名)
  
  print(rank_table)
  
  # 建议的最佳规则
  best_rule <- rank_table$stop_rule[1]
  cat(sprintf("\n建议的最佳终止规则: %s\n", best_rule))
  cat(sprintf("理由: 在平均绝对误差(%.3f)和平均题数(%.1f)之间取得了最佳平衡\n", 
              rule_stats$平均绝对误差[rule_stats$stop_rule == best_rule],
              rule_stats$平均题数[rule_stats$stop_rule == best_rule]))
  
  return(list(
    rule_stats = rule_stats,
    level_stats = level_stats,
    rank_table = rank_table,
    best_rule = best_rule
  ))
}

# 8. 可视化汇总函数（简化为文本输出）
generate_summary_report <- function(all_results, analysis_results) {
  # 创建汇总报告
  report <- list()
  
  # 总体统计
  report$总体统计 <- data.frame(
    总模拟次数 = nrow(all_results),
    考生数量 = length(unique(all_results$student_id)),
    重复次数 = length(unique(all_results$replication)),
    终止规则数量 = length(unique(all_results$stop_rule)),
    平均能力估计误差 = mean(all_results$abs_error),
    能力估计误差标准差 = sd(all_results$abs_error),
    平均作答题数 = mean(all_results$items_answered)
  )
  
  # 规则比较
  report$规则比较 <- analysis_results$rule_stats
  
  # 按能力水平分析
  report$按能力水平分析 <- analysis_results$level_stats
  
  # 排名结果
  report$综合排名 <- analysis_results$rank_table
  
  return(report)
}

# 9. 主执行函数
main_large_scale_simulation <- function() {
  # 读取题库
  file_path <- 'C:/Users/fhy/Desktop/教育测量/CAT/题库.xlsx'
  cat("正在读取题库数据...\n")
  item_bank <- read_item_bank(file_path)
  cat(sprintf("题库加载完成，共%d道题目\n", length(item_bank)))
  
  # 运行大规模模拟
  cat("开始大规模CAT模拟...\n")
  all_results <- run_large_scale_simulation(item_bank, n_students = 300, n_replications = 50)
  
  # 分析结果
  cat("\n正在分析模拟结果...\n")
  analysis_results <- analyze_results(all_results)
  
  # 生成汇总报告
  report <- generate_summary_report(all_results, analysis_results)
  
  # 保存结果到CSV文件
  cat("\n正在保存结果到CSV文件...\n")
  
  # 保存详细模拟结果
  write.csv(all_results, "CAT_300考生_50重复_详细结果.csv", row.names = FALSE, fileEncoding = "UTF-8")
  cat("详细结果已保存到 'CAT_300考生_50重复_详细结果.csv'\n")
  
  # 保存规则统计
  write.csv(analysis_results$rule_stats, "CAT_终止规则统计.csv", row.names = FALSE, fileEncoding = "UTF-8")
  cat("终止规则统计已保存到 'CAT_终止规则统计.csv'\n")
  
  # 保存能力水平分析
  write.csv(analysis_results$level_stats, "CAT_能力水平分析.csv", row.names = FALSE, fileEncoding = "UTF-8")
  cat("能力水平分析已保存到 'CAT_能力水平分析.csv'\n")
  
  # 保存综合排名
  write.csv(analysis_results$rank_table, "CAT_终止规则综合排名.csv", row.names = FALSE, fileEncoding = "UTF-8")
  cat("终止规则综合排名已保存到 'CAT_终止规则综合排名.csv'\n")
  
  # 生成最终总结
  cat("\n=== 模拟完成总结 ===\n")
  cat(sprintf("最佳终止规则: %s\n", analysis_results$best_rule))
  cat(sprintf("总模拟次数: %d\n", nrow(all_results)))
  cat(sprintf("平均绝对误差: %.4f\n", mean(all_results$abs_error)))
  cat(sprintf("平均作答题数: %.1f\n", mean(all_results$items_answered)))
  
  # 显示每种规则的表现摘要
  cat("\n各规则表现摘要:\n")
  for (i in 1:nrow(analysis_results$rank_table)) {
    rule <- analysis_results$rank_table$stop_rule[i]
    mae <- analysis_results$rank_table$平均绝对误差[i]
    items <- analysis_results$rank_table$平均题数[i]
    rank <- analysis_results$rank_table$排名[i]
    
    cat(sprintf("%d. %s: MAE=%.3f, 平均题数=%.1f\n", 
                rank, rule, mae, items))
  }
  
  return(list(
    all_results = all_results,
    analysis_results = analysis_results,
    report = report
  ))
}

# 10. 运行模拟
# 注意：这会运行300*6*50=90000次模拟，需要一定时间
simulation_results <- main_large_scale_simulation()

# 11. 快速查看结果函数
quick_summary <- function() {
  if (exists("simulation_results")) {
    cat("=== CAT模拟结果快速摘要 ===\n\n")
    
    # 读取保存的文件
    if (file.exists("CAT_终止规则综合排名.csv")) {
      rank_table <- read.csv("CAT_终止规则综合排名.csv", fileEncoding = "UTF-8")
      cat("终止规则综合排名:\n")
      print(rank_table)
      
      # 建议
      cat("\n建议:\n")
      best_rule <- rank_table$stop_rule[1]
      cat(sprintf("1. 推荐使用'%s'作为终止规则\n", best_rule))
      cat("2. 如果更重视效率(题数少)，可考虑固定长度规则\n")
      cat("3. 如果更重视精度(误差小)，可考虑精度控制规则\n")
    }
  } else {
    cat("请先运行 main_large_scale_simulation() 函数\n")
  }
}

# 运行快速摘要
quick_summary()