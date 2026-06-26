# CausalESR - Causal Inference based Building Energy Saving Rate Estimation
#
# Copyright (c) 2026 Zhang Benqian (zbq@qlu.edu.cn), Qilu University of Technology
#
# This source code is made publicly viewable under the Business Source License
# (BSL) Variation 1.1. See the LICENSE file in the package root for full terms.
#
# FREE USE: You may use, copy, modify, and distribute this code for
# non-commercial purposes such as personal learning, academic research,
# and non-production testing without charge.
#
# PRODUCTION & COMMERCIAL USE: Any production deployment or commercial
# exploitation requires a separate Commercial License agreement.
# Contact zbq@qlu.edu.cn for pricing and terms.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND.
#' 生成模拟数据用于演示
#'
#' 根据因果结构生成包含 M, X1, X2, Q, Y, T 的数据。
#'
#' @param n 样本数。
#' @param seed 随机种子。
#' @return 数据框。
#' @export
generate_sim_data <- function(n = 1000, seed = 123) {
  set.seed(seed)
  
  # 混淆因素 X (客观条件)
  X1 <- rnorm(n, mean = 20, sd = 5)        # 气温
  X2 <- rnorm(n, mean = 60, sd = 10)       # 湿度
  
  # 改造指示 M 与 X 有关 (选择偏倚)
  prob_M <- plogis(0.1 * X1 - 0.05 * X2 - 2)
  M <- rbinom(n, 1, prob_M)
  
  # 冷热需求 Q 受 X 影响
  Q <- 100 + 2 * X1 - 0.5 * X2 + rnorm(n, sd = 10)
  
  # 能耗 Y 受 M, X, Q 影响 (真实节能效果)
  Y <- 50 + 0.8 * Q - 0.3 * X1 + 0.2 * X2 - 15 * M + rnorm(n, sd = 5)
  
  # 时间 T (随机生成)
  T <- seq.Date(as.Date("2023-01-01"), by = "day", length.out = n)
  
  data.frame(M = M, X1 = X1, X2 = X2, Q = Q, Y = Y, T = T)
}