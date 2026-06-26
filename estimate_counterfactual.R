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
#' 计算反事实期望能耗 E[Y | do(M = m)]
#'
#' 对每个样本保留其 (X, Q)，固定 M = m，预测 Y，然后取平均值。
#'
#' @param model 由 fit_causal_model 返回的模型对象。
#' @param data 原始观测数据（包含 X, Q 列）。
#' @param m_value 干预值，0 或 1。
#' @param subset_indices 可选，指定用于计算期望的样本子集（行索引），
#'   默认使用全部样本。
#' @return 反事实期望能耗（标量）。
#' @export
estimate_counterfactual <- function(model, data, m_value, subset_indices = NULL) {
  # 检查 m_value
  if (!m_value %in% c(0, 1)) stop("m_value 必须为 0 或 1")
  
  # 如果指定子集，则仅使用子集
  if (!is.null(subset_indices)) {
    data_sub <- data[subset_indices, , drop = FALSE]
  } else {
    data_sub <- data
  }
  
  # 创建干预后的数据：固定 M = m_value，其余变量保持不变
  intervened_data <- data_sub
  intervened_data$M <- m_value
  
  # 预测 Y（反事实）
  pred_y <- predict(model, newdata = intervened_data)
  
  # 返回平均值
  return(mean(pred_y))
}