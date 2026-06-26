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
#' 计算基于反事实的节能率
#'
#' 节能率 = (E[Y|do(M=0)] - E[Y|do(M=1)]) / E[Y|do(M=0)] * 100%
#'
#' @param model 拟合的模型。
#' @param data 观测数据。
#' @param subset_indices 可选，用于计算反事实期望的样本子集（如特定时间范围）。
#' @return 节能率（百分比数值）。
#' @export
compute_saving_rate <- function(model, data, subset_indices = NULL) {
  E0 <- estimate_counterfactual(model, data, m_value = 0, subset_indices)
  E1 <- estimate_counterfactual(model, data, m_value = 1, subset_indices)
  
  saving_rate <- (E0 - E1) / E0 * 100
  return(saving_rate)
}