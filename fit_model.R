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
#' 拟合能耗预测模型（基于观测数据）
#'
#' 使用线性回归（默认）或其他任意回归模型拟合 E[Y | M, X, Q]。
#' 该模型将用于反事实预测。
#'
#' @param data 数据框，必须包含列 M, Q, Y 以及若干混淆变量 X（列名任意）。
#' @param formula 模型公式，默认 `Y ~ M + Q + .`（`.` 表示所有其他变量）。
#' @param method 拟合方法，默认为 `lm`，可改为 `ranger`、`gbm` 等，需自定义。
#' @param ... 传递给拟合函数的额外参数。
#' @return 返回拟合的模型对象。
#' @export
fit_causal_model <- function(data, 
                             formula = Y ~ M + Q + ., 
                             method = "lm", 
                             ...) {
  # 检查必要列
  required_cols <- c("M", "Q", "Y")
  if (!all(required_cols %in% colnames(data))) {
    stop("数据必须包含 M, Q, Y 列")
  }
  
  # 根据 method 调用不同拟合函数
  if (method == "lm") {
    model <- lm(formula, data = data, ...)
  } else if (method == "ranger") {
    if (!requireNamespace("ranger", quietly = TRUE)) {
      stop("请安装 ranger 包: install.packages('ranger')")
    }
    model <- ranger::ranger(formula, data = data, ...)
  } else {
    stop("当前支持 method = 'lm' 或 'ranger'，可自行扩展")
  }
  
  return(model)
}