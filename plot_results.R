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
#' 绘制反事实能耗对比及节能率
#'
#' @param model 拟合模型。
#' @param data 观测数据。
#' @param subset_indices 可选子集。
#' @return 返回 ggplot2 图形对象。
#' @export
plot_counterfactual <- function(model, data, subset_indices = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("请安装 ggplot2 包: install.packages('ggplot2')")
  }
  
  # 计算反事实预测值（用于每个样本）
  if (!is.null(subset_indices)) {
    data_plot <- data[subset_indices, , drop = FALSE]
  } else {
    data_plot <- data
  }
  
  # 预测 M=0 和 M=1 的反事实
  data_plot$Y0 <- predict(model, newdata = transform(data_plot, M = 0))
  data_plot$Y1 <- predict(model, newdata = transform(data_plot, M = 1))
  
  # 计算节能率
  E0 <- mean(data_plot$Y0)
  E1 <- mean(data_plot$Y1)
  saving <- (E0 - E1) / E0 * 100
  
  # 绘制箱线图或点图
  library(ggplot2)
  df_long <- data.frame(
    Scenario = rep(c("反事实(未改造)", "反事实(改造后)"), each = nrow(data_plot)),
    Energy = c(data_plot$Y0, data_plot$Y1)
  )
  
  p <- ggplot(df_long, aes(x = Scenario, y = Energy, fill = Scenario)) +
    geom_boxplot(alpha = 0.6) +
    geom_jitter(width = 0.2, alpha = 0.4) +
    labs(title = paste0("反事实能耗对比 (节能率 = ", round(saving, 2), "%)"),
         y = "预测能耗 (Y)", x = "干预场景") +
    theme_minimal() +
    theme(legend.position = "none")
  
  print(p)
  return(p)
}