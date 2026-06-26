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
# 加载包（假设已安装 CausalESR）
library(CausalESR)

# 1. 生成模拟数据
data <- generate_sim_data(n = 500)

# 2. 拟合因果模型（线性回归）
model <- fit_causal_model(data, formula = Y ~ M + Q + X1 + X2)

# 3. 计算全局节能率（使用全部数据）
saving_rate <- compute_saving_rate(model, data)
print(paste0("全局节能率: ", round(saving_rate, 2), "%"))

# 4. 按时间子集计算（例如只使用最近 100 天）
# 假设数据按时间排序，取最后 100 行
sub_idx <- (nrow(data) - 99):nrow(data)
saving_rate_sub <- compute_saving_rate(model, data, subset_indices = sub_idx)
print(paste0("近期节能率: ", round(saving_rate_sub, 2), "%"))

# 5. 可视化
plot_counterfactual(model, data)