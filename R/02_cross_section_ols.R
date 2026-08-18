# クロスセクションデータによるOLS分析(2019年時点)
# 被説明変数: crime_rate(刑法犯認知件数) / theft_rate(窃盗犯認知件数)
# 説明変数  : gini, income_pc, unemp_rate, welfare_pct, pop_density, hs_advance, gdp_growth

source("R/01_import_data.R")

library(car)       # vif()
library(lmtest)    # bptest(), coeftest()
library(sandwich)  # vcovHC()
library(stargazer)

# --- モデル推定 ---
model1 <- lm(crime_rate ~ gini + income_pc + unemp_rate + welfare_pct +
               pop_density + hs_advance + gdp_growth, data = cross)

model2 <- lm(theft_rate ~ gini + income_pc + unemp_rate + welfare_pct +
               pop_density + hs_advance + gdp_growth, data = cross)

summary(model1)
summary(model2)

# --- 多重共線性の確認(VIF > 10 は要注意) ---
vif(model1)

# --- 不均一分散の検定(Breusch-Pagan) ---
bptest(model1)

# 不均一分散が疑われる場合は頑健標準誤差を使用
coeftest(model1, vcov = vcovHC(model1, type = "HC1"))

# --- 結果をまとめて出力 ---
stargazer(model1, model2,
          type = "text",
          title = "クロスセクションOLS推定結果(2019年)",
          dep.var.labels = c("刑法犯認知件数", "窃盗犯認知件数"),
          out = "output/cross_section_ols.txt")
