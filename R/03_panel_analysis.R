# パネルデータ分析(2004, 2009, 2014, 2019年 × 47都道府県)
# Pooled OLS / 固定効果(FE) / 変量効果(RE) を比較し、Hausman検定でどちらが妥当か判定する

source("R/01_import_data.R")

library(plm)
library(lmtest)
library(sandwich)
library(stargazer)

pdata <- pdata.frame(panel, index = c("pref", "year"))

formula_crime <- crime_rate ~ income_pc + unemp_rate + welfare_pct +
  pop_density + hs_advance + gdp_growth
formula_theft <- theft_rate ~ income_pc + unemp_rate + welfare_pct +
  pop_density + hs_advance + gdp_growth

## ===== 刑法犯認知件数 =====

mod_pooled_crime <- plm(formula_crime, data = pdata, model = "pooling")
mod_fe_crime     <- plm(formula_crime, data = pdata, model = "within")
mod_re_crime     <- plm(formula_crime, data = pdata, model = "random")

summary(mod_fe_crime)

# Hausman検定: 帰無仮説「REが妥当」を棄却すればFEを採用
phtest(mod_fe_crime, mod_re_crime)
# 個体固定効果の必要性(帰無仮説「Pooled OLSで十分」)
pFtest(mod_fe_crime, mod_pooled_crime)
# クラスター頑健標準誤差(都道府県単位)
coeftest(mod_fe_crime, vcov = vcovHC(mod_fe_crime, method = "arellano", type = "HC1", cluster = "group"))

## ===== 窃盗犯認知件数 =====

mod_pooled_theft <- plm(formula_theft, data = pdata, model = "pooling")
mod_fe_theft     <- plm(formula_theft, data = pdata, model = "within")
mod_re_theft     <- plm(formula_theft, data = pdata, model = "random")

summary(mod_fe_theft)

phtest(mod_fe_theft, mod_re_theft)
pFtest(mod_fe_theft, mod_pooled_theft)
coeftest(mod_fe_theft, vcov = vcovHC(mod_fe_theft, method = "arellano", type = "HC1", cluster = "group"))

## ===== 結果の比較表を出力(刑法犯・窃盗犯で分けて出力) =====

stargazer(mod_pooled_crime, mod_fe_crime, mod_re_crime,
          type = "text",
          title = "パネルデータ分析: 刑法犯認知件数(Pooled OLS / 固定効果 / 変量効果)",
          column.labels = c("Pooled OLS", "Fixed Effects", "Random Effects"),
          dep.var.labels = "刑法犯認知件数",
          out = "output/panel_analysis_crime.txt")

stargazer(mod_pooled_theft, mod_fe_theft, mod_re_theft,
          type = "text",
          title = "パネルデータ分析: 窃盗犯認知件数(Pooled OLS / 固定効果 / 変量効果)",
          column.labels = c("Pooled OLS", "Fixed Effects", "Random Effects"),
          dep.var.labels = "窃盗犯認知件数",
          out = "output/panel_analysis_theft.txt")
