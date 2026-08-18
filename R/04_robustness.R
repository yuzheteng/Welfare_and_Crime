# パネルデータ: 時間効果(年固定効果)の追加とロバストネスチェック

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

## ===== 1. 個体固定効果のみ vs 個体+時間固定効果(twoways) =====

mod_fe_crime   <- plm(formula_crime, data = pdata, model = "within", effect = "individual")
mod_tw_crime   <- plm(formula_crime, data = pdata, model = "within", effect = "twoways")

mod_fe_theft   <- plm(formula_theft, data = pdata, model = "within", effect = "individual")
mod_tw_theft   <- plm(formula_theft, data = pdata, model = "within", effect = "twoways")

summary(mod_tw_crime)
summary(mod_tw_theft)

# 時間効果(年ダミー)が有意に必要かどうかの検定
# 帰無仮説: 時間効果は不要(個体固定効果のみで十分)
cat("\n===== 時間効果の必要性検定(刑法犯) =====\n")
print(pFtest(mod_tw_crime, mod_fe_crime))

cat("\n===== 時間効果の必要性検定(窃盗犯) =====\n")
print(pFtest(mod_tw_theft, mod_fe_theft))

# クラスター頑健標準誤差(都道府県単位、twowaysモデル)
cat("\n===== クラスター頑健SE: twoways FE(刑法犯) =====\n")
print(coeftest(mod_tw_crime, vcov = vcovHC(mod_tw_crime, method = "arellano", type = "HC1", cluster = "group")))

cat("\n===== クラスター頑健SE: twoways FE(窃盗犯) =====\n")
print(coeftest(mod_tw_theft, vcov = vcovHC(mod_tw_theft, method = "arellano", type = "HC1", cluster = "group")))

# individual FE vs twoways FE の結果比較表
stargazer(mod_fe_crime, mod_tw_crime, mod_fe_theft, mod_tw_theft,
          type = "text",
          title = "個体固定効果 vs 個体+時間固定効果(twoways)",
          column.labels = c("個体FEのみ", "個体+時間FE", "個体FEのみ", "個体+時間FE"),
          dep.var.labels = c("刑法犯認知件数", "窃盗犯認知件数"),
          out = "output/panel_time_effects.txt")

## ===== 2. ロバストネスチェック =====
## (a) 対数変換した被説明変数(弾力性として解釈、外れ値の影響を緩和)
## (b) pop_densityを除いた代替モデル(都市度との多重共線性を懸念)
## (c) income_pcを除いた代替モデル(非有意な変数を除いても他の係数が安定するか)

pdata$log_crime <- log(pdata$crime_rate)
pdata$log_theft <- log(pdata$theft_rate)

# (a) 対数変換モデル(twoways FE)
mod_log_crime <- plm(log_crime ~ income_pc + unemp_rate + welfare_pct +
                        pop_density + hs_advance + gdp_growth,
                      data = pdata, model = "within", effect = "twoways")

mod_log_theft <- plm(log_theft ~ income_pc + unemp_rate + welfare_pct +
                        pop_density + hs_advance + gdp_growth,
                      data = pdata, model = "within", effect = "twoways")

# (b) pop_density除外(twoways FE)
mod_nopop_crime <- plm(crime_rate ~ income_pc + unemp_rate + welfare_pct +
                          hs_advance + gdp_growth,
                        data = pdata, model = "within", effect = "twoways")

# (c) income_pc除外(twoways FE)
mod_noinc_crime <- plm(crime_rate ~ unemp_rate + welfare_pct +
                          pop_density + hs_advance + gdp_growth,
                        data = pdata, model = "within", effect = "twoways")

cat("\n===== ロバストネス: 対数変換モデル(刑法犯) =====\n")
print(coeftest(mod_log_crime, vcov = vcovHC(mod_log_crime, method = "arellano", type = "HC1", cluster = "group")))

cat("\n===== ロバストネス: 対数変換モデル(窃盗犯) =====\n")
print(coeftest(mod_log_theft, vcov = vcovHC(mod_log_theft, method = "arellano", type = "HC1", cluster = "group")))

# ベースライン(twoways, 刑法犯)と代替モデルの比較表
stargazer(mod_tw_crime, mod_nopop_crime, mod_noinc_crime, mod_log_crime,
          type = "text",
          title = "ロバストネスチェック(刑法犯, twoways FE)",
          column.labels = c("ベースライン", "人口密度を除外", "所得を除外", "対数変換"),
          dep.var.labels.include = FALSE,
          out = "output/robustness_crime.txt")
