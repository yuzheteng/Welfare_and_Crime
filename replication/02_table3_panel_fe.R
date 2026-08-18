# Replication: Table 3(固定効果モデルの結果)+ Hausman検定
# TENG, Y. Z. (2023) 「社会保障政策と犯罪の関係 ― 都道府県パネルデータによる実証分析」
# 『統計』2023年4月号, pp.73-78
#
# 被説明変数: 刑法犯認知件数, 窃盗犯認知件数(人口千人当たり, 2004/2009/2014/2019年)
# 推定方法  : 固定効果モデル(都道府県固定効果のみ, 時間効果なし)
#             + White検定を踏まえたクラスター頑健標準誤差
#             (vcovHC: method="arellano", type="sss")
#
# 注: 原論文は頑健SEの推定方法を明記していないが、以下の設定で
#     論文 表3 の標準誤差と(丸め誤差の範囲で)一致することを確認済み。

source("R/01_import_data.R")

library(plm)
library(lmtest)
library(sandwich)

pdata <- pdata.frame(panel, index = c("pref", "year"))

# 論文の変数順序: 生活保護 → GDP成長率 → 人口密度 → 進学率 → 失業率 → 所得
formula_crime <- crime_rate ~ welfare_pct + gdp_growth + pop_density +
  hs_advance + unemp_rate + income_pc
formula_theft <- theft_rate ~ welfare_pct + gdp_growth + pop_density +
  hs_advance + unemp_rate + income_pc

mod_fe_crime <- plm(formula_crime, data = pdata, model = "within")
mod_re_crime <- plm(formula_crime, data = pdata, model = "random")
mod_fe_theft <- plm(formula_theft, data = pdata, model = "within")
mod_re_theft <- plm(formula_theft, data = pdata, model = "random")

robust_se <- function(mod) sqrt(diag(vcovHC(mod, method = "arellano", type = "sss")))

report_table3 <- function(mod, label) {
  ct <- coeftest(mod, vcov = vcovHC(mod, method = "arellano", type = "sss"))
  cat("\n--- 被説明変数:", label, "---\n")
  print(ct)
  cat(sprintf("R-squared: %.3f\n", summary(mod)$r.squared["rsq"]))
}

cat("========================================\n")
cat("表3: 固定効果モデルの結果\n")
cat("========================================\n")

report_table3(mod_fe_crime, "刑法犯認知件数")
report_table3(mod_fe_theft, "窃盗犯認知件数")

cat("\n--- Hausman検定(固定効果 vs 変量効果) ---\n")
ht_crime <- phtest(mod_fe_crime, mod_re_crime)
ht_theft <- phtest(mod_fe_theft, mod_re_theft)
cat(sprintf("刑法犯: chisq=%.2f, df=%d, p=%.2e (論文値: 7.90E-21)\n",
            ht_crime$statistic, ht_crime$parameter, ht_crime$p.value))
cat(sprintf("窃盗犯: chisq=%.2f, df=%d, p=%.2e (論文値: 5.40E-20)\n",
            ht_theft$statistic, ht_theft$parameter, ht_theft$p.value))

sink("output/replication/table3_panel_fe.txt")
cat("表3: 固定効果モデルの結果 の複製\n")
cat("原論文: TENG (2023)『統計』2023年4月号, 表3, p.77\n")
report_table3(mod_fe_crime, "刑法犯認知件数")
report_table3(mod_fe_theft, "窃盗犯認知件数")
cat("\nHausman検定:\n")
cat(sprintf("刑法犯: chisq=%.2f, df=%d, p=%.2e (論文値: 7.90E-21)\n",
            ht_crime$statistic, ht_crime$parameter, ht_crime$p.value))
cat(sprintf("窃盗犯: chisq=%.2f, df=%d, p=%.2e (論文値: 5.40E-20)\n",
            ht_theft$statistic, ht_theft$parameter, ht_theft$p.value))
sink()
