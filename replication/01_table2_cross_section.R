# Replication: Table 2 (クロスセクションデータの分析)
# TENG, Y. Z. (2023) 「社会保障政策と犯罪の関係 ― 都道府県パネルデータによる実証分析」
# 『統計』2023年4月号, pp.73-78(統計データ分析コンペティション2022 優秀賞受賞論文)
#
# 被説明変数: 刑法犯認知件数, 窃盗犯認知件数(いずれも人口千人当たり, 2019年)
# 推定方法  : OLS(通常の標準誤差, ロバストSEなし)

source("R/01_import_data.R")

# 論文の変数順序に合わせる:
# 生活保護被保護実人員の割合 → 等価可処分所得ジニ係数 → GDP成長率 →
# 人口密度 → 高校卒業者の進学率 → 完全失業率 → 一人当たり県民所得
model_crime <- lm(crime_rate ~ welfare_pct + gini + gdp_growth + pop_density +
                     hs_advance + unemp_rate + income_pc, data = cross)

model_theft <- lm(theft_rate ~ welfare_pct + gini + gdp_growth + pop_density +
                     hs_advance + unemp_rate + income_pc, data = cross)

cat("========================================\n")
cat("表2: 重回帰分析の結果(クロスセクション, 2019年)\n")
cat("========================================\n\n")

cat("--- 被説明変数: 刑法犯認知件数 ---\n")
print(summary(model_crime))

cat("\n--- 被説明変数: 窃盗犯認知件数 ---\n")
print(summary(model_theft))

# 論文 表2 との照合用(係数, 標準誤差)
cat("\n--- 論文 表2 との照合(丸め誤差程度で一致するはず) ---\n")
compare_tbl <- data.frame(
  variable        = names(coef(model_crime)),
  crime_coef      = round(coef(model_crime), 4),
  crime_se        = round(sqrt(diag(vcov(model_crime))), 4),
  theft_coef      = round(coef(model_theft), 4),
  theft_se        = round(sqrt(diag(vcov(model_theft))), 4)
)
print(compare_tbl, row.names = FALSE)

sink("output/replication/table2_cross_section.txt")
cat("表2: 重回帰分析の結果(クロスセクション, 2019年) の複製\n")
cat("原論文: TENG (2023)『統計』2023年4月号, 表2, p.76\n\n")
print(summary(model_crime))
cat("\n")
print(summary(model_theft))
cat("\n照合用サマリー:\n")
print(compare_tbl, row.names = FALSE)
sink()
