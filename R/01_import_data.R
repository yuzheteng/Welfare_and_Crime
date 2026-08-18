# データの読み込みと整形

library(readxl)
library(dplyr)

data_path <- "data/raw/U220019ーデータの確認.xlsx"

# --- クロスセクションデータ(2019年、47都道府県) ---
cross_raw <- read_excel(data_path, sheet = "クロスセクションデータ")

cross <- cross_raw %>%
  rename(
    pref        = 都道府県,
    year        = 年,
    crime_rate  = 刑法犯認知件数,
    theft_rate  = 窃盗犯認知件数,
    welfare_pct = 生活保護被保護実人員の割合,
    gini        = ジニ係数,
    gdp_growth  = GDP成長率,
    pop_density = 人口密度,
    hs_advance  = 高校卒業者進学率,
    unemp_rate  = 完全失業率,
    income_pc   = 一人当たり県民所得
  )

# --- パネルデータ(2004, 2009, 2014, 2019年 × 47都道府県) ---
panel_raw <- read_excel(data_path, sheet = "パネルデータ")

panel <- panel_raw %>%
  rename(
    pref        = 都道府県,
    year        = 年,
    crime_rate  = 刑法犯認知件数,
    theft_rate  = 窃盗犯認知件数,
    welfare_pct = 生活保護被保護実人員の割合,
    gdp_growth  = GDP成長率,
    pop_density = 人口密度,
    hs_advance  = 高校卒業者進学率,
    unemp_rate  = 完全失業率,
    income_pc   = 一人当たり県民所得
  ) %>%
  arrange(pref, year)

# 確認
str(cross)
str(panel)

summary(cross)
summary(panel)
