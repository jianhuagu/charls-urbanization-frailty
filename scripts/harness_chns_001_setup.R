# ============================================================
# CHNS Research Harness — 01-数据资产盘点 & 缺口分析
# ============================================================
# 目的：系统审查现有CHNS数据，标记缺失的关键文件
# 对应论文：Wei 2025 Hypertension Research (饮食多样性与高血压)
# ============================================================

library(haven)
library(dplyr)

BASE <- "D:/project/project0/01/20260525/data/raw/chns_raw"

# === 1. 现有数据资产盘点 ===
cat("========================================\n")
cat("CHNS 数据资产盘点\n")
cat("日期: 2026-06-02\n")
cat("========================================\n\n")

files <- list.files(BASE, pattern = "\\.sas7bdat$")
cat(sprintf("总计 %d 个 .sas7bdat 文件\n\n", length(files)))

# === 2. 按论文需求逐项检查 ===
cat("---- 论文需求 vs 数据可用性 ----\n\n")

requirements <- list(
  list(name = "结局: 高血压", vars_needed = "SBP, DBP, 用药, 诊断",
       have_file = "pexam_00.sas7bdat",
       vars_have = c("SYSTOL1-3", "DIASTOL1-3", "U22", "U24"),
       status = "✅ 完全可用"),

  list(name = "暴露: 12组食物摄入量", vars_needed = "谷类/蔬菜/水果/豆类/坚果/肉/蛋/奶/水产品等",
       have_file = "c12diet.sas7bdat (仅有能量+营养总量)",
       vars_have = c("d3kcal", "d3carbo", "d3fat", "d3protn"),
       status = "❌ 需要额外下载"),

  list(name = "人口学: 年龄/性别/城乡", vars_needed = "age, gender, urban/rural",
       have_file = "surveys_pub_12.sas7bdat + mast_pub_12.sas7bdat",
       vars_have = c("age", "urban", "GENDER"),
       status = "✅ 完全可用"),

  list(name = "协变量: BMI", vars_needed = "height, weight",
       have_file = "pexam_00.sas7bdat",
       vars_have = c("HEIGHT", "WEIGHT"),
       status = "✅ 完全可用"),

  list(name = "协变量: 吸烟/饮酒", vars_needed = "smoking, alcohol",
       have_file = "pexam_00.sas7bdat",
       vars_have = c("U25", "U27", "U28", "U40", "U41"),
       status = "✅ 完全可用"),

  list(name = "协变量: 教育", vars_needed = "education",
       have_file = "educ_12.sas7bdat",
       vars_have = c("待确认"),
       status = "✅ 可用"),

  list(name = "协变量: 体力活动", vars_needed = "physical activity",
       have_file = "pact_12.sas7bdat (281MB)",
       vars_have = c("276列"),
       status = "✅ 可用"),

  list(name = "协变量: 总能量/钠/钾摄入", vars_needed = "energy, sodium, potassium",
       have_file = "c12diet.sas7bdat",
       vars_have = c("d3kcal"),
       status = "⚠️ 仅总能量，无钠/钾")
)

for (r in requirements) {
  cat(sprintf("%s\n", r$name))
  cat(sprintf("  文件: %s\n", r$have_file))
  cat(sprintf("  状态: %s\n\n", r$status))
}

# === 3. 关键缺口 ===
cat("===== 关键缺口 =====\n\n")
cat("第1优先级: 12组食物摄入明细数据\n")
cat("  原因: 论文核心暴露，c12diet只有宏观营养总量\n")
cat("  需要: CHNS个体24-hr饮食回忆原始数据\n")
cat("  (含每个食物的编码和克数，才能映射到12组)\n\n")

cat("第2优先级: 膳食钠/钾摄入量\n")
cat("  原因: 论文关键协变量\n")
cat("  需要: 同样来自个体饮食回忆数据\n\n")

cat("第3优先级: 社区城市化指数(urban_11已有)\n")
cat("  原因: 论文亚组分析用，已有urban_11.sas7bdat ✅\n")
