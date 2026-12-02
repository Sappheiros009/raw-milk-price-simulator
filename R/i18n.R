# =====================================================================
# 영어 번역 (한/영 전환)
# - data.R의 한국어 자료와 같은 순서로 영어 문구를 둔다.
#   data.R의 값을 바꾸면 여기의 같은 위치도 함께 고친다.
# - 금액 단위: 억 원 → ₩ bn (1억 원 = ₩0.1 bn), 천 톤 → kt, 원/L → KRW/L
# =====================================================================

STATUS_EN <- c("확인 완료" = "Verified", "확인 필요" = "To verify", "임시 값" = "Placeholder",
               "가정" = "Assumption", "가상" = "Hypothetical", "-" = "-")

POLICY_SOURCE_EN <- "Goal and formula: KREI (2013), livestock distribution study (year 3 of 4), pp. 21-27; MAFRA (2013) dairy industry plan. Background: Yonhap and Hankyoreh (August 2011). Base price history: team table (KDC data cross-checked with press reports). Use-based pricing: MAFRA press releases (2022-07-10, 2024-05-30). Farm-gate prices and use: Korea Dairy Committee."

VALUE_CHAIN_EN <- data.frame(
  step = c("Dairy farms", "Collection", "Processors", "Retail & consumers"),
  note = c("Raw milk sellers (quota holders)", "Korea Dairy Committee, co-ops, processors", "Raw milk buyers", "Pass-through only")
)

SCENARIOS_EN <- data.frame(
  name = c("Custom", "2013 scheme introduced (Aug-Dec avg.)", "Pre-scheme level (no policy)",
           "+50 KRW on top of 2013 level (hypothetical)", "+150 KRW, long run (hypothetical)"),
  source = c("-", "KDC farm-gate price", "KDC farm-gate price", "Hypothetical scenario", "Hypothetical scenario")
)

TREND_EVENTS_EN <- c("Scheme (Aug 2013)", "Reform (Aug 2017)", "Use-based (Jan 2023)")

HOUSEHOLD_GROUP_EN <- c("Income quintile 1", "Income quintile 5")

PAYER_EN <- c(gov = "Government", proc = "Processors")

VALIDATION_LABEL_EN <- "Lecture L11 p.6 price-support area formulas + textbook numbers (Qd = 100 − P, Qs = P, Ps = 60)"
VALIDATION_ITEMS_EN <- c("Processor purchases Qd", "Farm output Qs", "Surplus bought Qs − Qd",
                         "a + b (consumers → producers)", "c (new producer gain)",
                         "ΔCS = −(a + b)", "ΔPS = a + b + c", "G = b + c + d + e", "DWL = b + d + e",
                         "Resale v = 20: G", "Resale v = 20: DWL")
