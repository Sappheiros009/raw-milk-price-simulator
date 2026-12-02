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

STRUCTURE_TBL_EN <- data.frame(
  Item = c("Market level", "Marketing channel", "Raw milk sellers", "Raw milk use (2013)",
           "Buyer concentration (processor CR4, HHI)", "Dairy imports (2013)", "Trade in raw milk itself",
           "Binding border measures", "Storability", "Is perfect competition reasonable?"),
  Detail = c("Farm-gate raw milk (KRW/L, kt)",
             "Farms → collectors (Korea Dairy Committee, co-ops, processors) → processors → retail, school meals → consumers (KREI raw milk marketing structure, p. 14)",
             "5,873 quota-holding dairy farms (aT 2018, Table 2-3, from KDC)",
             "Drinking milk 1,587.2 kt (76%), manufacturing 505.9 kt (24%), total 2,093.1 kt (KDC raw milk use)",
             "2012 shares of raw milk use: Seoul Milk 32.8%, Namyang 15.5%, Maeil 12.8%, Binggrae 8.1%, Busan Milk 4.6%. CR3 61.1%, CR4 69.2%; HHI from the top five alone is about 1,567 (the true HHI is higher). MAFRA calls it an oligopoly (dairy industry plan, 2013).",
             "Cheese 85.1 kt, skim milk powder 19.7 kt (product weight). Cheese rose from 77.5 kt in 2012 to 111.5 kt in 2015 (Customs, KDC trade statistics).",
             "In 2013 milk and cream (HS 0401) imports were 12.1 kt and exports 5.0 kt, under 1% of domestic output (2,093.1 kt) (Customs, KDC trade statistics). Raw and fluid milk are practically not traded.",
             "Base tariffs: skim and whole milk powder 176%, butter 89%, cheese and milk/cream 36% (Korea-US FTA summary, p. 30). Powder gets a low rate only within tariff-rate quotas (TRQ); the WTO market-access volume for skim powder is 1,034 t (2017 plan). FTA-specific TRQs and fill rates for 2013 were not found, so how much the border measure binds is not judged.",
             "Chilled at 7°C or below (5°C recommended) in farm tanks and processed within about 48 hours (livestock HACCP manual, p. 155). Long storage requires powder; powder stocks (product weight) rose from 7.3 kt at end-2013 to 18.5 kt at end-2014 (KDC powder stocks).",
             "Sellers are many, but on the buying side the top three use 61% of raw milk, and quotas and set prices also differ from perfect competition. Competition is a simplification; processors' buying power is not in the model."),
  check.names = FALSE
)

BASELINE_TBL_EN <- data.frame(
  Item = c("Equilibrium price P* (pre-scheme, Jan-Jul avg.)", "Linked price Ps (post-scheme, Aug-Dec avg.)",
           "Raw milk production Q*", "Ref.: annual average farm-gate price",
           "Ref.: raw milk base price (formula result)",
           "Raw milk use (drinking / manufacturing)", "Dairy imports (cheese / skim powder, product weight)",
           "Dairy imports (raw milk equivalent)", "Dairy farms",
           "Powder stocks (year-end, raw milk equivalent)", "Ref.: retail price of white milk (Seoul Milk 1 L)"),
  Value = c("980.29", "1,082.60", "2,093.1", "1,022.92", "834 → 940",
            "1,587.2 / 505.9", "85.1 / 19.7", "1,586.4", "5,873", "91.7 → 92.7", "2,300 → 2,520"),
  Unit = c("KRW/L", "KRW/L", "kt", "KRW/L", "KRW/L", "kt", "kt", "kt", "farms", "kt", "KRW/L"),
  Source = c("KDC farm-gate price", "KDC farm-gate price", "KDC raw milk production", "KDC farm-gate price",
             "KREI (2013) livestock distribution study, p. 24",
             "KDC raw milk use (from MAFRA)", "Korea Customs Service (KDC trade statistics)",
             "KDC raw milk balance (from MAFRA, Korea Dairy Industries Association)",
             "aT (2018) processed food market report, Table 2-3 (from KDC)",
             "KDC raw milk balance (month-end powder stocks in raw milk equivalent)",
             "Large-mart price: KREI (2013) Table 1-6, inews24 (30 Aug 2013)"),
  check.names = FALSE
)

ELAST_TBL_EN <- data.frame(
  Symbol = c("ηa (raw milk demand, processors)", "ε (raw milk supply, farms)", "η (retail white milk demand)",
             "Sa (raw milk share of retail price)", "σ (raw milk vs. other inputs)"),
  Source = c("Derived demand formula Sa·η − Sb·σ (Muth)",
             "Short run: Ji, Kim and Seo (2016), KREI dairy restructuring study, Table 6-4 (2002-2015). Long run: Ahn, Lee and Song (2006), KREI, Table 1-4 medium-run estimate 0.7722 (1980-2003). Range spans the two values",
             "Jeon, Lee and Ha (2017), Journal of Rural Development 40(2), Table 3, fluid milk −0.491 (s.e. 0.196, 1995-2015). Range from 2014 and 2016 Korean studies",
             "KREI (2013) distribution study, Table 1-6: raw material 990 KRW ÷ consumer price 2,300 KRW = 43.0% (MAFRA 2012). 2013 farm-gate 1,082.60 ÷ retail 2,520 = 0.43. Range: 0.37 on the base price, 0.48 = raw milk share of the 2013 rise",
             "Team assumption: no Korean estimate (Jeon et al. 2017, p. 33, note 3)"),
  Level = c("Raw milk (farm-gate)", "Raw milk (farm-gate)", "Retail", "Raw milk / retail", "Processing"),
  check.names = FALSE
)

SOURCES_TBL_EN <- data.frame(
  Data = c("Raw milk production (monthly, annual)", "Farm-gate price (national, monthly)", "Raw milk use by purpose (2013)",
           "Raw milk balance and powder stocks (raw milk equivalent)", "Raw milk base price and formula (2011-2026)",
           "Elasticities ε, η", "Household budget shares (2013)", "White milk retail price and price structure",
           "Dairy trade (2012-2015)", "Tariffs and TRQ", "Raw milk purchase shares, total quota",
           "Market structure (channel, farm count, storage)", "Policy budget"),
  Institution = c("Korea Dairy Committee raw milk production", "Korea Dairy Committee farm-gate price",
                  "Korea Dairy Committee raw milk use (from MAFRA)",
                  "Korea Dairy Committee raw milk balance, powder stocks",
                  "KREI (2013) distribution study, MAFRA press releases, team table",
                  "KREI: Ji et al. (2016), Ahn et al. (2006), Jeon et al. (2017)", "KOSIS Household Income and Expenditure Survey DT_1L9K106",
                  "KREI (2013) Table 1-6, inews24 and Kyungbuk Maeil (30 Aug 2013)", "Korea Customs Service (KDC trade statistics)",
                  "Korea-US FTA summary, MAFRA WTO TRQ plan (2017)", "MAFRA dairy industry plan (2013)",
                  "KREI marketing report, aT (2018), livestock HACCP manual", "MAFRA (amount not found)"),
  check.names = FALSE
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
