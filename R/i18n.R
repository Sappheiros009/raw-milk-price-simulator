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
             "No public 2013 processor shares, CR4 or HHI for raw milk purchases were found. Retail white milk shares differ from raw milk purchase shares and are not used instead.",
             "Cheese 85.1 kt, skim milk powder 19.7 kt (product weight). Cheese rose from 77.5 kt in 2012 to 111.5 kt in 2015 (Customs, KDC trade statistics).",
             "Imports and exports of raw milk itself were not verified. Dairy enters as cheese and powder.",
             "Under the Korea-US FTA cheese tariffs are phased out over item-specific periods, while skim and whole milk powder keep the base tariff with a tariff-rate quota (TRQ). Applied 2013 tariffs and TRQ fill rates were not found, so whether the border measure binds is not judged.",
             "Chilled at 7°C or below (5°C recommended) in farm tanks and processed within about 48 hours (livestock HACCP manual, p. 155). Long storage requires powder; powder output and stocks rose in the 2014 glut (aT, KREI).",
             "Sellers are many, but quotas, collection contracts, co-ops and set prices differ from perfect competition. Buyer concentration was not found, so competition is a simplification for analysis."),
  check.names = FALSE
)

BASELINE_TBL_EN <- data.frame(
  Item = c("Equilibrium price P* (pre-scheme, Jan-Jul avg.)", "Linked price Ps (post-scheme, Aug-Dec avg.)",
           "Raw milk production Q*", "Ref.: annual average farm-gate price",
           "Ref.: raw milk base price (formula result)",
           "Raw milk use (drinking / manufacturing)", "Dairy imports (cheese / skim powder, product weight)", "Dairy farms",
           "Surplus raw milk (converted to powder)", "Ref.: retail price of white milk"),
  Value = c("980.29", "1,082.60", "2,093.1", "1,022.92", "834 → 940",
            "1,587.2 / 505.9", "85.1 / 19.7", "5,873", "To be entered", "To be entered"),
  Unit = c("KRW/L", "KRW/L", "kt", "KRW/L", "KRW/L", "kt", "kt", "farms", "kt", "KRW/L"),
  Source = c("KDC farm-gate price", "KDC farm-gate price", "KDC raw milk production", "KDC farm-gate price",
             "KREI (2013) livestock distribution study, p. 24",
             "KDC raw milk use (from MAFRA)", "Korea Customs Service (KDC trade statistics)",
             "aT (2018) processed food market report, Table 2-3 (from KDC)", "KDC", "KAMIS, Korea Consumer Agency price portal"),
  check.names = FALSE
)

ELAST_TBL_EN <- data.frame(
  Symbol = c("ηa (raw milk demand, processors)", "ε (raw milk supply, farms)", "η (retail white milk demand)",
             "Sa (raw milk share of retail price)", "σ (raw milk vs. other inputs)"),
  Source = c("Derived demand formula Sa·η − Sb·σ (Muth)",
             "Short run: Ji, Kim and Seo (2016), KREI dairy restructuring study, Table 6-4 (2002-2015). Long run: Ahn, Lee and Song (2006), KREI, Table 1-4 medium-run estimate 0.7722 (1980-2003). Range spans the two values",
             "Jeon, Lee and Ha (2017), Journal of Rural Development 40(2), Table 3, fluid milk −0.491 (s.e. 0.196, 1995-2015). Range from 2014 and 2016 Korean studies",
             "To be entered",
             "Team assumption: no Korean estimate (Jeon et al. 2017, p. 33, note 3)"),
  Level = c("Raw milk (farm-gate)", "Raw milk (farm-gate)", "Retail", "Raw milk / retail", "Processing"),
  check.names = FALSE
)

SOURCES_TBL_EN <- data.frame(
  Data = c("Raw milk production (monthly, annual)", "Farm-gate price (national, monthly)", "Raw milk use by purpose (2013)",
           "Raw milk base price and formula (2011-2026)", "Elasticities ε, η", "Household budget shares (2013)",
           "Dairy imports (2012-2015)", "Market structure (channel, farm count, storage)",
           "Retail price of white milk", "Policy budget, buyer concentration"),
  Institution = c("Korea Dairy Committee raw milk production", "Korea Dairy Committee farm-gate price",
                  "Korea Dairy Committee raw milk use (from MAFRA)",
                  "KREI (2013) distribution study, MAFRA press releases, team table",
                  "KREI: Ji et al. (2016), Ahn et al. (2006), Jeon et al. (2017)", "KOSIS Household Income and Expenditure Survey DT_1L9K106",
                  "Korea Customs Service (KDC trade statistics)", "KREI marketing report, aT (2018), livestock HACCP manual",
                  "KAMIS, Korea Consumer Agency price portal", "MAFRA, Korea Fair Trade Commission, KREI"),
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
