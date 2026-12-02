# =====================================================================
# 자료 파일: 기준선, 탄력성, 정책 설명, 시장 구조
# - 기준연도: 2013년 (원유가격 연동제 첫 적용 연도)
# - 출처: 낙농진흥회 낙농통계광장 국내통계 (원유생산통계, 원유수취가격)
#   https://dairy.or.kr/kor/sub05/menu_01_3_1.php  (원유생산량, 톤)
#   https://dairy.or.kr/kor/sub05/menu_01_3_3.php  (원유수취가격, 원/L, 전국)
#   2026-11-19 조회. 연 확정치는 차년도 2월 공표.
# - 팀 자료조사(구글 문서 '농식품가격분석론 팀플'의 배현민, 정진욱, 이수현 탭, 2026-11-27 전후 작성)의
#   실측값을 2026-12-02에 반영했다. 팀원이 원문을 열어 확인한 값은 '확인 완료'로 둔다.
# - 팀이 찾지 못한 7개 항목(Sa, 소매가격, 재고, 원유 교역·관세, 집중도, 예산, 쿼터 총량)은 원문을 다시 찾아
#   검증한 뒤 넣었다. 출처, 쪽, 계산은 docs/출처-검증-기록.md에 있다.
# - 값을 바꿀 때는 반드시 '출처'와 '상태'를 함께 고친다.
#   상태: "확인 완료" / "확인 필요" / "임시 값"(출처 확인 전 자리표시 값) / "가정"(문헌 값이 없어 팀이 정한 값) / "가상"
# =====================================================================

# 값, 출처, 상태는 R/research.csv 한 곳에서 관리한다 (자료 목록 일원화, PR #10).
# 탄력성 기본값은 팀 자료조사(이수현)의 ε 0.20/0.77, η −0.49이고, 송주호 외(2005)의 ε 0.2992, η −0.96은 범위와 비교 추정치로 남긴다.
# Sa 0.43은 KREI(2013) 표 1-6에서 검증했고, σ 0.30은 국내 추정치가 없어 팀이 정한 가정이다. 출처와 계산은 docs/출처-검증-기록.md에 있다.
source("R/research.R", local = TRUE, encoding = "UTF-8")

BASE <- list(P0 = research_num("p0"), P_policy = research_num("p_policy"),
             Q0 = research_num("q0"), policy_default = round(research_num("p_policy")), year = 2013)
BASELINE_IDS <- c("p0", "p_policy", "q0", "p_annual", "1-3", "2-1", "2-1-b", "imports_rme", "farms",
                  "surplus_2013", "2-4-pre", "2-4-post", "pv", "pv-2013")
ELAST_IDS <- c("3-1", "3-2", "3-3", "3-4")
ELAST_PRESET <- list(
  SR = list(eta_r = research_num("3-2"), eps_s = research_num("3-1")),
  LR = list(eta_r = elast_values("long")[2], eps_s = research_num("3-1", "long"))
)
ELAST_DEFAULT <- list(Sa = sa_default(), sigma = research_num("3-4"))

HOUSEHOLD <- data.frame(group = paste0("소득 ", 1:5, "분위"),
                        budget_share = research_num(c("3-5", "3-5-q2", "3-5-q3", "3-5-q4", "3-5-q5")))

# ---- 정책 설명 (Part 1) ---------------------------------------------
# icon: fontawesome 아이콘 이름
# 글쓰기 기준
#   kv     = 항목: 값. 정의, 사실, 수치, 주체처럼 이름 하나에 값 하나가 대응할 때. 값은 명사구로 쓴다.
#   points = 문장. 이유, 목적, 한계, 해석처럼 설명이 필요할 때. 합니다체로 쓴다.
# 각 항목은 c(한국어, 영어). kv는 c(항목, 값, 영어 항목, 영어 값). <b>핵심어</b>, <u>숫자</u> 사용 가능
POLICY_INFO <- list(
  list(bs = "bullseye", title = c("목표와 도입 배경", "Goal and background"),
       points = list(
         c("<b>낙농가 소득</b>과 <b>원유 수급</b>을 안정시키고, 가격 협상 때마다 생기던 갈등을 없애는 것이 목표입니다.",
           "The goal is to stabilise <b>dairy farm income</b> and the <b>raw milk supply</b>, and to end the conflict that came with every price negotiation."),
         c("<u>2011년</u> 사료값 급등과 구제역 뒤 생산자단체가 <u>173원/L</u> 인상을 요구했고, 협상이 깨지자 납유를 거부해 우유 공급이 멈췄습니다.",
           "In <u>2011</u>, after feed prices soared and foot-and-mouth disease hit, farmers demanded <u>173 KRW/L</u> more; when talks failed they stopped deliveries and milk supply halted."),
         c("정부 중재로 기본가격을 <u>704원에서 834원/L</u>로 올렸고, <u>2011년 12월</u> 생산비 연동제 도입에 합의했습니다.",
           "Government mediation raised the base price from <u>704 to 834 KRW/L</u>, and in <u>December 2011</u> the industry agreed to link the price to production cost."))),
  list(bs = "gear", title = c("작동 방식 (2013년 산식)", "How it works (2013 formula)"),
       kv = list(
         c("산식", "원유기본가격 = 기준원가 + 변동원가", "Formula", "Base price = base cost + variable cost"),
         c("기준원가", "전년 기준원가 + 통계청 우유생산비 증감액 (첫해 834원/L에서 시작)", "Base cost", "Last year's base cost + change in Statistics Korea milk production cost (starting from 834 KRW/L)"),
         c("변동원가", "전년 변동원가 × 소비자물가 상승률 (총지수)", "Variable cost", "Last year's variable cost × CPI inflation (all items)"),
         c("적용 시점", "매년 8월 1일", "Applied", "1 August every year"),
         c("매입 물량", "농가별 쿼터 물량 (유업체 의무 매입)", "Volume bought", "Each farm's quota volume (processors must buy it)"))),
  list(bs = "bank", title = c("운영 주체", "Who runs it"),
       kv = list(
         c("낙농진흥회", "가격 결정, 집유", "Korea Dairy Committee", "Sets the price, collects milk"),
         c("원유가격조정협상위원회", "2017년부터 인상폭 협상", "Price negotiation committee", "Negotiates the change from 2017"),
         c("농림축산식품부", "제도 설계", "Ministry of Agriculture", "Designs the scheme"),
         c("유가공업체", "원유 매입 (오른 가격 지급)", "Dairy processors", "Buy raw milk (pay the higher price)"))),
  list(bs = "rulers", title = c("규모", "Scale"),
       kv = list(
         c("첫 적용", "2013년 8월 1일", "First applied", "1 August 2013"),
         c("기본가격", "834원 → 940원/L (+106원, +12.7%)", "Base price", "834 → 940 KRW/L (+106, +12.7%)"),
         c("2013년 산식 대입값", "생산비 +99원/L, 소비자물가 +2.2%", "2013 inputs", "Production cost +99 KRW/L, CPI +2.2%"),
         c("농가 수취가격", "7월 965.10원 → 8월 1,061.55원/L (+96.45원)", "Farm-gate price", "Jul 965.10 → Aug 1,061.55 KRW/L (+96.45)"),
         c("원유 사용량", "2,093.1천 톤 (2013년, 음용유용 1,587.2천 톤)", "Raw milk used", "2,093.1 kt (2013; 1,587.2 kt for drinking milk)"),
         c("쿼터 총량", "221만 톤 (2010년, 구제역 전 기준)", "Total quota", "2.21 Mt (2010, before foot-and-mouth disease)"),
         c("정부 재정", "가격을 받치는 직접 지출 없음 (원유값은 유업체가 지급). 수급조절 자금과 가공원료유 지원의 2013년 금액은 확인 필요", "Public budget", "No direct outlay supporting the price (processors pay for the milk). 2013 amounts of supply-control funds and manufacturing-milk support to verify"))),
  list(bs = "clock-history", title = c("제도 변화", "How it has changed"),
       kv = list(
         c("2002년", "잉여원유차등가격제(쿼터제) 도입", "2002", "Surplus milk differential pricing (quota) introduced"),
         c("2013년 8월", "생산비 연동제 첫 적용 (940원/L)", "Aug 2013", "Cost-linked pricing first applied (940 KRW/L)"),
         c("2016년 8월", "첫 인하 (922원/L, −18원)", "Aug 2016", "First cut (922 KRW/L, −18)"),
         c("2017년 8월", "변동원가 폐지. 생산비 증감액의 90-110% 안에서 협상, 증감률이 ±4% 미만이면 동결", "Aug 2017", "Variable cost dropped. Negotiate within 90-110% of the cost change; freeze if it is under ±4%"),
         c("2023년 1월", "용도별 차등가격제: 음용유 996원, 가공유 800원/L", "Jan 2023", "Use-based pricing: drinking 996, manufacturing 800 KRW/L"),
         c("2023년 10월", "음용유 1,084원/L, 2024-2026년 동결", "Oct 2023", "Drinking milk 1,084 KRW/L, frozen 2024-2026"))),
  list(bs = "exclamation-triangle", title = c("한계: 사실상의 가격하한", "Limitation: a de facto price floor"),
       points = list(
         c("수요가 줄거나 생산비가 내려도 <b>가격이 잘 내려가지 않습니다</b>. 2015년에는 생산비가 14원 내렸지만 규정이 없어 동결됐습니다.",
           "Even when demand or costs fall, <b>the price rarely falls</b>. In 2015 costs fell by 14 KRW but the price was frozen for lack of a rule."),
         c("<u>2002년</u> 쿼터제로 유업체는 쿼터 물량을 의무적으로 사고, 초과분은 낮은 값(정상가의 70% 또는 국제가격)에 정산했습니다.",
           "Under the <u>2002</u> quota system processors must buy quota milk, and over-quota milk was settled at a lower price (70% of normal or the world price)."),
         c("그래서 이 앱은 연동제를 <b>가격하한</b>으로 모형화합니다.",
           "This app therefore models the scheme as a <b>price floor</b>.")))
)
POLICY_SOURCE <- "목표와 산식: KREI(2013) 「물가안정을 위한 축산물과 축산식품 유통체계 구축 연구(3/4차연도)」 21-27쪽, 농림축산식품부(2013) 「낙농산업 선진화 대책」. 도입 배경: 연합뉴스, 한겨레(2011년 8월). 기본가격 추이: 팀 조사표(낙농진흥회 자료와 언론 보도 교차 확인). 차등가격제: 농림축산식품부 보도자료(2022.7.10, 2024.5.30). 수취가격과 사용량: 낙농진흥회."

# ---- 시장 구조 (Part 1) ---------------------------------------------
# scope: "policy" 정책 작용 단계, "market" 원유 구매자, "spill" 파급 효과만 반영
VALUE_CHAIN <- data.frame(
  step  = c("낙농가", "집유", "유가공업체", "유통과 소비자"),
  note  = c("원유 판매자 (쿼터 보유)", "낙농진흥회, 조합, 유업체", "원유 구매자", "가계 파급만 반영"),
  icon  = c("cow", "truck-droplet", "industry", "cart-shopping"),
  li    = c("cow", "truck", "factory", "cart"),
  art   = c("chain-farm", "chain-collect", "chain-processor", "chain-consumer"),  # www/il-*.png
  scope = c("policy", "policy", "market", "spill")
)

STRUCTURE_IDS <- c("market_level", "channel", "sellers", "use_2013", "2-5", "imports_2013", "2-6", "fta", "fta_trq", "2-7", "competition")

# ---- 시장 추이 (Part 1 차트) : 낙농진흥회, 확인 완료 ------------------------
TREND <- data.frame(
  year  = 2013:2025,
  price = c(research_num("p_annual"), 1088.06, 1085.97, 1082.49, 1075.06, 1075.59, 1081.37,
            1082.66, 1093.85, 1115.62, 1180.97, 1245.64, 1249.81),   # 연평균 수취가격 (원/L)
  qty   = c(research_num(c("q0", "q2014")), 2168.2, 2069.6, 2058.2, 2040.8, 2049.4,
            2088.8, 2034.4, 1975.4, 1929.9, 1942.3, 1951.0),         # 원유 생산량 (천 톤)
  # 연말 시점 음용유 기본가격 (원/L). 팀 조사표(배현민, 낙농진흥회 자료와 언론 보도 교차 확인)
  base  = c(940, 940, 940, 922, 922, 926, 926, 926, 947, 999, 1084, 1084, 1084)
)
TREND_EVENTS <- data.frame(
  year  = c(2013, 2017, 2023),
  label = c("연동제 (2013.8)", "산식 개편 (2017.8)", "차등가격제 (2023.1)")
)

# ---- 2013년 월별 원유수취가격 (기준연도 근거 차트) : 낙농진흥회, 확인 완료 ----------
MONTHLY_2013 <- data.frame(
  month = 1:12,
  price = c(989.30, 988.29, 986.53, 984.02, 977.22, 971.58, 965.10,
            1061.55, 1071.35, 1087.08, 1095.73, 1097.30)
)

# ---- 시나리오 (사이드바 드롭다운) ----------------------------------------
SCENARIOS <- data.frame(
  id     = c("custom", "base", "pre", "up50", "up150"),
  name   = c("직접 설정", "2013년 연동제 도입 (8-12월 평균)", "도입 전 수준 (정책 없음)",
             "도입 후 +50원 추가 인상 (가상)", "도입 후 +150원, 장기 (가상)"),
  price  = c(NA, BASE$policy_default, floor(BASE$P0), BASE$policy_default + 50, BASE$policy_default + 150),
  run    = c(NA, "SR", "SR", "SR", "LR"),
  source = c("-", "낙농진흥회 원유수취가격", "낙농진흥회 원유수취가격", "가상 시나리오", "가상 시나리오"),
  상태   = c("-", "확인 완료", "확인 완료", "가상", "가상"),
  check.names = FALSE
)

# ---- 모형 가정 (주제별 묶음. 사실은 kv, 이유와 한계는 문장) ------------------------
ASSUMPTION_GROUPS <- list(
  list(title = c("시장과 곡선", "Market and curves"),
       kv = list(
         c("분석 대상", "농가 출하 단계의 원유 시장", "Market", "Farm-gate raw milk market"),
         c("판매자", "낙농가", "Sellers", "Dairy farms"),
         c("구매자", "유가공업체", "Buyers", "Dairy processors"),
         c("시장 형태", "국내 폐쇄 시장", "Market type", "Closed domestic market"),
         c("곡선 형태", "기준점 근방에서 선형", "Curves", "Linear near the base point"),
         c("수량 환산", "원유 1톤 ≈ 1,000L (실제 밀도로는 약 970L)", "Unit conversion", "1 tonne of raw milk ≈ 1,000 L (about 970 L at actual density)")),
       points = list(
         c("원유는 냉장해도 48시간 안에 처리해야 할 만큼 쉽게 상하고, 2013년 원유와 시유 교역은 국내 생산의 1% 미만이었습니다. 관세보다 저장성이 수입을 막으므로 원유 시장은 폐쇄 시장으로 봅니다.",
           "Raw milk must be processed within about 48 hours even when chilled, and trade in raw and fluid milk was under 1% of domestic output in 2013. Perishability rather than tariffs keeps imports out, so the raw milk market is treated as closed."),
         c("다만 치즈와 분유 수입은 늘고 있어(치즈 2013년 85.1천 톤 → 2015년 111.5천 톤) 가공용 원유 수요를 줄이는 압력은 모형 밖에 있습니다.",
           "Cheese and powder imports are rising (cheese 85.1 kt in 2013 → 111.5 kt in 2015), so pressure on manufacturing milk demand lies outside the model."),
         c("원유 밀도는 약 1.03kg/L라서 1톤은 실제로 약 970L입니다. 1톤을 1,000L로 환산하므로 앱의 금액(억 원)은 약 3% 크게 나옵니다. 모든 금액이 같은 비율로 커지므로 이해관계자 간 비교와 이전효율은 바뀌지 않습니다.",
           "Raw milk weighs about 1.03 kg/L, so a tonne is about 970 L. Converting a tonne as 1,000 L makes money amounts (₩) about 3% too large. All amounts scale by the same ratio, so comparisons between stakeholders and transfer efficiency do not change."))),
  list(title = c("기준연도와 가격", "Base year and prices"),
       kv = list(
         c("기준연도", "2013년 (연동제 첫 적용)", "Base year", "2013 (first year of the scheme)"),
         c("균형가격 P*", "도입 전(1-7월) 평균 원유수취가격", "Equilibrium price P*", "Average farm-gate price before the scheme (Jan-Jul)"),
         c("연동제 가격 Ps", "도입 후(8-12월) 평균 원유수취가격", "Linked price Ps", "Average farm-gate price after the scheme (Aug-Dec)"),
         c("가격 자료", "낙농진흥회 원유수취가격 (기본가격 + 성분과 위생 인센티브)", "Price data", "KDC farm-gate price (base price + component and hygiene incentives)")),
       points = list(
         c("도입 전에도 쿼터와 협상가격이 있었으므로, 도입 전 가격이 완전한 시장균형은 아닙니다.",
           "Quotas and negotiated prices existed before the scheme, so the pre-scheme price is not a pure market equilibrium."),
         c("원유수취가격은 정책이 정하는 기본가격과 차이가 있습니다.",
           "The farm-gate price differs from the policy base price."),
         c("Q*는 2013년 연간 생산량이라 도입 후인 8-12월 생산도 들어 있습니다. 월별 생산량으로 도입 전 수준을 따로 잡지 않은 단순화이며, 단기 공급 반응이 작아(ε 0.20) 차이는 크지 않다고 봅니다.",
           "Q* is 2013 annual output, so it includes production in Aug-Dec after the scheme began. This is a simplification instead of a separate pre-scheme level from monthly output; with a small short-run supply response (ε 0.20) the difference is small."))),
  list(title = c("가격하한과 비용", "Price floor and costs"),
       kv = list(
         c("가격", "낙농가 수취가격 = 유업체 구매가격 = Ps", "Price", "Farm price = processor price = Ps"),
         c("수량 쐐기", "남는 원유 Qs − Qd", "Quantity wedge", "Surplus Qs − Qd"),
         c("남는 원유 처리", "매입 후 분유로 전환, 처분가치 Pv 회수", "Surplus handling", "Bought and turned into powder, salvage value Pv"),
         c("비용 부담", "정부(기본, 강의 모형) 또는 유업체(쿼터 의무 매입)", "Who pays", "Government (default, lecture model) or processors (quota purchase)")),
       points = list(
         c("연동제 가격은 수요가 줄어도 내려가지 않으므로 가격하한(wedge)으로 모형화합니다.",
           "The linked price does not fall when demand falls, so it is modelled as a price floor (wedge)."),
         c("비용을 누가 내는지는 분배만 바꾸고, 사회 전체 후생 변화는 같습니다.",
           "Who pays changes only the distribution; the total welfare change is the same."),
         c("실제로는 유업체가 쿼터 물량을 사서 남는 원유를 분유로 쌓았으므로 실제 부담은 유업체 쪽에 가깝습니다. 기본값을 정부 매입으로 둔 것은 강의의 가격지지 모형과 비교하기 위해서이며, 사이드바에서 유업체 매입으로 바꿀 수 있습니다.",
           "In practice processors bought the quota milk and stored the surplus as powder, so the real burden sits closer to processors. The default is government purchase to match the lecture's price-support model; switch to processor purchase in the sidebar."),
         c("처분가치 Pv의 기본값은 2013년 쿼터 초과 원유 정산가(국제가격 기준)가 확인되면 그 값이고, 확인 전에는 강의 모형과 같은 0입니다. 실제로는 남는 원유가 분유로 팔렸으므로 0일 때의 처리 비용 G와 사회 전체 손실은 상한에 가깝습니다.",
           "The default salvage value Pv is the 2013 over-quota settlement price (world-price based) once verified, and 0 as in the lecture model until then. In practice surplus milk was sold as powder, so with 0 the handling cost G and total loss are close to an upper bound."))),
  list(title = c("기간과 가계", "Horizon and households"),
       kv = list(
         c("단기와 장기", "원유 공급탄력성 ε로만 구분 (η는 문헌 값이 하나라 같은 값)", "Short vs. long run", "Differ only in supply elasticity ε (one literature value for η, used in both)"),
         c("가계 부담", "원유가 상승분 × Sa만큼 흰 우유 소매가에 전가 (근사)", "Household burden", "Raw milk price rise × Sa passed into white milk retail price (approximation)"),
         c("지출 비중", "KOSIS 가계동향조사 '유제품 및 알' 비중 (2013년)", "Budget share", "KOSIS household survey, 'dairy and eggs' share (2013)")),
       points = list(
         c("가계 부담 계산에는 탄력성을 쓰지 않으므로 단기와 장기 결과가 같습니다.",
           "Elasticities are not used for the household burden, so short- and long-run results are the same."),
         c("우유만의 지출 비중이 통계에 없어 알을 포함한 비중을 썼습니다. 그래서 부담률은 실제보다 조금 크게 나올 수 있습니다.",
           "No milk-only share is published, so the share includes eggs. The burden may therefore be slightly overstated.")))
)

# ---- 분석 개요 (방법론 > 분석 개요) ----------------------------------------
ABOUT_KV <- list(
  c("과목", "식품가격분석론 (LESE412)", "Course", "Food Price Analysis (LESE412)"),
  c("팀", "Group 4", "Team", "Group 4"),
  c("팀원", "정진욱, 최재령, 이수현, 배현민", "Members", "JINUK JUNG, JAERYEONG CHOI, SUHYEON LEE, HYEONMIN BAE"),
  c("사용자", "농림축산식품부 낙농 정책 담당 분석가", "User", "Dairy policy analyst, Ministry of Agriculture"),
  c("분석 시장", "농가 출하 단계의 원유 시장 (원/L, 천 톤)", "Market", "Farm-gate raw milk market (KRW/L, kt)"),
  c("기준연도", "2013년", "Base year", "2013")
)
ABOUT_POINTS <- list(
  c("연동제로 원유가격이 오르면 낙농가 소득 보전(ΔPS)에 비해 유가공업체와 소비자의 손실, 잉여 원유 처리 비용은 단기와 장기에 각각 얼마이며, 저소득층과 고소득층 가계의 실질 부담은 어느 수준인지 분석합니다.",
    "When the scheme raises the raw milk price, we analyse how large processor and consumer losses and surplus handling costs are relative to farm income support (ΔPS) in the short and long run, and the real burden on low- and high-income households."),
  c("2013년은 연동제가 처음 적용된 해라서 도입 전(1-7월)과 도입 후(8-12월) 가격을 모두 관측할 수 있습니다.",
    "2013 is the first year of the scheme, so prices both before (Jan-Jul) and after (Aug-Dec) are observed.")
)

# ---- 실제 시장 대조: 모형과 실제가 다를 수 있는 이유 (관측값은 research.csv의 q2014, 2-2, 2-4) ----
REALITY_CAUSES <- list(
  c("분유 재고: 원유로 환산한 연말 재고는 2013년 92.7천 톤에서 2014년 232.6천 톤으로 늘었습니다(낙농진흥회). 여기에는 사료값 인하와 따뜻한 날씨로 생산이 는 영향도 섞여 있습니다(KREI 2014).",
    "Powder stocks: year-end stocks in raw milk equivalent rose from 92.7 kt (2013) to 232.6 kt (2014) (KDC). Cheaper feed and mild weather also raised output (KREI 2014)."),
  c("유제품 수입: 치즈 수입이 2013년 85.1천 톤에서 2014년 97.2천 톤으로 14% 늘었습니다(관세청). 수입이 늘면 국산 원유 수요가 줄어듭니다.",
    "Dairy imports: cheese imports rose 14% from 85.1 kt in 2013 to 97.2 kt in 2014 (Customs). More imports reduce demand for domestic raw milk."),
  c("쿼터 정산 방식: 2010년 말-2012년 말에는 구제역 뒤 증산을 위해 쿼터 초과분에도 정상 유대를 줬습니다. 정산 방식이 바뀌면 공급 반응도 달라집니다.",
    "Quota settlement: from late 2010 to late 2012 over-quota milk received the normal price to rebuild output after foot-and-mouth disease. Changing settlement rules change the supply response."),
  c("유업체·유통 마진: 2013년 서울우유 1L는 220원 올랐지만 그중 원유분은 106원이었습니다. 실제 소매가 상승률이 Sa × 원유가 상승률보다 크면 가공과 유통 단계의 마진이 더해졌다는 뜻입니다.",
    "Processor and retail margins: Seoul Milk 1 L rose 220 KRW in 2013, of which raw milk was 106 KRW. A retail rise above Sa × the raw milk rise means processing and retail margins were added.")
)

# ---- 모형 검증 예제 (방법론 페이지) ------------------------------------
# 강의 L11 Supply Policy 6쪽 "Support price with government purchases"의 면적 공식:
#   ΔCS = −(a + b),  ΔPS = a + b + c,  G = b + c + d + e,  Net = −(b + d + e)
#   재판매 가치 v가 있으면 G = (Ps − v)(Qs − Qd)
# 슬라이드에는 숫자 예제가 없으므로 교과서형 숫자를 넣어 면적을 손으로 계산하고 앱과 대조한다.
#   Qd = 100 − P, Qs = P → P* = 50, Q* = 50 (|η| = ε = 1), Ps = 60
#   Qd = 40, Qs = 60, 잉여 20
#   a + b = (60−50)(50+40)/2 = 450   (소비자 → 생산자 이전, 앱의 A)
#   c     = (60−50)(60−40)/2 = 100   (새 생산자 이득, 앱의 B)
#   ΔCS = −450, ΔPS = 550, G = 60 × 20 = 1200, b + d + e = 1200 − 100 = 1100 (DWL, 앱의 D)
#   재판매 v = 20: G = (60 − 20) × 20 = 800, DWL = 800 − 100 = 700
VALIDATION_CASE <- list(
  label = "강의 L11 6쪽 가격지지 면적 공식 + 교과서형 수치 (Qd = 100 − P, Qs = P, Ps = 60)",
  P0 = 50, Q0 = 50, eta = -1, eps = 1, Ps = 60, Pv = 0, Pv_resale = 20,
  expected = list(Qd = 40, Qs = 60, stock = 20, A = 450, B = 100, dCS = -450, dPS = 550,
                  G = 1200, DWL = 1100, G_resale = 800, DWL_resale = 700),
  status = "강의 공식 대조 완료 (슬라이드에 숫자 예제 없음)"
)

# ---- 잉여 원유 처리 설정 ---------------------------------------------
SURPLUS_DEFAULT <- list(Pv = pv_default(), payer = "gov")   # Pv: 확인된 2013년 초과 원유 정산가, 없으면 팀 가정 0
PAYER_CHOICES <- c("정부 매입" = "gov", "유업체 매입" = "proc")


DEMO_PRESETS <- list(
  introduction = list(scenario = "base", run = "SR", payer = "gov"),
  pre = list(scenario = "pre", run = "SR", payer = "gov"),
  increase = list(scenario = "up50", run = "SR", payer = "gov"),
  processor = list(scenario = "base", run = "LR", payer = "proc")
)
