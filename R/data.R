# =====================================================================
# 자료 파일: 기준선, 탄력성, 정책 설명, 시장 구조
# - 기준연도: 2013년 (원유가격 연동제 첫 적용 연도)
# - 출처: 낙농진흥회 낙농통계광장 국내통계 (원유생산통계, 원유수취가격)
#   https://dairy.or.kr/kor/sub05/menu_01_3_1.php  (원유생산량, 톤)
#   https://dairy.or.kr/kor/sub05/menu_01_3_3.php  (원유수취가격, 원/L, 전국)
#   2026-11-19 조회. 연 확정치는 차년도 2월 공표.
# - 값을 바꿀 때는 반드시 '출처'와 '상태'를 함께 고친다.
#   상태: "확인 완료" / "확인 필요" / "임시 값"(출처 확인 전 자리표시 값) / "가상"
# =====================================================================

source("R/research.R", local = TRUE, encoding = "UTF-8")

BASE <- list(P0 = research_num("p0"), P_policy = research_num("p_policy"),
             Q0 = research_num("q0"), policy_default = round(research_num("p_policy")), year = 2013)
BASELINE_IDS <- c("p0", "p_policy", "q0", "p_annual", "2-1", "surplus_2013")
ELAST_IDS <- c("3-1", "3-2", "3-3", "3-4")
ELAST_PRESET <- list(
  SR = list(eta_r = research_num("3-2"), eps_s = research_num("3-1")),
  LR = list(eta_r = elast_values("long")[2], eps_s = research_num("3-1", "long"))
)
ELAST_DEFAULT <- list(Sa = sa_default(), sigma = research_num("3-4"))

HOUSEHOLD <- data.frame(group = c("소득 1분위", "소득 5분위"),
                        budget_share = research_num(c("3-5", "3-5-q5")))

# ---- 정책 설명 (Part 1) ---------------------------------------------
# icon: fontawesome 아이콘 이름
# 글쓰기 기준
#   kv     = 항목: 값. 정의, 사실, 수치, 주체처럼 이름 하나에 값 하나가 대응할 때. 값은 명사구로 쓴다.
#   points = 문장. 이유, 목적, 한계, 해석처럼 설명이 필요할 때. 합니다체로 쓴다.
# 각 항목은 c(한국어, 영어). kv는 c(항목, 값, 영어 항목, 영어 값). <b>핵심어</b>, <u>숫자</u> 사용 가능
POLICY_INFO <- list(
  list(bs = "bullseye", title = c("목표", "Goal"),
       points = list(
         c("<b>낙농가 소득</b>과 <b>원유 수급</b>을 안정시키는 것이 목표입니다.",
           "The goal is to stabilise <b>dairy farm income</b> and the <b>raw milk supply</b>."),
         c("예전에는 생산자와 유업체가 <u>3~5년마다</u> 협상해 가격을 정했고, 협상 때마다 갈등이 생겼습니다.",
           "Producers and processors used to negotiate the price <u>every 3 to 5 years</u>, and each round caused conflict."),
         c("그래서 <b>생산비 변동을 가격에 자동으로 반영</b>하도록 바꿨습니다.",
           "The scheme now <b>passes changes in production cost into the price automatically</b>."))),
  list(bs = "gear", title = c("작동 방식", "How it works"),
       kv = list(
         c("산식", "원유기본가격 = 기준원가 + 변동원가", "Formula", "Base price = base cost + variable cost"),
         c("기준원가", "통계청 우유생산비 증감 반영", "Base cost", "Follows Statistics Korea milk production cost"),
         c("변동원가", "소비자물가 상승률 반영", "Variable cost", "Follows consumer price inflation"),
         c("매입 물량", "농가별 쿼터 물량", "Volume bought", "Each farm's quota volume"))),
  list(bs = "bank", title = c("운영 주체", "Who runs it"),
       kv = list(
         c("낙농진흥회", "가격 결정, 집유", "Korea Dairy Committee", "Sets the price, collects milk"),
         c("농림축산식품부", "제도 설계", "Ministry of Agriculture", "Designs the scheme"),
         c("유가공업체", "원유 매입", "Dairy processors", "Buy raw milk"))),
  list(bs = "rulers", title = c("규모와 변화", "Scale and change"),
       kv = list(
         c("첫 적용", "2013년 8월", "First applied", "August 2013"),
         c("한 달 인상", "965.10원 → 1,061.55원 (+96.45원/L)", "One-month rise", "965.10 → 1,061.55 KRW/L (+96.45)"),
         c("연평균 가격", "1,022.92원(2013) → 1,249.81원(2025)", "Annual average", "1,022.92 (2013) → 1,249.81 KRW/L (2025)"))),
  list(bs = "exclamation-triangle", title = c("한계: 사실상의 가격하한", "Limitation: a de facto price floor"),
       points = list(
         c("수요가 줄어도 생산비가 오르면 <b>가격을 낮출 수 없습니다</b>.",
           "When costs rise, <b>the price cannot fall</b> even if demand falls."),
         c("<u>2002년</u>에 도입된 <b>쿼터제</b> 때문에 유업체는 정해진 물량을 의무적으로 사야 합니다.",
           "Under the <b>quota system</b> introduced in <u>2002</u>, processors must buy fixed volumes."),
         c("그래서 이 앱은 연동제를 <b>가격하한</b>으로 모형화합니다.",
           "This app therefore models the scheme as a <b>price floor</b>.")))
)
POLICY_SOURCE <- "산출 공식과 도입 배경의 참고 출처(산식 원문 확인 필요)는 정부 정책 블로그(정책브리핑, blog.naver.com/hellopolicy/220156198742), 규모와 변화는 낙농진흥회 낙농통계광장 자료입니다."

# ---- 시장 구조 (Part 1) ---------------------------------------------
# scope: "policy" 정책 작용 단계, "market" 원유 구매자, "spill" 파급 효과만 반영
VALUE_CHAIN <- data.frame(
  step  = c("낙농가", "집유", "유가공업체", "유통과 소비자"),
  note  = c("원유 판매자 (쿼터 보유)", "낙농진흥회, 조합", "원유 구매자", "가계 파급만 반영"),
  icon  = c("cow", "truck-droplet", "industry", "cart-shopping"),
  li    = c("cow", "truck", "factory", "cart"),
  art   = c("chain-farm", "chain-collect", "chain-processor", "chain-consumer"),  # www/il-*.png
  scope = c("policy", "policy", "market", "spill")
)

STRUCTURE_IDS <- c("market_level", "sellers", "2-5", "2-6", "fta", "2-7", "competition")

# ---- 시장 추이 (Part 1 차트) : 낙농진흥회, 확인 완료 ------------------------
TREND <- data.frame(
  year  = 2013:2025,
  price = c(research_num("p_annual"), 1088.06, 1085.97, 1082.49, 1075.06, 1075.59, 1081.37,
            1082.66, 1093.85, 1115.62, 1180.97, 1245.64, 1249.81),   # 연평균 수취가격 (원/L)
  qty   = c(research_num(c("q0", "q2014")), 2168.2, 2069.6, 2058.2, 2040.8, 2049.4,
            2088.8, 2034.4, 1975.4, 1929.9, 1942.3, 1951.0)          # 원유 생산량 (천 톤)
)
TREND_EVENTS <- data.frame(
  year  = c(2013, 2023),
  label = c("연동제 첫 적용 (2013.8)", "차등가격제 개편 (확인 전)")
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
         c("수량 환산", "원유 1톤 ≈ 1,000L", "Unit conversion", "1 tonne of raw milk ≈ 1,000 L")),
       points = list(
         c("원유는 쉽게 상해서 국제 교역이 거의 없기 때문에 폐쇄 시장으로 봅니다.",
           "Raw milk spoils quickly and is hardly traded internationally, so the market is treated as closed."))),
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
           "The farm-gate price differs from the policy base price."))),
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
           "Who pays changes only the distribution; the total welfare change is the same."))),
  list(title = c("기간과 가계", "Horizon and households"),
       kv = list(
         c("단기와 장기", "원유 공급탄력성 ε와 소매 수요탄력성 η의 차이로만 구분", "Short vs. long run", "Differ only in supply elasticity ε and retail demand elasticity η"),
         c("가계 부담", "원유가 상승분 × Sa만큼 흰 우유 소매가에 전가 (근사)", "Household burden", "Raw milk price rise × Sa passed into white milk retail price (approximation)")),
       points = list(
         c("가계 부담 계산에는 탄력성을 쓰지 않으므로 단기와 장기 결과가 같습니다.",
           "Elasticities are not used for the household burden, so short- and long-run results are the same.")))
)

# ---- 분석 개요 (방법론 > 분석 개요) ----------------------------------------
ABOUT_KV <- list(
  c("과목", "식품가격분석론 (LESE412)", "Course", "Food Price Analysis (LESE412)"),
  c("팀", "Group 4", "Team", "Group 4"),
  c("팀원", "정진욱, 최재령, 이수현, 배현민", "Members", "정진욱, 최재령, 이수현, 배현민"),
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

# ---- 방법론 페이지 출처 목록 -------------------------------------------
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
SURPLUS_DEFAULT <- list(Pv = 0, payer = "gov")
PAYER_CHOICES <- c("정부 매입" = "gov", "유업체 매입" = "proc")


DEMO_PRESETS <- list(
  introduction = list(scenario = "base", run = "SR", payer = "gov"),
  pre = list(scenario = "pre", run = "SR", payer = "gov"),
  increase = list(scenario = "up50", run = "SR", payer = "gov"),
  processor = list(scenario = "base", run = "LR", payer = "proc")
)
