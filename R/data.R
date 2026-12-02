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

# ---- 기준선 (모형 보정점) -------------------------------------------
# 기준연도 설정 방식 A: 연동제 도입 전후 분리
#   P* = 2013년 1-7월 평균 수취가격 (도입 전), 연동제 가격 = 8-12월 평균 (도입 후)
BASE <- list(
  P0             = 980.29,    # 도입 전 원유수취가격 (원/L)         [확인 완료]
  P_policy       = 1082.60,   # 도입 후 원유수취가격 (원/L)         [확인 완료]
  Q0             = 2093.073,  # 2013년 원유생산량 (천 톤)           [확인 완료]
  policy_default = 1083,      # 슬라이더 기본값 (도입 후 평균 반올림)
  year           = 2013
)

# 분석 대상: 농가 출하 단계의 원유(가공 전 우유) 시장. 원유 구매자는 유가공업체다.
BASELINE_TBL <- data.frame(
  항목 = c("균형가격 P* (도입 전 1-7월 평균)", "연동제 가격 Ps (도입 후 8-12월 평균)",
           "원유 생산량 Q*", "참고: 연평균 원유수취가격",
           "참고: 원유 기본가격 (연동제 산식 결과)",
           "원유 사용량 (음용유용 / 가공용)", "유제품 수입량 (치즈 / 탈지분유, 제품 중량)",
           "유제품 수입 (원유 환산)", "낙농가 수",
           "분유 재고 (연말, 원유 환산)", "참고: 흰 우유 소매가격 (서울우유 1L)"),
  값   = c("980.29", "1,082.60", "2,093.1", "1,022.92", "834 → 940",
           "1,587.2 / 505.9", "85.1 / 19.7", "1,586.4", "5,873", "91.7 → 92.7", "2,300 → 2,520"),
  단위 = c("원/L", "원/L", "천 톤", "원/L", "원/L", "천 톤", "천 톤", "천 톤", "호", "천 톤", "원/L"),
  연도 = c("2013", "2013", "2013", "2013", "2011.8 → 2013.8", "2013", "2013", "2013", "2013",
           "2012 → 2013", "2013.8.30 인상"),
  출처 = c("낙농진흥회 원유수취가격", "낙농진흥회 원유수취가격", "낙농진흥회 원유생산통계",
           "낙농진흥회 원유수취가격", "KREI(2013) 축산물 유통체계 구축 연구 24쪽",
           "낙농진흥회 원유사용실적 (원자료 농림축산식품부)", "관세청 (낙농진흥회 품목별 수출입)",
           "낙농진흥회 원유수급개황 (원자료 농림축산식품부, 한국유가공협회)",
           "aT(2018) 가공식품 세분시장 현황 표 2-3 (원자료 낙농진흥회)",
           "낙농진흥회 원유수급개황 (월말 분유 재고를 원유로 환산)",
           "대형마트 판매가: KREI(2013) 표 1-6, 아이뉴스24(2013.8.30)"),
  # 숫자가 아직 없는 칸은 '임시 값'이 아니라 '확인 필요'로 둔다 (임시 값 = 숫자는 있으나 출처 확인 전)
  상태 = rep("확인 완료", 11),
  check.names = FALSE
)

# ---- 탄력성 ---------------------------------------------------------
# 팀 조사(이수현): ε 단기 0.20(지인배 외 2016), 장기 0.77(안병일 외 2006 중기 추정치 0.7722를 장기 대리값으로),
#   η −0.49(전상곤 외 2017, −0.491). 문헌이 η를 단기와 장기로 나누지 않으므로 두 기간에 같은 값을 쓴다.
#   σ 0.30은 국내 추정치가 없어 팀이 정한 가정이다.
# Sa 0.43: KREI(2013) 표 1-6 우유가격 결정구조(농식품부 2012), 원재료비 990원 ÷ 소비자가격 2,300원 = 43.0%.
#   2013년 도입 후 수취가격 1,082.60 ÷ 소매가 2,520 = 0.43으로 같다. 범위: 기본가격 940 ÷ 2,520 = 0.37,
#   2013년 인상분 220원 중 원유분 106원 = 0.48.
ELAST_PRESET <- list(
  SR = list(eta_r = -0.49, eps_s = 0.20),
  LR = list(eta_r = -0.49, eps_s = 0.77)
)
ELAST_DEFAULT <- list(Sa = 0.43, sigma = 0.30)

# 원유 수요탄력성 ηa는 문헌에 소매 탄력성만 있을 때 파생수요 공식으로 계산한다.
# 표의 ηa 값은 기본값(Sa, σ, η)으로 계산해 적는다. 범위는 [아래, 위] 구간으로 쓴다.
eta_a_txt <- function(eta) sub("-", "−", sprintf("%.2f (계산)", ELAST_DEFAULT$Sa * eta - (1 - ELAST_DEFAULT$Sa) * ELAST_DEFAULT$sigma))
ELAST_TBL <- data.frame(
  기호       = c("ηa (원유 수요, 유업체)", "ε (원유 공급, 낙농가)", "η (흰 우유 소매 수요)",
                 "Sa (소매가 중 원유 몫)", "σ (원유와 기타 투입 대체)"),
  단기       = c(eta_a_txt(ELAST_PRESET$SR$eta_r), "0.20", "−0.49", "0.43", "0.30"),
  장기       = c(eta_a_txt(ELAST_PRESET$LR$eta_r), "0.77", "−0.49", "0.43", "0.30"),
  # 범위는 한/영 공용 칸이라 숫자만 적고, 범위의 근거는 출처 칸에 적는다
  `타당 범위` = c("계산값", "[0.20, 0.77]", "[−0.66, −0.43]", "[0.37, 0.48]", "[0, 0.5]"),
  출처       = c("파생수요 공식 Sa·η − Sb·σ (Muth)",
                 "단기: 지인배·김현중·서강철(2016) KREI 낙농산업 구조개선 방안 연구 표 6-4 (2002-2015). 장기: 안병일·이현옥·송주호(2006) KREI 표 1-4 중기 추정치 0.7722 (1980-2003). 범위는 두 문헌 값",
                 "전상곤·이균식·하수안(2017) 농촌경제 40(2) 표 3, 음용시유 −0.491 (표준오차 0.196, 1995-2015). 범위는 2014, 2016년 국내 연구",
                 "KREI(2013) 유통체계 구축 연구 표 1-6: 원재료비 990원 ÷ 소비자가격 2,300원 = 43.0% (농식품부 2012). 2013년 수취가격 1,082.60 ÷ 소매가 2,520 = 0.43. 범위는 기본가격 기준 0.37과 2013년 인상분 중 원유 몫 0.48",
                 "팀 가정: 국내 추정치 없음 (전상곤 외 2017, 33쪽 각주 3)"),
  `시장 수준` = c("원유 (농가 출하)", "원유 (농가 출하)", "소매", "원유/소매", "가공"),
  # ηa는 확인된 Sa, η와 가정인 σ로 계산하므로 가정으로 표시한다
  상태       = c("가정", "확인 완료", "확인 완료", "확인 완료", "가정"),
  check.names = FALSE
)

# ---- 가계 영향 (소득계층별, 파급 효과) -----------------------------------
# 팀 조사(이수현): KOSIS 가계동향조사 DT_1L9K106, 2013년 1-4분기 월평균, 전체가구.
#   우유 단일 품목이 없어 '유제품 및 알' 지출 ÷ 소비지출로 계산했다(알 포함이라 우유만의 비중보다 크다).
#   1분위 13,385원 ÷ 861,000원 = 1.55%, 5분위 43,926원 ÷ 3,983,700원 = 1.10%
HOUSEHOLD <- data.frame(
  group        = c("소득 1분위", "소득 5분위"),
  budget_share = c(0.0155, 0.0110)     # 유제품·알 지출 비중 (2013)   [확인 완료]
)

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
         c("정부 재정", "원유값은 유업체가 지급. 수급조절 자금과 가공원료유 지원 금액은 확인 필요", "Public budget", "Processors pay for the milk. Amounts of supply-control funds and manufacturing-milk support to verify"))),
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

# 팀 조사(정진욱, 2026-11-27). 찾지 못한 항목은 '확인 필요'로 두고 찾지 못했다고 적는다.
STRUCTURE_TBL <- data.frame(
  항목 = c("분석 시장 수준", "유통 경로", "원유 판매자", "원유 사용 (2013)",
           "원유 구매자 집중도 (유업체 CR4, HHI)", "유제품 수입 (2013)", "원유 자체 무역",
           "국경 조치 구속 여부", "저장성", "경쟁 가정의 타당성"),
  내용 = c("농가 출하 단계 원유 (원/L, 천 톤)",
           "낙농가 → 집유 주체(낙농진흥회, 협동조합, 유업체) → 유가공업체 → 소매, 급식 → 소비자 (KREI 원유 및 유가공제품 유통 구조, 14쪽)",
           "쿼터를 가진 낙농가 5,873호 (aT 2018 표 2-3, 원자료 낙농진흥회)",
           "음용유용 1,587.2천 톤(76%), 가공용 505.9천 톤(24%), 합계 2,093.1천 톤 (낙농진흥회 원유사용실적)",
           "2012년 원유 사용량 점유율은 서울우유 32.8%, 남양유업 15.5%, 매일유업 12.8%, 빙그레 8.1%, 부산우유 4.6%입니다. CR3 61.1%, CR4 69.2%이고, 상위 5사만으로 계산한 HHI는 약 1,567(실제는 이보다 큼)입니다. 농림축산식품부는 과점형태로 봅니다 (낙농산업 선진화 대책, 2013).",
           "치즈 85.1천 톤, 탈지분유 19.7천 톤 (제품 중량). 치즈는 2012년 77.5천 톤에서 2015년 111.5천 톤으로 늘었습니다 (관세청, 낙농진흥회 수출입통계).",
           "밀크와 크림(HS 0401)의 2013년 수입은 12.1천 톤, 수출은 5.0천 톤으로 국내 생산(2,093.1천 톤)의 1% 미만입니다 (관세청, 낙농진흥회 수출입통계). 원유와 시유는 사실상 교역되지 않습니다.",
           "기준세율은 탈지·전지분유 176%, 버터 89%, 치즈와 밀크·크림 36%입니다 (한·미 FTA 주요내용 30쪽). 분유는 저율관세할당(TRQ) 물량에만 낮은 세율이 붙고, WTO 시장접근물량은 탈지분유 1,034톤입니다 (2017년 운영계획). 2013년 FTA별 TRQ와 소진율은 확인하지 못해 구속 정도는 판단하지 않았습니다.",
           "저유조에서 7℃ 이하(5℃ 이하 권장)로 냉장하고 가급적 48시간 안에 처리합니다 (축산물 HACCP 매뉴얼 155쪽). 오래 두려면 분유로 가공해야 하며, 분유 재고(제품 중량)는 2013년 말 7.3천 톤에서 2014년 말 18.5천 톤으로 늘었습니다 (낙농진흥회 분유재고현황).",
           "판매자는 많지만 구매 측은 상위 3사가 원유의 61%를 쓰는 과점이고, 쿼터와 정해진 가격도 완전경쟁과 다릅니다. 경쟁 가정은 분석을 위한 단순화이며, 유업체의 구매력은 모형에 들어 있지 않습니다."),
  상태 = c("확인 완료", "확인 완료", "확인 완료", "확인 완료", "확인 완료", "확인 완료", "확인 완료",
           "확인 필요", "확인 완료", "확인 완료"),
  check.names = FALSE
)

# ---- 시장 추이 (Part 1 차트) : 낙농진흥회, 확인 완료 ------------------------
TREND <- data.frame(
  year  = 2013:2025,
  price = c(1022.92, 1088.06, 1085.97, 1082.49, 1075.06, 1075.59, 1081.37,
            1082.66, 1093.85, 1115.62, 1180.97, 1245.64, 1249.81),   # 연평균 수취가격 (원/L)
  qty   = c(2093.1, 2214.0, 2168.2, 2069.6, 2058.2, 2040.8, 2049.4,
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
  price  = c(NA, 1083, 980, 1133, 1233),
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
         c("원유는 냉장해도 48시간 안에 처리해야 할 만큼 쉽게 상하므로 원유 시장은 폐쇄 시장으로 봅니다. 원유 자체의 교역량은 확인하지 못했습니다.",
           "Raw milk must be processed within about 48 hours even when chilled, so the raw milk market is treated as closed. Trade in raw milk itself was not verified."),
         c("다만 치즈와 분유 수입은 늘고 있어(치즈 2013년 85.1천 톤 → 2015년 111.5천 톤) 가공용 원유 수요를 줄이는 압력은 모형 밖에 있습니다.",
           "Cheese and powder imports are rising (cheese 85.1 kt in 2013 → 111.5 kt in 2015), so pressure on manufacturing milk demand lies outside the model."))),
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
SOURCES_TBL <- data.frame(
  자료 = c("원유 생산량 (월, 연)", "원유수취가격 (전국, 월)", "원유 용도별 사용량 (2013)",
           "원유 수급과 분유 재고 (원유 환산)", "원유 기본가격과 산식 (2011-2026)", "탄력성 ε, η",
           "가계 지출 비중 (2013)", "흰 우유 소매가격과 가격 구성", "유제품 수출입 (2012-2015)",
           "관세와 TRQ", "원유 구매 점유율, 쿼터 총량", "시장 구조 (유통 경로, 낙농가 수, 저장)",
           "정책 예산"),
  기관 = c("낙농진흥회 원유생산통계", "낙농진흥회 원유수취가격", "낙농진흥회 원유사용실적 (원자료 농림축산식품부)",
           "낙농진흥회 원유수급개황, 분유재고현황",
           "KREI(2013) 유통체계 구축 연구, 농림축산식품부 보도자료, 팀 조사표",
           "KREI: 지인배 외(2016), 안병일 외(2006), 전상곤 외(2017)", "KOSIS 가계동향조사 DT_1L9K106",
           "KREI(2013) 표 1-6, 아이뉴스24·경북매일(2013.8.30)", "관세청 (낙농진흥회 품목별 수출입)",
           "한·미 FTA 주요내용, 농림축산식품부 WTO TRQ 운영계획(2017)",
           "농림축산식품부 낙농산업 선진화 대책(2013)",
           "KREI 유통 구조 보고서, aT(2018), 축산물 HACCP 매뉴얼", "농림축산식품부 (금액 미확인)"),
  상태 = c(rep("확인 완료", 12), "확인 필요"),
  check.names = FALSE
)

# ---- 실제 시장 대조 (후생 결과 > 실제 시장 대조) --------------------------------
# 모형 결과와 비교할 실제 관측값. 원유 생산량은 TREND(확인 완료)에서 계산한다.
# 값이 NA면 화면에 '미입력'으로 표시한다. 보도 수치는 원자료로 확인한 뒤에만 넣는다.
# 재고: 낙농진흥회 원유수급개황의 연말 재고(월말 분유 재고의 원유 환산) 2013년 92,677톤 → 2014년 232,572톤
# 소매가: 서울우유 1L 대형마트 판매가 2,300원 → 2,520원 (2013.8.30, KREI 2013 표 1-6과 아이뉴스24)
REALITY <- list(
  stock  = list(value = (232572 - 92677) / 1000, unit = "천 톤", id = "2-2",
                source = c("낙농진흥회 원유수급개황: 연말 분유 재고(원유 환산) 2013년 92.7 → 2014년 232.6천 톤",
                           "KDC raw milk balance: year-end powder stocks (raw milk equivalent) 92.7 kt in 2013 → 232.6 kt in 2014"),
                status = "확인 완료"),
  retail = list(value = (2520 / 2300 - 1) * 100, unit = "%", id = "2-4",
                source = c("서울우유 1L 대형마트 판매가 2,300원 → 2,520원 (2013.8.30)",
                           "Seoul Milk 1 L large-mart price 2,300 → 2,520 KRW (30 Aug 2013)"),
                status = "확인 완료")
)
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

# ---- 조사 항목 현황 (방법론 > 자료 출처) ---------------------------------------
# docs/자료조사-기준과-역할분담.md의 17개 항목. 상태는 '앱에 값이 들어갔는지'를 뜻한다.
# c(번호, 항목, 영어 항목, 담당, 영어 담당, 앱 위치, 영어 앱 위치, 상태)
RESEARCH_ITEMS <- do.call(rbind, lapply(list(
  # 2026-12-02 팀 조사 반영. 일부만 찾은 항목은 못 찾은 부분을 항목 이름 뒤에 적고 '확인 필요'로 둔다.
  c("1-1", "연동제 산출 공식 원문", "Price-linking formula (original text)", "팀원 1", "Member 1", "정책 개요", "Policy overview", "확인 완료"),
  c("1-2", "도입 배경과 결정 시점", "Background and decision timeline", "팀원 1", "Member 1", "정책 개요", "Policy overview", "확인 완료"),
  c("1-3", "연도별 원유 기본가격과 인상폭", "Annual base price and increases", "팀원 1", "Member 1", "정책 개요, 가격 추이", "Policy overview, price trend", "확인 완료"),
  c("1-4", "2023년 용도별 차등가격제", "2023 use-based differential pricing", "팀원 1", "Member 1", "정책 개요, 가격 추이", "Policy overview, price trend", "확인 완료"),
  c("1-5", "쿼터제 (도입 연도, 초과분 정산, 총량은 2010년 221만 톤)", "Quota system (start, over-quota price, 2010 total 2.21 Mt)", "팀원 1", "Member 1", "정책 개요", "Policy overview", "확인 완료"),
  c("2-1", "2013년 유업체 원유 구매량 (용도별 사용량)", "2013 processor raw milk purchases (use by purpose)", "팀원 2", "Member 2", "2013년 기준선, 시장 구조", "2013 baseline, market structure", "확인 완료"),
  c("2-5", "시장집중도 (2012년 원유 점유율: CR3 61.1%, CR4 69.2%)", "Concentration (2012 raw milk shares: CR3 61.1%, CR4 69.2%)", "팀원 2", "Member 2", "시장 구조", "Market structure", "확인 완료"),
  c("2-6", "유제품 수입량과 FTA 관세 철폐 일정", "Dairy imports and FTA tariff schedule", "팀원 2", "Member 2", "2013년 기준선, 시장 구조", "2013 baseline, market structure", "확인 완료"),
  c("2-7", "원유 저장 기간과 교역 여부 (시유 수출입은 생산의 1% 미만)", "Raw milk storage and trade (fluid milk trade under 1% of output)", "팀원 2", "Member 2", "시장 구조", "Market structure", "확인 완료"),
  c("3-1", "원유 공급탄력성 ε (단기, 장기)", "Supply elasticity ε (short, long run)", "팀원 3", "Member 3", "탄력성과 가정", "Elasticities", "확인 완료"),
  c("3-2", "흰 우유 소매 수요탄력성 η", "Retail white milk demand elasticity η", "팀원 3", "Member 3", "탄력성과 가정", "Elasticities", "확인 완료"),
  c("3-4", "대체탄력성 σ (추정치 없음, 0.30 가정)", "Substitution elasticity σ (no estimate, 0.30 assumed)", "팀원 3", "Member 3", "탄력성과 가정", "Elasticities", "가정"),
  c("3-5", "소득 1분위와 5분위 유제품·알 지출 비중", "Dairy & egg budget share, income quintiles 1 and 5", "팀원 3", "Member 3", "가계 파급", "Household impact", "확인 완료"),
  c("2-4", "흰 우유 소매가격", "White milk retail price", "앱 개발자", "App developer", "실제 시장 대조", "Reality check", "확인 완료"),
  c("3-3", "소매가 중 원유 몫 Sa", "Raw milk share of retail price Sa", "앱 개발자", "App developer", "탄력성과 가정", "Elasticities", "확인 완료"),
  c("2-2", "잉여 원유 재고 (연말 증가분)", "Surplus milk stocks (year-end increase)", "앱 개발자", "App developer", "실제 시장 대조", "Reality check", "확인 완료"),
  c("1-6", "잉여 처리 비용 부담 주체", "Who pays for surplus handling", "앱 개발자", "App developer", "이해관계자별 후생", "Welfare by stakeholder", "확인 필요")
), function(x) data.frame(id = x[1], ko = x[2], en = x[3], who = x[4], who_en = x[5], where = x[6], where_en = x[7], 상태 = x[8])))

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
