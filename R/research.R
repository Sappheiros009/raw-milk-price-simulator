# Update one row by ID in research.csv as results arrive. Numeric values are
# stored in their displayed units, except ratios explicitly labelled fractions.
RESEARCH <- read.csv("R/research.csv", colClasses = "character",
                     na.strings = NULL, fileEncoding = "UTF-8", check.names = FALSE)
# '가정': 문헌 추정치가 없어 팀이 정한 값 (예: σ)
RESEARCH_STATES <- c("확인 완료", "확인 필요", "임시 값", "가정", "가상")
stopifnot(!anyDuplicated(RESEARCH$id), all(nzchar(RESEARCH$id)),
          all(RESEARCH$status %in% RESEARCH_STATES))
research <- function(id) {
  i <- match(id, RESEARCH$id)
  if (anyNA(i)) stop("Unknown research ID: ", paste(id[is.na(i)], collapse = ", "))
  RESEARCH[i, , drop = FALSE]
}
research_num <- function(id, col = "value", verified_only = FALSE) {
  r <- research(id)
  v <- suppressWarnings(as.numeric(r[[col]]))
  if (verified_only) v[r$status != "확인 완료"] <- NA_real_
  v
}
research_fmt <- function(x, digits = 2, mark = "미입력") {
  ifelse(is.na(x), mark, formatC(x, format = "f", digits = digits, big.mark = ","))
}
# 민감도 표의 공급탄력성 행: 문헌 추정치만 쓴다 (단기 기본, 비교 추정치, 장기 기본).
# 기간(run)과 관계없이 같은 행을 보여 주고, 현재 값에 가까운 칸을 강조한다. 새 범위를 지어내지 않는다.
elasticity_grid <- function(run) {
  v <- c(research_num("3-1", "low"), research_num("3-1"), research_num("3-1-alt"),
         research_num("3-1", "long"), research_num("3-1", "high"))
  v <- sort(unique(round(v[is.finite(v)], 4)))
  if (length(v) > 3) v <- v[c(1, ceiling(length(v) / 2), length(v))]
  v
}

elasticity_ranges <- function() {
  lo <- research_num(ELAST_IDS, "low")
  hi <- research_num(ELAST_IDS, "high")
  ifelse(is.finite(lo) & is.finite(hi), paste(research_fmt(lo), "–", research_fmt(hi)), "–")
}

derived_status <- function() {
  st <- elast_status()[2:4]
  if (all(st == "확인 완료")) "확인 완료"
  else if (any(st == "임시 값")) "임시 값"
  else if (any(st == "가상")) "가상"
  else if (any(st == "가정")) "가정"
  else "확인 필요"
}

market_observations <- function() {
  q <- research_num(c("q0", "q2014"), verified_only = TRUE)
  retail <- research_num("2-4", verified_only = TRUE)
  pre_post <- research_num(c("2-4-pre", "2-4-post"), verified_only = TRUE)
  if (is.na(retail) && all(is.finite(pre_post)) && all(pre_post > 0))
    retail <- 100 * (pre_post[2] / pre_post[1] - 1)
  c(100 * (q[2] / q[1] - 1), research_num("2-2", verified_only = TRUE), retail)
}


# 처분가치 Pv 기본값: 2013년 쿼터 초과 원유 정산가가 '확인 완료'이면 그 값, 아니면 팀 가정(강의 모형의 0)
pv_default <- function() {
  pv <- research_num("pv-2013", verified_only = TRUE)
  if (is.finite(pv)) pv else research_num("pv")
}

sa_default <- function() {
  sa <- research_num("3-3", verified_only = TRUE)
  if (is.finite(sa)) return(sa)
  base <- research_num("p0", verified_only = TRUE)
  retail <- research_num("2-4-pre", verified_only = TRUE)
  ratio <- base / retail
  if (is.finite(ratio) && ratio >= 0.2 && ratio <= 0.8) return(round(ratio, 3))
  research_num("3-3")
}

elast_values <- function(period = "value") {
  v <- research_num(ELAST_IDS, period)
  if (period == "long" && is.na(v[2])) v[2] <- research_num("3-2")
  v[3] <- sa_default()
  v
}

sa_from_retail <- function() {
  ratio <- research_num("p0", verified_only = TRUE) / research_num("2-4-pre", verified_only = TRUE)
  is.finite(ratio) && ratio >= 0.2 && ratio <= 0.8
}

elast_status <- function() {
  s <- research(ELAST_IDS)$status
  if (sa_from_retail()) s[3] <- "확인 완료"
  s
}

market_status <- function() {
  s <- research(c("q2014", "2-2", "2-4"))$status
  s[is.finite(market_observations())] <- "확인 완료"
  s[!is.finite(market_observations())] <- "확인 필요"
  s
}
