# Update one row by ID in research.csv as results arrive. Numeric values are
# stored in their displayed units, except ratios explicitly labelled fractions.
RESEARCH <- read.csv("R/research.csv", colClasses = "character",
                     na.strings = NULL, fileEncoding = "UTF-8", check.names = FALSE)
RESEARCH_STATES <- c("확인 완료", "확인 필요", "임시 값", "가상")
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
elasticity_grid <- function(run) {
  id <- "3-1"
  middle <- research_num(id, if (identical(run, "LR")) "long" else "value")
  bounds <- c(research_num(id, "low"), research_num(id, "high"))
  if (all(is.finite(c(bounds, middle))) && bounds[1] <= middle && middle <= bounds[2]) {
    c(bounds[1], middle, bounds[2])
  } else {
    # A verified point estimate is not a verified range. Do not invent bounds.
    middle
  }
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
