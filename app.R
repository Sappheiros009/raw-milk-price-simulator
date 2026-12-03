# =====================================================================
# 원유가격 연동제 정책 시뮬레이터 (LESE412 기말 프로젝트)
# 실행: R에서 shiny::runApp("이 폴더 경로")   (한글 자료 때문에 UTF-8 로캘 권장)
# 계산은 R/model.R 의 simulate() 하나만 사용한다.
# 기준연도 2013년, 자료는 낙농진흥회 낙농통계광장.
#
# 화면 설계 원칙
#   - 사용자: 탄력성과 원유가격을 바꿔 가며 결과를 예측하는 정책 분석가
#   - 핵심 메시지: "가격이 이러면, 탄력성이 이러면 → 결과는 이렇다"
#   - 일관성: 후생은 모두 '변화량(Δ, 부호 포함)'으로, 개념마다 색 하나
#       낙농가 = 초록, 유업체 = 빨강, 잉여 원유 처리 = 청회색, 사회 전체 = 금색
#   - 글꼴은 Pretendard 하나 (화면: www/webfonts, 그래프: fonts/SimSans = Pretendard 부분집합)
#
# 한/영 전환
#   - 고정 문구: L("한국어", "English")로 두 언어를 함께 넣고, 브라우저에서 바로 바꾼다(입력값 유지).
#   - 계산 결과 문구·그래프·표: 서버가 input$lang에 따라 다시 만든다.
#   - 영어 자료는 R/i18n.R
# =====================================================================
library(shiny)
library(bslib)
library(bsicons)
library(ggplot2)

source("R/data.R",  local = TRUE, encoding = "UTF-8")
source("R/i18n.R",  local = TRUE, encoding = "UTF-8")
source("R/model.R", local = TRUE, encoding = "UTF-8")

# ---- 색 (www/style.css의 :root 변수와 같은 값) ------------------------------
COL <- list(brand = "#1C4536", brand800 = "#24584A", brand100 = "#E2F0E8",
            ink = "#1C2724", sub = "#3E4945", muted = "#5C6763", line = "#E1E6E3", line_strong = "#C9D1CD",
            period_sr = "#A3AFAA", period_lr = "#4E5A55")
CONCEPT <- list(
  farm = list(line = "#4A9A75", light = "#A9D6BF", ink = "#1E6B4B"),
  proc = list(line = "#D47660", light = "#F0B9AB", ink = "#A8452F"),
  gov  = list(line = "#7891AC", light = "#BFCDDB", ink = "#46607A"),
  dwl  = list(line = "#C2952F", light = "#EBD08F", ink = "#7A5700")
)
# 다크 모드 그래프 색: 같은 이름에 어두운 바탕용 값 (www/style.css의 [data-theme="dark"] 토큰과 맞춘다)
CONCEPT_DARK <- list(
  farm = list(line = "#5FB98E", light = "#2C5643", ink = "#8AD4AF"),
  proc = list(line = "#E08A74", light = "#6A3A2F", ink = "#F2A893"),
  gov  = list(line = "#8FA7C2", light = "#37475A", ink = "#B3C6DA"),
  dwl  = list(line = "#D6A93F", light = "#5F4C22", ink = "#E8C772")
)
plot_col <- function(dk = FALSE) {
  if (!dk) return(modifyList(COL, list(bg = "#FFFFFF", grid = "#EDF0EE")))
  modifyList(COL, list(bg = "#161D1A", grid = "#26302C", ink = "#E6ECE9", sub = "#C1CBC6", muted = "#97A39E",
                       line = "#27312D", line_strong = "#3A4641", brand = "#8AD4AF", brand800 = "#7CCBA6",
                       brand100 = "#1D3329", period_sr = "#6F7C77", period_lr = "#C9D3CE"))
}
plot_concept <- function(dk = FALSE) if (dk) CONCEPT_DARK else CONCEPT

# ---- 브랜드: Raw milk simulator ----------------------------------------------------------
# 둥근 사각 그라데이션 타일(CSS .brand-tile) 위에 흰 선 그림을 얹는다. 시안 3개 중 A를 쓴다.
#   A 우유통 + 오르는 가격선 (원유 가격 시뮬레이터)
#   B 우유 방울 + 조절 막대 (입력을 바꾸는 시뮬레이터)
#   C 우유 방울 + 수요·공급 교차선 (수급 모형)
BRAND_GLYPHS <- list(
  A = '<path d="M8 3.5h8"/><path d="M9 3.5V6c0 .6-.3 1.1-.8 1.5C6.9 8.6 6 10 6 11.6V19a2 2 0 0 0 2 2h8a2 2 0 0 0 2-2v-7.4c0-1.6-.9-3-2.2-4.1-.5-.4-.8-.9-.8-1.5V3.5"/><path d="M8.8 17.4l2.3-2.5 1.9 1.6 2.6-3.1"/><path d="M14.1 13.4h1.6V15"/>',
  B = '<path d="M12 3.2c3.2 4 5.8 7.2 5.8 10.6a5.8 5.8 0 0 1-11.6 0C6.2 10.4 8.8 7.2 12 3.2z"/><path d="M8.9 15.4h6.2"/><circle cx="13.4" cy="15.4" r="1.5" fill="#FFFFFF"/>',
  C = '<path d="M12 3.2c3.2 4 5.8 7.2 5.8 10.6a5.8 5.8 0 0 1-11.6 0C6.2 10.4 8.8 7.2 12 3.2z"/><path d="M9.2 11.8l5.6 4.6"/><path d="M9.2 16.4l5.6-4.6"/>'
)
BRAND_GLYPH <- "A"
brand_tile <- function(cls = "") span(class = trimws(paste("brand-tile", cls)), `aria-hidden` = "true",
  HTML(paste0('<svg viewBox="0 0 24 24" fill="none" stroke="#FFFFFF" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">',
              BRAND_GLYPHS[[BRAND_GLYPH]], '</svg>')))
BRAND_NAME <- "Raw milk simulator"

# ---- 그래프 글꼴 ----------------------------------------------------------------
PLOT_FONT <- "SimSans"
if (R.version$os == "emscripten") {
  font_dir <- "/home/web_user/fonts"
  dir.create(font_dir, recursive = TRUE, showWarnings = FALSE)
  if (dir.exists("fonts")) {
    file.copy(list.files("fonts", pattern = "\\.ttf$", full.names = TRUE), font_dir, overwrite = TRUE)
  } else {
    for (f in c("Pretendard-Regular.ttf", "Pretendard-SemiBold.ttf")) try(download.file(
      paste0("https://cdn.jsdelivr.net/npm/pretendard@1.3.9/dist/public/static/alternative/", f),
      file.path(font_dir, f), mode = "wb", quiet = TRUE), silent = TRUE)
    PLOT_FONT <- "Pretendard"
  }
} else if (!any(grepl("SimSans", tryCatch(system("fc-list", intern = TRUE, ignore.stderr = TRUE),
                                          error = function(e) "")))) {
  PLOT_FONT <- if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
}

theme_app <- bs_theme(
  version = 5, primary = COL$brand800, success = "#2E7D5B", danger = CONCEPT$proc$ink,
  bg = "#FFFFFF", fg = COL$ink,
  base_font = font_collection("Pretendard Variable", "Pretendard", "Malgun Gothic", "Apple SD Gothic Neo", "sans-serif"),
  "border-radius" = "0.75rem", "font-size-base" = "0.875rem"
)

# ---- 두 언어 문구 ------------------------------------------------------------------
# 화면에는 한국어를 먼저 넣고, 브라우저가 data-ko / data-en으로 바꾼다.
L <- function(ko, en, html = FALSE)
  span(class = "i18n", `data-ko` = ko, `data-en` = en, `data-html` = if (html) "1", if (html) HTML(ko) else ko)

# 정보 아이콘 툴팁: 툴팁 내용은 브라우저에서 직접 바꿀 수 없으므로 서버가 언어에 맞게 갱신한다
TIPS <- new.env()
tip_icon <- function(ko, en) {
  id <- paste0("tip_", length(ls(TIPS)) + 1)
  assign(id, c(ko = ko, en = en), envir = TIPS)
  tooltip(span(class = "tip-icon", tabindex = "0", bs_icon("info-circle", a11y = "sem", title = "i")), ko, id = id)
}
info_tip <- function(id) tooltip(span(class = "tip-icon", tabindex = "0", bs_icon("info-circle", a11y = "sem", title = "i")),
                                 "", id = id, placement = "bottom")
lab_tip <- function(ko, en, tko, ten) div(class = "lab", L(ko, en), tip_icon(tko, ten))

# ---- 선 아이콘 -----------------------------------------------------------------------
ICON <- list(
  cow = '<path d="M8 6.6 6.3 3.9M16 6.6l1.7-2.7"/><path d="M7.3 8.3C5.4 8.7 3.4 8.2 2.5 6.9c1.5-.6 3.3-.7 4.9-.2"/><path d="M16.7 8.3c1.9.4 3.9-.1 4.8-1.4-1.5-.6-3.3-.7-4.9-.2"/><path d="M7.6 13.4 7 8.6C7 6.9 9.2 5.6 12 5.6s5 1.3 5 3l-.6 4.8"/><rect x="6.5" y="13" width="11" height="7.5" rx="3.7"/><path d="M10 16.6v.1M14 16.6v.1M9.6 10.3v.1M14.4 10.3v.1"/>',
  milk = '<path d="M9 2.5h6"/><path d="M9.6 2.5v3.3c0 .5-.2 1-.6 1.3C7.7 8.1 7 9.5 7 11.1v8.4a2 2 0 0 0 2 2h6a2 2 0 0 0 2-2v-8.4c0-1.6-.7-3-2-4-.4-.3-.6-.8-.6-1.3V2.5"/><path d="M7 13.5h10"/>',
  factory = '<path d="M3 20.5v-10l5 3v-3l5 3v-3l5 3V3.5h3v17z"/><path d="M2 20.5h20"/><path d="M7 17h1.5M11.5 17H13M16 17h1.5"/>',
  truck = '<path d="M2.5 6.5h11v10h-11z"/><path d="M13.5 9.5h4l3 3.5v3.5h-7"/><circle cx="6.5" cy="17.5" r="2"/><circle cx="17" cy="17.5" r="2"/>',
  cart = '<path d="M2.5 3.5h3l2.2 11h10.8l2-7.5H6.4"/><circle cx="9.5" cy="19" r="1.5"/><circle cx="17" cy="19" r="1.5"/>',
  house = '<path d="M3.5 11 12 4l8.5 7"/><path d="M5.5 9.5v11h13v-11"/><path d="M10 20.5v-5h4v5"/>',
  sack = '<path d="M9 3.5h6l-1.6 3.2C16.6 8.3 19 11.8 19 15.5c0 2.8-1.7 5-4.5 5h-5C6.7 20.5 5 18.3 5 15.5c0-3.7 2.4-7.2 5.6-8.8z"/><path d="M10.4 6.7h3.2M9.5 15.5h5"/>',
  scale = '<path d="M12 3.5v17M8 20.5h8M4.5 7h15"/><path d="M4.5 7 2 13a2.5 2.5 0 0 0 5 0zM19.5 7 17 13a2.5 2.5 0 0 0 5 0z"/>',
  cycle = '<path d="M20 11a8 8 0 0 0-14.3-4.9L4 8"/><path d="M4 3.5V8h4.5"/><path d="M4 13a8 8 0 0 0 14.3 4.9L20 16"/><path d="M20 20.5V16h-4.5"/>'
)
li <- function(name, size = 24, cls = "")
  HTML(sprintf('<svg class="li %s" width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>',
               cls, size, size, ICON[[name]]))

asset_src <- function(f) paste0(f, "?v=", substr(unname(tools::md5sum(file.path("www", f))), 1, 8))
ART_FILES <- sub("^il-(.*)\\.png$", "\\1", list.files("www", pattern = "^il-.*\\.png$"))
ART_SRC <- setNames(vapply(paste0("il-", ART_FILES, ".png"), asset_src, ""), ART_FILES)
art <- function(name, w, h = w, fallback = name, cls = "") {
  if (name %in% ART_FILES) tags$img(src = ART_SRC[[name]], class = trimws(paste("art", cls)),
                                     width = w, height = h, alt = "")
  else li(fallback, min(w, h), cls)
}
HERO_FILE <- c("hero.png", "hero.webp")[file.exists(file.path("www", c("hero.png", "hero.webp")))][1]
HERO_ART <- if (!is.na(HERO_FILE)) tags$img(src = asset_src(HERO_FILE), class = "hero-art", alt = "") else NULL

# ---- 숫자 표시 -----------------------------------------------------------------------
num <- function(x, d = 0) {
  x <- round(x, d); x[!is.na(x) & x == 0] <- 0
  sub("^-", "−", formatC(x, big.mark = ",", format = "f", digits = d))
}
sgn <- function(x, d = 0) paste0(ifelse(round(x, d) > 0, "+", ""), num(x, d))
# 언어별 단위: 억 원 ↔ ₩ bn (1억 원 = ₩0.1 bn), 천 톤 ↔ kt, 원/L ↔ KRW/L
money <- function(x, lg) if (lg == "en") {
  v <- x / 10; paste0(ifelse(round(v, 1) > 0, "+", ifelse(round(v, 1) < 0, "−", "")), "₩", num(abs(v), 1), " bn")
} else paste0(sgn(x), "억 원")
kt    <- function(x, lg) if (lg == "en") paste0(num(x), " kt") else paste0(num(x), "천 톤")
wonL  <- function(x, lg, d = 0) if (lg == "en") paste0(num(x, d), " KRW/L") else paste0(num(x, d), "원/L")
won   <- function(x, lg) if (lg == "en") paste0("₩", num(x)) else paste0(num(x), "원")
pct   <- function(x, d = 1) paste0(num(x, d), "%")
tr2   <- function(lg, ko, en) if (lg == "en") en else ko

status_chip <- function(s, lg = "ko") {
  cls <- switch(s, "확인 완료" = "ok", "확인 필요" = "check", "가상" = "virtual", "임시 값" = "temp", "가정" = "assumed", "-" = "none", "temp")
  as.character(tags$span(class = paste("st", cls), tags$i(`aria-hidden` = "true"),
                         if (lg == "en") STATUS_EN[[s]] else s))
}
# 표: 열 수가 바뀌어도(상태 열 숨김) 정렬이 맞도록 직접 만든다. align은 열마다 l/r/c
tbl_ui <- function(df, align, html_cols = character()) {
  html_cols <- c(html_cols, "Status", "상태")
  al <- rep_len(strsplit(align, "")[[1]], ncol(df))
  cls <- c(l = "text-start", r = "text-end", c = "text-center")[al]
  div(class = "tbl-wrap", tags$table(class = "table table-hover",
    tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(scope = "col", class = cls[j], names(df)[j])))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(seq_along(df), function(j)
      tags$td(class = cls[j], if (names(df)[j] %in% html_cols) HTML(as.character(df[i, j])) else as.character(df[i, j]))))))))
}
# 상태 열: 모든 행이 '확인 완료'가 되면 열 자체를 없앤다
add_status <- function(df, st, lg) {
  if (all(st == "확인 완료")) return(df)
  df[[if (lg == "en") "Status" else "상태"]] <- vapply(st, status_chip, "", lg = lg)
  df
}
status_legend <- function() div(class = "st-legend",
  span(class = "st ok", tags$i(), L("확인 완료", "Verified")),
  span(class = "st check", tags$i(), L("확인 필요", "To verify")),
  span(class = "st temp", tags$i(), L("임시 값", "Placeholder")),
  span(class = "st assumed", tags$i(), L("가정", "Assumption")),
  L("임시 값은 출처 확인 전 자리표시 값, 가정은 문헌 값이 없어 팀이 정한 값입니다",
    "Placeholders await a source; assumptions are team choices where no estimate exists"))

source_line <- function(...) div(class = "src-line", bs_icon("database"), span(...))

# 한 줄에 늘어놓는 짧은 항목: 값. x = c(항목, 값) 또는 c(항목, 값, 영어 항목, 영어 값)
kv_inline <- function(kv, lg = NULL) div(class = "kv-inline", lapply(kv, function(x)
  span(class = "kvi",
       span(class = "kvi-k", if (length(x) == 4 && is.null(lg)) L(x[1], x[3]) else if (length(x) == 4 && lg == "en") x[3] else x[1]),
       span(class = "kvi-v", if (length(x) == 4 && is.null(lg)) L(x[2], x[4]) else if (length(x) == 4 && lg == "en") x[4] else x[2]))))

xcard <- function(title, ..., aside = NULL, full_screen = FALSE, id = NULL)
  card(full_screen = full_screen, id = id,
       card_header(span(class = "ch-title", title), if (!is.null(aside)) span(class = "ch-aside", aside)),
       ...)

hero <- function(tag, title, sub = NULL, cond = NULL, art = NULL)
  div(class = "hero",
      div(class = "hero-text",
          span(class = "hero-tag", tag),
          if (!is.null(cond)) div(class = "hero-cond", cond),
          h1(class = "hero-title", title),
          if (!is.null(sub)) div(class = "hero-sub", sub)),
      art)

# 바닥글: 맨 아래로 내리면 모든 페이지 목록이 탭별 열로 모여 나온다 (레퍼런스: Desmos, Machinations, Mobile Viewer)
# SUBPAGES가 뒤에서 정의되므로 호출 시점(tab_page)에 목록을 읽는다.
page_foot <- function() tags$footer(class = "site-foot",
  div(class = "sf-top",
      div(class = "sf-brand",
          div(class = "sf-logo", brand_tile("sm"), span(class = "sf-name", BRAND_NAME)),
          p(class = "sf-desc", L("원유가격 연동제가 낙농가, 유업체, 가계에 미치는 영향을 계산하는 정책 시뮬레이터입니다. 가격과 탄력성을 바꿔 결과를 확인해 보세요.",
                                 "A policy simulator for how Korea's raw milk price-linking scheme affects farms, processors and households. Change the price and elasticities to see the results."))),
      tags$nav(class = "sf-cols", `aria-label` = "사이트 목록 / Site map", lapply(names(SUBPAGES), function(tab)
        div(class = "sf-col",
            div(class = "sf-head", L(TAB_NAMES[[tab]][1], TAB_NAMES[[tab]][2])),
            lapply(SUBPAGES[[tab]], function(s)
              tags$a(href = "#", class = "sf-link js-go", `data-tab` = tab, `data-subtab` = paste0("sub_", tab, ":", s[1]),
                     L(s[2], s[3]))))))),
  div(class = "sf-bottom",
      span(class = "sf-team", L("식품가격분석론 (LESE412) · Group 4 · 정진욱, 최재령, 이수현, 배현민",
                                "Food Price Analysis (LESE412) · Group 4 · JINUK JUNG, JAERYEONG CHOI, SUHYEON LEE, HYEONMIN BAE")),
      span(class = "sf-data", L("자료: 낙농진흥회 낙농통계광장 원유생산통계, 원유수취가격 (2013-2025년, 2026년 11월 19일 조회) · 기준연도 2013년",
                                "Data: Korea Dairy Committee raw milk production and farm-gate prices (2013-2025, retrieved 19 Nov 2026) · Base year 2013"))))

# ---- 슬라이더 눈금자 ------------------------------------------------------------------
# 슬라이더 아래에 자 눈금을 그린다. major = 숫자를 쓰는 눈금, minor = 짧은 눈금만.
# 슬라이더의 값 위치는 손잡이 반지름(12px)만큼 양끝을 비운 구간에 놓이므로 같은 식으로 맞춘다.
slider_scale <- function(min, max, major, minor = NULL, d = 0) {
  tick <- function(v, cls, lab = NULL)
    span(class = paste("tick", cls), style = sprintf("left: calc(12px + (100%% - 24px) * %.5f)", (v - min) / (max - min)),
         if (!is.null(lab)) span(class = "tick-lab", lab))
  minor <- setdiff(round(minor, 6), round(major, 6))
  div(class = "slider-scale", `aria-hidden` = "true",
      lapply(minor, tick, cls = "minor"),
      lapply(major, function(v) tick(v, "major", num(v, d))))
}

# ---- 파라미터 입력: 숫자 칸 + 슬라이더 + 눈금자 -------------------------------------------
# 숫자 칸은 Shiny 입력이 아니라 슬라이더의 보조 칸이다(id 없음 → 별도 입력값이 생기지 않음).
# 숫자를 입력하면 슬라이더가 움직이고, 슬라이더를 움직이면 숫자가 바뀐다 (www/app.js).
param <- function(id, ko, en, min, max, value, step, major, minor = NULL, d = 1, note = NULL)
  div(class = "param",
      tags$label(class = "param-head",
                 span(class = "param-lab", L(ko, en)),
                 tags$input(type = "number", class = "param-num form-control", `data-for` = id,
                            min = min, max = max, step = step, value = value, inputmode = "decimal")),
      div(class = "param-slider", sliderInput(id, NULL, min = min, max = max, value = value, step = step, ticks = FALSE)),
      slider_scale(min, max, major, minor, d),
      if (!is.null(note)) div(class = "param-note", note))

# ---- 사이드바: 시뮬레이션 설정 --------------------------------------------------
CONTROLS_UI <- tagList(
  div(class = "side-head",
      h2(L("시뮬레이션 설정", "Simulation settings")),
      p(L("값을 바꾸면 결과가 바로 다시 계산됩니다. 숫자 칸에 직접 입력해도 됩니다.",
          "Results update as soon as you change a value. You can also type numbers directly."))),
  div(class = "side-field",
      lab_tip("시나리오", "Scenario",
              "2013년 실제 도입 수준, 도입 전 수준, 가상 인상 시나리오 중에서 고르면 가격과 기간이 함께 바뀝니다. 직접 바꾸면 '직접 설정'이 됩니다.",
              "Pick the actual 2013 level, the pre-scheme level or a hypothetical increase; price and horizon change together. Editing them yourself switches to 'Custom'."),
      selectInput("scenario", NULL, choices = setNames(SCENARIOS$id, SCENARIOS$name), selected = "base"),
      uiOutput("scenario_meta")),
  div(class = "side-section",
      lab_tip("원유가격 (연동제 가격 Ps)", "Raw milk price (linked price Ps)",
              "연동제로 정해지는 원유 1L 가격입니다. 도입 전 균형가격 P*(980.29원/L)보다 높으면 가격하한으로 작동합니다.",
              "The price of 1 L of raw milk set by the scheme. Above the pre-scheme equilibrium P* (980.29 KRW/L) it acts as a price floor."),
      uiOutput("price_big"),
      div(class = "price-slider",
          sliderInput("policy_price", NULL, min = 980, max = 1300, value = BASE$policy_default, step = 1, ticks = FALSE),
          slider_scale(980, 1300, major = c(1000, 1100, 1200, 1300), minor = seq(1000, 1300, 50))),
      div(class = "slider-note", kv_inline(list(c("980원", "도입 전 P*", "980", "Pre-scheme P*"),
                                                c("1,083원", "2013년 도입 후", "1,083", "After 2013 introduction"))))),
  div(class = "side-section",
      lab_tip("탄력성", "Elasticities",
              "단기는 생산 조정이 제한된 경우입니다. 장기 시나리오는 문헌의 중기 공급 추정치를 대용합니다. 버튼은 기본값을 불러오고, 숫자 칸이나 슬라이더로 직접 바꿀 수 있습니다.",
              "Short-run adjustment is limited. The long-run scenario uses a published medium-run supply estimate as a proxy. The buttons load default values; edit them with the number boxes or sliders."),
      div(class = "seg", radioButtons("run", NULL, inline = TRUE,
                                      choiceNames = list(L("단기 기본값", "Short-run default"), L("장기 기본값", "Long-run default")),
                                      choiceValues = c("SR", "LR"))),
      uiOutput("preset_state"),
      param("eps_s", "원유 공급탄력성 ε (낙농가)", "Raw milk supply elasticity ε (farms)",
            0.05, 2, ELAST_PRESET$SR$eps_s, 0.0001,
            major = c(0.05, 0.5, 1, 1.5, 2), minor = seq(0.25, 1.75, 0.25), d = 2),
      param("eta_r", "흰 우유 소매 수요탄력성 η", "Retail white milk demand elasticity η",
            -1.5, -0.05, ELAST_PRESET$SR$eta_r, 0.01,
            major = c(-1.5, -1, -0.5, -0.05), minor = seq(-1.25, -0.25, 0.25), d = 2),
      div(class = "derived", uiOutput("eta_farm_txt"))),
  accordion(
    open = FALSE, class = "side-acc",
    accordion_panel(
      L("고급: 파생수요 계수 (Sa, σ)", "Advanced: derived demand (Sa, σ)"), value = "adv_derived",
      p(class = "help", L("원유 수요탄력성 ηa = Sa·η − Sb·σ (Muth). Sb = 1 − Sa",
                          "Raw milk demand elasticity ηa = Sa·η − Sb·σ (Muth). Sb = 1 − Sa")),
      param("Sa", "소매가 중 원유 몫 Sa", "Raw milk share of retail price Sa", 0.2, 0.8, ELAST_DEFAULT$Sa, 0.001,
            major = seq(0.2, 0.8, 0.1), minor = seq(0.25, 0.75, 0.1)),
      param("sigma", "원유와 기타 투입재의 대체탄력성 σ", "Substitution, raw milk vs. other inputs σ", 0, 1, ELAST_DEFAULT$sigma, 0.05,
            major = seq(0, 1, 0.2), minor = seq(0.1, 0.9, 0.2))
    ),
    accordion_panel(
      L("고급: 잉여 원유 처리", "Advanced: surplus milk handling"), value = "adv_surplus",
      p(class = "help", L("남는 원유를 누가 사서 얼마에 처분하는지 정합니다. 부담 주체는 분배만 바꾸고 사회 전체 변화는 같습니다.",
                          "Who buys the surplus milk and what it is sold for. The payer changes only the distribution; total welfare is the same.")),
      div(class = "seg", radioButtons("payer", NULL, inline = TRUE,
                                      choiceNames = list(L("정부 매입", "Government"), L("유업체 매입", "Processors")),
                                      choiceValues = c("gov", "proc"), selected = SURPLUS_DEFAULT$payer)),
      param("Pv", "잉여 원유 처분가치 Pv (원/L)", "Salvage value of surplus Pv (KRW/L)", 0, 900, SURPLUS_DEFAULT$Pv, 10,
            major = seq(0, 900, 300), minor = seq(100, 800, 100), d = 0, note = L("0 = 회수 가치 없음 (강의 모형)", "0 = no salvage (lecture model)"))
    )
  ),
  div(class = "side-actions",
      actionButton("bookmark", L("설정 링크 복사", "Copy settings link"), icon = icon("link"), class = "btn-primary btn-main w-100"),
      actionLink("reset", tagList(bs_icon("arrow-counterclockwise"), L("설정 초기화", "Reset settings")), class = "reset-link"))
)

kpi <- function(icon, out, tip, cap_ko, cap_en, cls)
  div(class = paste("kpi-card", cls),
      div(class = "kpi-head", span(class = "kpi-icon", art(icon, 40)),
          div(class = "kpi-title", uiOutput(paste0(out, "_title"), inline = TRUE), info_tip(tip))),
      div(class = "kpi-value", textOutput(out, inline = TRUE)),
      div(class = "kpi-cap", L(cap_ko, cap_en)))

METRIC_IDS <- c("dW", "dPS", "dCS", "G", "stock")
METRIC_NAMES <- list(
  ko = c("사회 전체 ΔW (억 원)", "낙농가 ΔPS (억 원)", "유업체 ΔCS (억 원)", "잉여 원유 처리 −G (억 원)", "남는 원유 Qs − Qd (천 톤)"),
  en = c("Total welfare ΔW (₩ bn)", "Farms ΔPS (₩ bn)", "Processors ΔCS (₩ bn)", "Surplus handling −G (₩ bn)", "Surplus milk Qs − Qd (kt)"))
METRIC_CONCEPT <- c(dW = "dwl", dPS = "farm", dCS = "proc", G = "gov", stock = "gov")
metric_val <- function(r, m) switch(m, dW = r$dW, dPS = r$dPS, dCS = r$dCS, G = -r$G, stock = r$stock)

# ---- 글 형식 부품 -----------------------------------------------------------------
# 항목: 값 (정의, 사실, 수치). x = c(항목, 값, 영어 항목, 영어 값)
kv_list <- function(kv) tags$dl(class = "kv", lapply(kv, function(x)
  tagList(tags$dt(L(x[1], x[3])), tags$dd(L(x[2], x[4], html = TRUE)))))
# 문장 (이유, 목적, 한계, 해석). x = c(한국어, 영어)
point_list <- function(points) tags$ul(class = "note-list", lapply(points, function(x) tags$li(L(x[1], x[2], html = TRUE))))
# 길거나 부가적인 설명: 본문에서 접어 두고 누르면 펼친다
more <- function(..., ko = "자세히 보기", en = "More details")
  tags$details(class = "more", tags$summary(L(ko, en)), div(class = "more-body", ...))

# 가정: 주제별로 접어 두고, 누르면 펼친다
assume_accordion <- function(id, open = FALSE)
  accordion(id = id, open = open, multiple = TRUE, class = "assume-acc",
            !!!lapply(seq_along(ASSUMPTION_GROUPS), function(i) {
              g <- ASSUMPTION_GROUPS[[i]]
              accordion_panel(L(g$title[1], g$title[2]), value = paste0(id, "_", i),
                              kv_list(g$kv), if (!is.null(g$points)) point_list(g$points))
            }))

# ---- 페이지 머리: 제목 + (시뮬레이션 페이지면) 현재 입력 조건 ------------------------------
page_head <- function(ko, en, sub_ko = NULL, sub_en = NULL, cond = NULL)
  div(class = "page-head",
      if (!is.null(cond)) div(class = "hero-cond", uiOutput(cond, inline = TRUE)),
      h1(class = "page-title", L(ko, en)),
      if (!is.null(sub_ko)) p(class = "page-sub", L(sub_ko, sub_en)))

# ---- 서브 페이지 구성 ----------------------------------------------------------------
# 상단 탭마다 왼쪽 메뉴(서브 항목)를 두고, 누른 항목의 내용만 가운데에 보여 준다.
# c(값, 한국어, 영어). 상단 넓은 메뉴와 왼쪽 메뉴가 같은 목록을 쓴다.
SUBPAGES <- list(
  sim     = list(c("result", "핵심 결과", "Key results"), c("sd", "수요와 공급", "Supply and demand"),
                 c("whatif", "가격과 탄력성 변화", "Price and elasticity"), c("elast", "탄력성과 가정", "Elasticities and assumptions")),
  welfare = list(c("stake", "이해관계자별 후생", "Welfare by stakeholder"), c("srlr", "단기와 장기", "Short and long run"),
                 c("reality", "실제 시장 대조", "Market reality check"), c("sens", "민감도", "Sensitivity"), c("hh", "가계 파급", "Household impact")),
  market  = list(c("policy", "정책 개요", "Policy overview"), c("structure", "시장 구조", "Market structure"),
                 c("price", "가격 추이", "Price trend"), c("baseline", "2013년 기준선", "2013 baseline")),
  method  = list(c("about", "분석 개요", "Overview"), c("eq", "수식", "Formulas"), c("assume", "가정", "Assumptions"),
                 c("valid", "모형 검증", "Validation"), c("data", "자료 출처", "Data sources"))
)
TAB_NAMES <- list(sim = c("시뮬레이터", "Simulator"), welfare = c("후생 결과", "Welfare"),
                  market = c("정책과 시장", "Policy & market"), method = c("방법론", "Methodology"))

lnb <- function(tab)
  tags$nav(class = "lnb", `aria-label` = TAB_NAMES[[tab]][1],
           div(class = "lnb-title", L(TAB_NAMES[[tab]][1], TAB_NAMES[[tab]][2])),
           lapply(seq_along(SUBPAGES[[tab]]), function(k) {
             s <- SUBPAGES[[tab]][[k]]
             tags$a(href = "#", class = paste("lnb-item", if (k == 1) "active"), `data-sub` = paste0("sub_", tab, ":", s[1]),
                    `data-tab` = tab, L(s[2], s[3]))
           }))

# 탭 하나 = 왼쪽 메뉴 + 서브 페이지들(한 번에 하나만 보임)
tab_page <- function(tab, ...) {
  pages <- list(...)
  div(class = "tab-shell",
      lnb(tab),
      div(class = "tab-main",
          # 서브 항목을 위에서 아래로 이어 붙인다: 스크롤하면 다음 항목이 자연스럽게 이어지고,
          # 왼쪽 목록은 누르면 그 구간으로 이동하고 스크롤 위치에 따라 현재 항목을 표시한다 (www/app.js)
          lapply(names(pages), function(v)
            tags$section(id = paste0("sec-", tab, "-", v), class = "subpage subpage-section",
                         `data-sub` = paste0("sub_", tab, ":", v), pages[[v]])),
          page_foot()))
}

# ---- 탭: 시뮬레이터 -------------------------------------------------------
sim_ui <- tab_page("sim",
  result = tagList(
    hero(L("시뮬레이터", "Simulator"), uiOutput("hero_title", inline = TRUE), uiOutput("hero_sub", inline = TRUE),
         cond = uiOutput("cond_result", inline = TRUE)),
    layout_column_wrap(
      width = "190px", fill = FALSE, class = "kpi-row",
      kpi("cow", "vb_ps", "tt_ps", "생산자잉여 변화 ΔPS", "Producer surplus change ΔPS", "farm"),
      kpi("factory", "vb_cs", "tt_cs", "구매자잉여 변화 ΔCS", "Buyer surplus change ΔCS", "proc"),
      kpi("sack", "vb_g", "tt_g", "처리 비용 G를 뺀 값 (−G)", "Minus the handling cost (−G)", "gov"),
      kpi("scale", "vb_dw", "tt_dw", "순후생 변화 ΔW = −사중손실", "Net welfare change ΔW = −deadweight loss", "dwl")),
    div(class = "callout",
        div(class = "callout-head", bs_icon("lightbulb"), L("해석", "Interpretation")),
        div(class = "prose", uiOutput("story"))),
    xcard(L("원유 시장 결과", "Raw milk market outcome"), aside = L("기준 = 2013년 도입 전", "Base = 2013 pre-scheme"),
          div(class = "tbl-wrap", tableOutput("market_tbl")),
          more(p(L("괄호는 기준 대비 변화율입니다. 유업체 실질 구매가격은 유업체가 남는 원유까지 사는 경우 그 순비용을 구매량으로 나눠 원유가격에 더한 값이고, 정부가 사면 낙농가 수취가격과 같습니다. 흰 우유 소매가격은 인상 전 서울우유 1L 대형마트 가격 2,300원에 원유가 변화율의 Sa만큼 전가된다고 보고 계산한 근사값입니다.",
                   "Brackets show % change from base. The processors' effective purchase price adds the net cost of buying surplus milk, spread over their purchases, to the raw milk price; when the government buys it equals the farm price. The white milk retail price applies Sa times the raw milk price change to the pre-change Seoul Milk 1 L large-mart price of 2,300 KRW (an approximation)."))))),
  sd = tagList(
    page_head("수요와 공급", "Supply and demand", cond = "cond_sd"),
    xcard(L("수요와 공급, 후생 면적", "Supply, demand and welfare areas"), aside = L("단위: 원/L, 천 톤", "Units: KRW/L, kt"), full_screen = TRUE,
          div(class = "card-lead", uiOutput("sd_title", inline = TRUE)),
          plotOutput("sd_plot", height = 460),
          more(kv_list(list(
                 c("A", "유업체 → 낙농가 이전 (ΔCS = −A). 직사각형과 노란 빗금을 친 오른쪽 삼각형 b를 합친 사다리꼴입니다", "A", "Transfer from processors to farms (ΔCS = −A). The trapezoid made of the rectangle and the hatched right-hand triangle b"),
                 c("b (A와 D가 겹치는 삼각형)", "빨간 바탕(A)에 노란 빗금(D). 유업체가 잃는 몫이면서 사중손실. ΔCS, ΔPS, G에 각각 들어가 ΔW에는 −b로 한 번만 남습니다", "b (overlap of A and D)", "Red base (A) with yellow hatching (D). Lost by processors and also deadweight loss. It enters ΔCS, ΔPS and G, so it counts once (−b) in ΔW"),
                 c("공급탄력성과 ΔCS", "유업체 손실은 가격과 수요곡선(Qd)만으로 정해져 ε를 바꿔도 변하지 않습니다. ε는 생산량, 남는 원유, G, 사중손실을 바꿉니다", "Supply elasticity and ΔCS", "Processors' loss depends only on the price and the demand curve (Qd), so it does not change with ε; ε changes output, surplus, G and deadweight loss"),
                 c("B", "잉여 매입비 중 낙농가에게 가는 몫 (ΔPS = A + B)", "B", "Part of the surplus purchase cost that goes to farms (ΔPS = A + B)"),
                 c("D", "사중손실, 누구에게도 가지 않는 몫 (G = B + D)", "D", "Deadweight loss, gained by no one (G = B + D)"),
                 c("기준선", "2013년 낙농진흥회 자료 (P* 980.29원/L, Q* 2,093천 톤)", "Baseline", "Korea Dairy Committee 2013 (P* 980.29 KRW/L, Q* 2,093 kt)"))),
               ko = "면적 읽는 법", en = "How to read the areas"))),
  whatif = tagList(
    page_head("가격과 탄력성 변화", "Price and elasticity", "가격이나 탄력성이 바뀌면 결과가 어떻게 달라지는지 봅니다.",
              "See how results change when the price or the elasticity changes.", cond = "cond_whatif"),
    xcard(L("가격과 탄력성이 바뀌면", "If price or elasticity changes"), full_screen = TRUE,
          div(class = "whatif-pick",
              selectInput("metric", NULL, choices = setNames(METRIC_IDS, METRIC_NAMES$ko), selected = "dW", width = "320px")),
          plotOutput("whatif_plot", height = 380),
          more(p(L("점이 현재 설정입니다. 왼쪽 그래프는 탄력성을, 오른쪽 그래프는 가격을 현재 값에 고정했습니다. 두 그래프의 세로축은 같습니다. 구매자잉여 변화 ΔCS는 가격과 수요곡선만으로 정해지므로 공급탄력성 그래프에서는 수평선입니다.",
                   "The dot is the current setting. The left panel holds elasticities at their current values; the right panel holds the price. Both share the same vertical axis. Buyer surplus change ΔCS depends only on the price and the demand curve, so it is flat against supply elasticity."))))),
  elast = tagList(
    page_head("탄력성과 가정", "Elasticities and assumptions", cond = "cond_elast"),
    xcard(L("사용 중인 탄력성", "Elasticities in use"),
          uiOutput("elast_now_tbl"),
          status_legend()),
    div(class = "section-label", L("이 결과의 가정 (누르면 펼쳐집니다)", "Assumptions behind this result (click to expand)")),
    assume_accordion("acc_assume_sim"))
)

# ---- 탭: 후생 결과 ---------------------------------------------------------
welfare_ui <- tab_page("welfare",
  stake = tagList(
    hero(L("후생 결과", "Welfare"), uiOutput("welfare_title", inline = TRUE),
         L("낙농가 1원 이득을 만드는 데 다른 주체가 치르는 비용입니다.", "What others pay to give farms ₩1 of gain."),
         cond = uiOutput("cond_stake", inline = TRUE)),
    layout_columns(
      col_widths = c(7, 5),
      xcard(L("이해관계자별 후생 변화", "Welfare change by stakeholder"), aside = L("억 원", "₩ bn"), uiOutput("stake_rows")),
      xcard(L("주요 지표", "Key indicators"),
            uiOutput("metric_rows"),
            actionButton("to_method", L("산출 근거는 방법론에서 확인", "See the derivation in Methodology"), class = "btn-soft w-100")))),
  srlr = tagList(
    page_head("단기와 장기", "Short and long run", "단기와 장기 기본 탄력성에서 현재 가격의 후생 변화입니다.",
              "Welfare change at the current price under short- and long-run default elasticities.", cond = "cond_srlr"),
    xcard(L("단기와 장기 비교", "Short run vs. long run"), aside = L("억 원", "₩ bn"),
          plotOutput("srlr_plot", height = 280))),
  reality = tagList(
    page_head("실제 시장 대조", "Market reality check",
              "모형 결과를 2013-2014년 실제 시장과 나란히 놓습니다. 모형은 2013년 실제 연동제 가격(1,082.60원/L)과 단기, 장기 기본 탄력성으로 계산합니다.",
              "Model results next to the 2013-2014 market, at the actual 2013 linked price (1,082.60 KRW/L) and the short- and long-run default elasticities."),
    xcard(L("모형과 실제 관측", "Model and observations"), uiOutput("reality_tbl"), uiOutput("reality_read"), status_legend(),
          p(class = "help", L("재고 증가분과 모형의 연간 잉여량은 서로 다른 지표입니다. 소매가는 같은 제품·규격의 인상 전후 가격을 비교합니다. 실제 생산량 변화는 정책 효과의 인과 추정치가 아닙니다.",
                             "A change in stocks is not the same as the annual surplus flow. Retail changes compare the same product and size before and after. Observed output growth is not a causal estimate of the policy effect."))),
    layout_columns(
      col_widths = c(5, 7),
      xcard(L("원유 생산량 변화 (2013 → 2014)", "Raw milk output change (2013 → 2014)"), aside = "%",
            plotOutput("reality_plot", height = 230),
            source_line(L("낙농진흥회 원유생산통계 (2013-2014년), 확인 완료", "Korea Dairy Committee raw milk production (2013-2014), verified"))),
      xcard(L("모형과 실제가 다를 수 있는 이유", "Why the model and reality may differ"),
            point_list(REALITY_CAUSES)))),
  sens = tagList(
    page_head("민감도", "Sensitivity", "공급탄력성과 인상폭이 클수록 사회 전체 손실이 커집니다.",
              "Larger supply elasticity and price increases mean larger total losses.", cond = "cond_sens"),
    xcard(L("공급탄력성과 인상폭에 따른 사회 전체 후생 변화", "Total welfare change by supply elasticity and increase"), aside = L("ΔW, 억 원", "ΔW, ₩ bn"),
          uiOutput("sens_tbl"),
          more(kv_list(list(
            c("공급탄력성", "선택 기간의 기본값과 문헌 추정치 범위(신뢰구간 아님). 장기 대용치와 상한은 같은 값입니다.", "Supply elasticity", "Selected horizon default and range of published estimates (not a confidence interval). The long-run proxy equals the upper bound."),
            c("인상폭", "도입 전 P* 대비 +50, +100, +150원/L", "Increase", "+50, +100, +150 KRW/L over pre-scheme P*"),
            c("나머지 설정", "현재 수요탄력성과 잉여 원유 처리", "Other settings", "Current demand elasticity and surplus handling"),
            c("굵은 테두리", "현재 설정과 가장 가까운 칸", "Bold border", "Cell closest to the current setting"),
            c("색", "진할수록 손실이 큼", "Colour", "Darker means a larger loss")))))),
  hh = tagList(
    page_head("가계 파급", "Household impact", cond = "cond_hh"),
    xcard(L("가계 파급 효과", "Household impact"), aside = L("소비지출 대비 부담률", "Share of spending"),
          uiOutput("hh_rows")))
)

# ---- 탭: 정책과 시장 -------------------------------------------------------
policy_card <- function(x)
  div(class = "policy-card",
      div(class = "policy-head", span(class = "policy-icon", bs_icon(x$bs)), div(class = "policy-title", L(x$title[1], x$title[2]))),
      if (!is.null(x$kv)) kv_list(x$kv),
      if (!is.null(x$points)) point_list(x$points))
market_ui <- tab_page("market",
  policy = tagList(
    hero(L("정책과 시장", "Policy & market"),
         L("원유가격 연동제는<br>생산비가 오르면 수요와 관계없이 가격을 올립니다",
           "The price-linking scheme raises the raw milk price<br>when costs rise, regardless of demand", html = TRUE), art = HERO_ART),
    div(class = "policy-grid", lapply(POLICY_INFO, policy_card)),
    source_line(L(POLICY_SOURCE, POLICY_SOURCE_EN))),
  structure = tagList(
    page_head("시장 구조", "Market structure"),
    xcard(L("원유 시장 구조와 가치사슬", "Raw milk market structure and value chain"),
          div(class = "chain", lapply(seq_len(nrow(VALUE_CHAIN)), function(i)
            div(class = paste("chain-step", VALUE_CHAIN$scope[i]),
                div(class = "chain-icon", art(VALUE_CHAIN$art[i], 112, 84, fallback = VALUE_CHAIN$li[i])),
                div(class = "chain-name", L(VALUE_CHAIN$step[i], VALUE_CHAIN_EN$step[i])),
                div(class = "chain-note", L(VALUE_CHAIN$note[i], VALUE_CHAIN_EN$note[i]))))),
          div(class = "chain-bracket", L("분석 대상: 원유 거래 (낙농가 → 유가공업체)", "Analysed: raw milk trade (farms → processors)")),
          uiOutput("structure_tbl"),
          status_legend())),
  price = tagList(
    page_head("가격 추이", "Price trend"),
    layout_columns(
      col_widths = c(6, 6),
      xcard(L("2013년 8월, 한 달 만에 96원/L 올랐습니다", "In August 2013 the price rose 96 KRW/L in a month"), aside = L("원/L", "KRW/L"),
            plotOutput("m2013_plot", height = 300),
            source_line(L("낙농진흥회 원유수취가격 (전국, 2013년)", "Korea Dairy Committee farm-gate price (national, 2013)"))),
      xcard(L("가격은 올랐고 생산량은 줄었습니다", "Prices rose and output fell"), aside = L("2013년 = 100", "2013 = 100"),
            plotOutput("trend_plot", height = 300),
            source_line(L("낙농진흥회 원유수취가격 연평균, 원유생산량 (2013-2025년). 기본가격: 팀 조사표 (낙농진흥회, 언론 교차 확인)",
                          "Korea Dairy Committee annual farm-gate price and production (2013-2025). Base price: team table (KDC, cross-checked with press)")))),
    more(div(class = "tbl-wrap", tableOutput("trend_tbl")), ko = "실제 값 표 보기", en = "Show actual values")),
  baseline = tagList(
    page_head("2013년 기준선", "2013 baseline", "모형을 맞추는 기준점입니다. 결론에는 '확인 완료' 값만 씁니다.",
              "The calibration point of the model. Only 'Verified' values are used for conclusions."),
    xcard(L("2013년 기준선", "2013 baseline"),
          uiOutput("baseline_tbl"),
          status_legend()))
)

# ---- 탭: 방법론 ------------------------------------------------------------
eqn <- function(...) div(class = "eq-line", HTML(paste0(...)))
method_ui <- tab_page("method",
  about = tagList(
    hero(L("방법론", "Methodology"), L("분석 개요", "Overview")),
    layout_columns(
      col_widths = c(6, 6),
      xcard(L("과제와 팀", "Project and team"), kv_list(ABOUT_KV)),
      xcard(L("분석 질문과 기준연도", "Research question and base year"), point_list(ABOUT_POINTS))),
    div(class = "side-info",
        span(class = "si-icon", art("milk", 40)),
        div(div(class = "si-title", L("원유 = 가공 전 우유", "Raw milk = unprocessed milk")),
            p(L("이 앱의 '원유'는 가공(살균, 가공유, 치즈 등) 이전의 낙농가 출하 우유입니다.",
                "In this app 'raw milk' means milk shipped by dairy farms before processing (pasteurisation, flavoured milk, cheese, etc.)."))))),
  eq = tagList(
    page_head("수식", "Formulas"),
    xcard(L("모형 수식", "Model formulas"),
          div(class = "eq",
              h3(L("1. 선형 수요와 공급 (2013년 기준점에서 보정)", "1. Linear demand and supply (calibrated at the 2013 base point)")),
              eqn("Q<sup>d</sup> = a − bP,&nbsp;&nbsp; Q<sup>s</sup> = c + dP"),
              eqn("b = |η<sub>a</sub>| · Q* / P*,&nbsp;&nbsp; d = ε · Q* / P*"),
              h3(L("2. 원유 수요탄력성 (유업체의 파생수요, Muth)", "2. Raw milk demand elasticity (processors' derived demand, Muth)")),
              eqn("η<sub>a</sub> = S<sub>a</sub> · η − S<sub>b</sub> · σ,&nbsp;&nbsp; S<sub>b</sub> = 1 − S<sub>a</sub>"),
              h3(L("3. 연동제 가격 = 가격하한", "3. Linked price = price floor")),
              eqn("P<sub>s</sub> &gt; P* &nbsp;⇒&nbsp; ", as.character(L("잉여", "Surplus")),
                  " = Q<sup>s</sup>(P<sub>s</sub>) − Q<sup>d</sup>(P<sub>s</sub>)"),
              p(class = "help", L("곡선을 옮기는 이동(shifter)이 아니라 가격을 고정하는 쐐기(wedge)로 둔 근거는 '가정 › 가격하한과 비용'에 있습니다.",
                                  "Why a wedge (fixed price) rather than a shifter (moved curve) is explained under 'Assumptions › Price floor and costs'.")),
              h3(L("4. 후생 (수급 그래프의 면적 A, B, D)", "4. Welfare (areas A, B, D in the supply-demand chart)")),
              eqn("ΔCS = −A = −(P<sub>s</sub> − P*) · (Q* + Q<sup>d</sup>) / 2"),
              p(class = "help", L("ΔCS는 원유 구매자인 유업체의 잉여 변화입니다. 흰 우유를 사는 가계(최종 소비자)의 부담은 5번 가계 파급에서 따로 계산합니다.",
                                  "ΔCS is the surplus change of processors, the buyers of raw milk. The burden on households buying white milk (final consumers) is computed separately in section 5.")),
              eqn("ΔPS = A + B = (P<sub>s</sub> − P*) · (Q* + Q<sup>s</sup>) / 2"),
              eqn("G = (P<sub>s</sub> − P<sub>v</sub>) · (Q<sup>s</sup> − Q<sup>d</sup>) = B + D"),
              eqn("ΔW = ΔCS + ΔPS − G = −D"),
              eqn(as.character(L("이전효율", "Transfer efficiency")), " = ΔPS / (G − ΔCS)"),
              h3(L("5. 가계 파급 (원유가 → 소매가 전가)", "5. Household impact (raw milk → retail pass-through)")),
              eqn("%ΔP<sub>retail</sub> ≈ S<sub>a</sub> × %ΔP<sub>farm</sub>"),
              eqn(as.character(L("가계 부담률", "Household burden")), " ≈ ",
                  as.character(L("유제품·알 지출 비중", "dairy & egg budget share")), " × %ΔP<sub>retail</sub>")))),
  assume = tagList(
    page_head("가정", "Assumptions", "주제를 누르면 내용이 펼쳐집니다.", "Click a topic to expand it."),
    assume_accordion("acc_assume_method", open = "acc_assume_method_1")),
  valid = tagList(
    page_head("모형 검증", "Validation", "앱의 계산이 강의 공식과 일치하는지, 현재 설정에서도 맞는지 확인합니다.",
              "Checks that the app matches the lecture formulas and holds for the current setting."),
    layout_columns(
      col_widths = c(7, 5),
      xcard(L("강의 L11 공식 대조", "L11 lecture formulas"),
            p(class = "card-lead", L(VALIDATION_CASE$label, VALIDATION_LABEL_EN)),
            div(class = "tbl-wrap", tableOutput("valid_tbl")),
            more(p(L("L11 Supply Policy 6쪽: ΔCS = −(a+b), ΔPS = a+b+c, G = b+c+d+e, Net = −(b+d+e), 재판매 시 G = (Ps − v)(Qs − Qd)",
                     "L11 Supply Policy p.6: ΔCS = −(a+b), ΔPS = a+b+c, G = b+c+d+e, Net = −(b+d+e), with resale G = (Ps − v)(Qs − Qd)")),
                 ko = "강의 공식 보기", en = "Show lecture formulas")),
      xcard(L("현재 설정 검산", "Check of the current setting"), aside = L("억 원", "₩ 100M"),
            p(class = "card-lead", L("같은 ΔW를 면적 공식과 곡선 아래 적분으로 각각 계산합니다.",
                                     "The same ΔW computed with area formulas and by integration.")),
            div(class = "tbl-wrap", tableOutput("check_tbl"))))),
  data = tagList(
    page_head("자료 출처", "Data sources"),
    xcard(L("자료 목록과 출처", "Data registry and sources"),
          p(class = "card-lead", L("앱의 모든 값은 R/research.csv 한 곳에서 관리합니다. 출처를 다시 찾아 검증한 과정과 계산은 저장소 docs/출처-검증-기록.md에 있습니다.",
                                   "Every value in the app comes from R/research.csv. How sources were re-checked, with calculations, is in docs/출처-검증-기록.md in the repository.")),
          uiOutput("source_tbl"),
          source_line(L("낙농진흥회 낙농통계광장: dairy.or.kr › 낙농통계광장 › 국내통계",
                        "Korea Dairy Committee dairy statistics: dairy.or.kr › statistics › domestic"))),
    xcard(L("탄력성 표", "Elasticity table"),
          uiOutput("elast_tbl"),
          status_legend()))
)

# ---- 상단 넓은 메뉴: 탭마다 한 열, 서브 페이지 목록 (왼쪽 메뉴와 같은 목록) ----------------------
NAV_MEGA <- div(id = "nav-mega", class = "nav-mega", hidden = NA, role = "menu",
  div(class = "mega-cols", lapply(names(SUBPAGES), function(tab)
    div(class = "mega-col", `data-tab` = tab,
        lapply(seq_along(SUBPAGES[[tab]]), function(k) { s <- SUBPAGES[[tab]][[k]]
          tags$a(href = "#", class = "nav-drop-item", role = "menuitem", `data-tab` = tab,
                 `data-subtab` = paste0("sub_", tab, ":", s[1]), style = sprintf("--i: %d", k - 1), L(s[2], s[3])) })))))

# ---- 상단 오른쪽 도구: 검색, 언어, 다크 모드 -----------------------------------------------
# 레퍼런스: 언어는 Mobile Viewer(지구본 + 한국어 + 아래 화살표), 다크 모드는 Machinations(강조색 테두리의 둥근 사각 + 달)
# 언어 값은 북마크 복원을 위해 Shiny 입력(radioButtons "lang")에 그대로 두고, 보이는 단추는 펼침 메뉴로 바꾼다.
NAV_TOOLS <- div(id = "nav-tools", class = "nav-tools",
  tags$button(type = "button", id = "btn-search", class = "tool-btn", `aria-haspopup` = "dialog",
              `aria-label` = "검색", title = "검색 (/)", bs_icon("search", a11y = "deco")),
  div(class = "lang-menu",
      tags$button(type = "button", id = "btn-lang", class = "lang-btn", `aria-haspopup` = "menu", `aria-expanded` = "false",
                  `aria-label` = "언어 선택 / Language", bs_icon("globe2", a11y = "deco"), span(class = "lang-cur", "한국어"),
                  bs_icon("chevron-down", class = "lang-chev", a11y = "deco")),
      div(class = "lang-pop", role = "menu", hidden = NA,
          tags$button(type = "button", class = "lang-opt", role = "menuitemradio", `data-lang` = "ko", `aria-checked` = "true",
                      span("한국어"), bs_icon("check2", a11y = "deco")),
          tags$button(type = "button", class = "lang-opt", role = "menuitemradio", `data-lang` = "en", `aria-checked` = "false",
                      span("English"), bs_icon("check2", a11y = "deco"))),
      div(id = "lang-holder", class = "visually-hidden",
          radioButtons("lang", "언어 / Language", inline = TRUE, choices = c("한국어" = "ko", "English" = "en"), selected = "ko"))),
  tags$button(type = "button", id = "btn-theme", class = "tool-btn theme-btn", `aria-pressed` = "false",
              `aria-label` = "다크 모드로 전환", title = "다크 모드로 전환",
              bs_icon("moon", class = "i-moon", a11y = "deco"), bs_icon("sun", class = "i-sun", a11y = "deco")))

# ---- 검색: 페이지(서브 페이지)와 용어로 바로 이동 ------------------------------------------------
# 용어: c(한국어, 영어, 찾을 낱말, 탭, 서브 페이지)
GLOSSARY <- list(
  c("생산자잉여 변화 ΔPS", "Producer surplus change ΔPS", "낙농가 이득 dps 생산자잉여 producer", "welfare", "stake"),
  c("구매자잉여 변화 ΔCS", "Buyer surplus change ΔCS", "유업체 손실 dcs 소비자잉여 consumer buyer", "welfare", "stake"),
  c("잉여 원유 처리 비용 G", "Surplus handling cost G", "정부 비용 매입 분유 government cost", "welfare", "stake"),
  c("이전효율", "Transfer efficiency", "te 1원 효율 transfer", "welfare", "stake"),
  c("사중손실 DWL과 순후생 ΔW", "Deadweight loss and net welfare ΔW", "dwl dw 손실 순후생 deadweight", "sim", "sd"),
  c("후생 면적 A, B, D", "Welfare areas A, B, D", "면적 수급 그래프 area", "sim", "sd"),
  c("원유 공급탄력성 ε", "Supply elasticity ε", "공급 탄력성 epsilon supply", "sim", "elast"),
  c("흰 우유 소매 수요탄력성 η", "Retail demand elasticity η", "수요 탄력성 eta demand", "sim", "elast"),
  c("소매가 중 원유 몫 Sa", "Raw milk share of retail Sa", "농가 몫 sa share", "sim", "elast"),
  c("대체탄력성 σ", "Substitution elasticity σ", "sigma 시그마 substitution", "sim", "elast"),
  c("파생수요 탄력성 ηa (Muth)", "Derived demand elasticity ηa (Muth)", "유도수요 muth derived", "method", "eq"),
  c("가격하한 (wedge)", "Price floor (wedge)", "쐐기 지지가격 floor support", "method", "eq"),
  c("연동제 산식", "Price-linking formula", "원유기본가격 기준원가 변동원가 formula", "market", "policy"),
  c("쿼터제", "Quota system", "쿼터 의무 매입 quota", "market", "policy"),
  c("용도별 차등가격제", "Use-based differential pricing", "음용유 가공유 2023 차등 drinking manufacturing", "market", "policy"),
  c("원유 기본가격", "Raw milk base price", "기본가격 940 1084 base price 인상 동결", "market", "price"),
  c("유제품 수입", "Dairy imports", "치즈 분유 수입 FTA TRQ cheese powder import", "market", "structure"),
  c("가치사슬", "Value chain", "집유 유가공 소매 value chain", "market", "structure"),
  c("시장집중도 CR4, HHI", "Market concentration CR4, HHI", "과점 집중도 cr4 hhi", "market", "structure"),
  c("균형가격 P*와 생산량 Q*", "Equilibrium price P* and output Q*", "기준선 기준점 2013 baseline", "market", "baseline"),
  c("원유수취가격 추이", "Farm-gate price trend", "가격 추이 생산량 지수 trend", "market", "price"),
  c("단기와 장기 비교", "Short run vs. long run", "sr lr 단기 장기", "welfare", "srlr"),
  c("민감도 3×3", "Sensitivity 3×3", "민감도 분석 sensitivity", "welfare", "sens"),
  c("가계 부담률", "Household burden", "소득 분위 저소득 고소득 household", "welfare", "hh"),
  c("실제 시장 대조", "Reality check", "2014 재고 소매가 실제 reality", "welfare", "reality"),
  c("모형 검증 (강의 L11)", "Validation (lecture L11)", "검증 강의 예제 run_validation validation", "method", "valid"),
  c("조사 항목 현황", "Research items", "자료조사 17개 출처 research", "method", "data")
)
search_index_json <- function() {
  pages <- unlist(lapply(names(SUBPAGES), function(tab) lapply(SUBPAGES[[tab]], function(s)
    list(k = "page", ko = s[2], en = s[3], kw = "", tab = tab, sub = paste0("sub_", tab, ":", s[1]),
         tko = TAB_NAMES[[tab]][1], ten = TAB_NAMES[[tab]][2]))), recursive = FALSE)
  terms <- lapply(GLOSSARY, function(g)
    list(k = "term", ko = g[1], en = g[2], kw = g[3], tab = g[4], sub = paste0("sub_", g[4], ":", g[5]),
         tko = TAB_NAMES[[g[4]]][1], ten = TAB_NAMES[[g[4]]][2]))
  as.character(jsonlite::toJSON(c(pages, terms), auto_unbox = TRUE))
}
# 검색 창: 입력 칸에 id를 두지 않는다 (id가 있으면 Shiny가 입력값으로 묶어 글자마다 서버로 보낸다)
SEARCH_DLG <- div(id = "search-dlg", class = "search-dlg", hidden = NA, role = "dialog", `aria-modal` = "true", `aria-label` = "검색 / Search",
  div(class = "sd-backdrop", `data-close` = "1"),
  div(class = "sd-panel",
      div(class = "sd-head", bs_icon("search", a11y = "deco"),
          tags$input(type = "search", class = "sd-input", autocomplete = "off", spellcheck = "false",
                     `aria-label` = "검색어 / Search", `aria-controls` = "search-list",
                     placeholder = "페이지나 용어 검색 (예: 사중손실, 탄력성)",
                     `data-ph-ko` = "페이지나 용어 검색 (예: 사중손실, 탄력성)",
                     `data-ph-en` = "Search pages or terms (e.g. deadweight loss, elasticity)"),
          tags$kbd(class = "sd-esc", "Esc")),
      tags$ul(id = "search-list", class = "sd-list", role = "listbox"),
      div(class = "sd-foot", L("↑ ↓ 이동 · Enter 열기 · Esc 닫기 · 단축키 /", "↑ ↓ move · Enter open · Esc close · Shortcut /"))),
  tags$script(id = "search-index", type = "application/json", HTML(search_index_json())))

# 첫 화면이 그려지기 전에 테마를 정해 깜박임을 막는다 (?theme=dark|light, 없으면 저장된 선택, 기본은 밝게)
THEME_BOOT <- tags$script(HTML(
  "(function(){var t='light';try{var q=new URLSearchParams(location.search).get('theme');t=q||localStorage.getItem('rms-theme')||'light';}catch(e){}if(t!=='dark')t='light';var h=document.documentElement;h.setAttribute('data-theme',t);h.setAttribute('data-bs-theme',t);})();"))

# ---- 전체 화면 ----------------------------------------------------------------------
# 설정 패널은 오른쪽에 둔다 (위치는 미정이라 이 sidebar() 하나만 옮기면 되게 분리)
ui <- function(request) {
  page_navbar(
    id = "nav",
    window_title = BRAND_NAME,
    title = tags$span(class = "brand", brand_tile(), span(class = "brand-name", BRAND_NAME)),
    theme = theme_app,
    fillable = FALSE,
    header = tagList(
      tags$head(
        THEME_BOOT,
        tags$link(rel = "icon", type = "image/svg+xml", href = asset_src("favicon.svg")),
        tags$meta(name = "theme-color", content = "#FFFFFF"),
        tags$meta(name = "description", content = "식품가격분석론 Group 4: 원유가격 연동제가 낙농가, 유가공업체, 가계에 미치는 영향을 계산하는 정책 시뮬레이터"),
        tags$link(rel = "stylesheet", href = "webfonts/pretendard/pretendardvariable-dynamic-subset.css"),
        tags$link(rel = "stylesheet", href = asset_src("style.css")),
        tags$script(src = asset_src("app.js"))),
      if (exists("useBusyIndicators", where = asNamespace("shiny"), inherits = FALSE))
        shiny::useBusyIndicators(spinners = TRUE, pulse = TRUE),
      NAV_MEGA,
      NAV_TOOLS,
      SEARCH_DLG,
      div(id = "app-loading", role = "status", `aria-live` = "polite",
          div(class = "al-box",
              tags$img(src = asset_src("favicon.svg"), width = 56, height = 56, alt = ""),
              div(class = "al-title", BRAND_NAME),
              div(class = "al-sub", L("모형을 계산하고 있습니다", "Running the model")),
              div(class = "al-bar", span())))
    ),
    sidebar = sidebar(
      id = "settings", position = "right", width = 320, open = "closed",
      class = "settings-panel",
      CONTROLS_UI
    ),
    nav_panel(L("시뮬레이터", "Simulator"), value = "sim",     sim_ui),
    nav_panel(L("후생 결과", "Welfare"),     value = "welfare", welfare_ui),
    nav_panel(L("정책과 시장", "Policy & market"), value = "market", market_ui),
    nav_panel(L("방법론", "Methodology"),    value = "method",  method_ui)
  )
}

# ---- 그래프 캐시 ------------------------------------------------------------------
# bindCache의 기본값(cache = "app")은 앱 전체 캐시를 쓰는데, 배포판(shinylive/webR)에는 이 캐시가 없어
# "`cache` must either be "app", "session", or a cache object" 오류가 난다. 메모리 캐시를 직접 만들어 넘긴다.
PLOT_CACHE <- cachem::cache_mem(max_size = 64 * 1024^2)

# ---- 그래프 ----------------------------------------------------------------------
# dk = TRUE면 다크 모드 색. 그래프마다 COL, CONCEPT를 plot_col(), plot_concept()로 바꿔 쓴다.
theme_plot <- function(dk = FALSE) {
  pc <- plot_col(dk)
  theme_minimal(base_family = PLOT_FONT, base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(color = pc$grid, linewidth = 0.4),
          axis.title = element_text(color = pc$muted, size = 11),
          axis.text = element_text(color = pc$muted, size = 11),
          strip.text = element_text(color = pc$ink, size = 12, face = "bold", hjust = 0, margin = margin(2, 0, 6, 0)),
          legend.position = "bottom", legend.title = element_blank(),
          legend.text = element_text(color = pc$sub, size = 11),
          plot.background = element_rect(fill = pc$bg, color = NA),
          panel.background = element_rect(fill = pc$bg, color = NA),
          plot.margin = margin(8, 14, 8, 8))
}
TXT <- 3.6

plot_sd <- function(r, lg, dk = FALSE) {
  COL <- plot_col(dk); CONCEPT <- plot_concept(dk)
  k <- r$curves
  xlim <- c(r$Q0 * 0.6, r$Q0 * 1.4)
  ylim <- c(r$P0 * 0.6, r$P0 * 1.4)
  qx <- seq(xlim[1], xlim[2], length.out = 200)
  dem <- data.frame(Q = qx, P = inv_demand(k, qx))
  sup <- data.frame(Q = qx, P = inv_supply(k, qx))
  area_lab <- if (lg == "en") c(A = "A  Processors → farms", B = "B  Surplus purchase → farms", D = "D  Deadweight loss")
              else c(A = "A  유업체 → 낙농가", B = "B  잉여 매입비 → 낙농가", D = "D  사중손실")
  area_col <- setNames(c(CONCEPT$proc$light, CONCEPT$gov$light, CONCEPT$dwl$light), area_lab)
  areas <- r$areas
  areas$area <- factor(area_lab[as.character(areas$area)], levels = area_lab)
  clampx <- function(q) min(max(q, xlim[1] + 0.02 * diff(xlim)), xlim[2] - 0.02 * diff(xlim))
  ys <- ylim[1] + 0.9 * diff(ylim); qs <- clampx(k$c + k$d * ys)
  yd <- ylim[1] + 0.1 * diff(ylim); qd <- clampx(k$a - k$b * yd)
  p <- ggplot() +
    geom_polygon(data = areas, aes(x, y, fill = area), color = NA) +
    geom_hline(yintercept = r$P0, linetype = "dotted", color = COL$muted, linewidth = 0.5) +
    geom_line(data = dem, aes(Q, P), color = CONCEPT$proc$ink, linewidth = 1.1) +
    geom_line(data = sup, aes(Q, P), color = CONCEPT$farm$ink, linewidth = 1.1) +
    annotate("text", x = qs, y = inv_supply(k, qs), label = tr2(lg, "공급 (낙농가)", "Supply (farms)"),
             hjust = if (qs > xlim[1] + 0.75 * diff(xlim)) 1.1 else -0.12, vjust = 0.5,
             family = PLOT_FONT, size = TXT, color = CONCEPT$farm$ink, fontface = "bold") +
    annotate("text", x = qd, y = inv_demand(k, qd), label = tr2(lg, "수요 (유업체)", "Demand (processors)"),
             hjust = if (qd > xlim[1] + 0.75 * diff(xlim)) 1.1 else -0.12, vjust = 0.5,
             family = PLOT_FONT, size = TXT, color = CONCEPT$proc$ink, fontface = "bold") +
    annotate("label", x = xlim[1] + 0.01 * diff(xlim), y = r$P0,
             label = paste0(tr2(lg, "도입 전 P* ", "Pre-scheme P* "), num(r$P0, 2)),
             hjust = 0, vjust = 1.25, size = TXT, family = PLOT_FONT, linewidth = 0, fill = COL$bg, color = COL$muted)
  if (r$binding) {
    # A(사다리꼴)의 오른쪽 삼각형(강의 L11의 b)은 A와 D에 함께 속한다. D를 나중에 칠해 A가 직사각형처럼 보이므로,
    # b를 A 색 바탕 + D 색 빗금 + 빨간 점선 테두리로 맨 위에 다시 그려 겹치는 부분임을 보여 준다
    tri_b <- data.frame(x = c(r$Qd, r$Q0, r$Qd), y = c(r$Ps, r$P0, r$P0))
    # 빗금: 삼각형을 정규화 좌표(u, v ≥ 0, u + v ≤ 1)로 보고 u − v = c 선분을 잘라 그린다 (A 바탕 + D 색 빗금 = A이면서 D)
    hc <- seq(-0.8, 0.8, by = 0.2)
    hu0 <- pmax(hc, 0); hu1 <- (1 + hc) / 2
    hatch <- data.frame(x = r$Qd + hu0 * (r$Q0 - r$Qd), xend = r$Qd + hu1 * (r$Q0 - r$Qd),
                        y = r$P0 + (hu0 - hc) * (r$Ps - r$P0), yend = r$P0 + (hu1 - hc) * (r$Ps - r$P0))
    p <- p +
      geom_polygon(data = tri_b, aes(x, y), fill = CONCEPT$proc$light, color = NA) +
      geom_segment(data = hatch, aes(x = x, y = y, xend = xend, yend = yend), color = CONCEPT$dwl$line, linewidth = 0.55) +
      geom_polygon(data = tri_b, aes(x, y), fill = NA, color = CONCEPT$proc$line, linetype = "dashed", linewidth = 0.45) +
      geom_hline(yintercept = r$Ps, linetype = "dashed", color = COL$brand800, linewidth = 0.6) +
      annotate("label", x = xlim[1] + 0.01 * diff(xlim), y = r$Ps,
               label = paste0(tr2(lg, "연동제 가격 Ps ", "Linked price Ps "), num(r$Ps)),
               hjust = 0, vjust = -0.3, size = TXT, family = PLOT_FONT, linewidth = 0, fill = COL$bg,
               color = COL$brand800, fontface = "bold") +
      geom_point(aes(x = c(r$Qd, r$Qs), y = c(r$Ps, r$Ps)), size = 2.6, color = COL$ink)
    if (r$stock > 0.02 * r$Q0) {
      lab <- data.frame(
        x = c(xlim[1] + 0.06 * diff(xlim), (r$Qd + r$Qs + r$Q0) / 3, (r$Qd + r$Q0) / 2, (2 * r$Qd + r$Q0) / 3),
        y = c((r$P0 + r$Ps) / 2, (2 * r$Ps + r$P0) / 3, (ylim[1] + r$P0) / 2, (r$Ps + 2 * r$P0) / 3),
        t = c("A", "B", "D", "b"))
      p <- p + geom_text(data = lab, aes(x, y, label = t), family = PLOT_FONT, fontface = "bold", size = 4, color = COL$ink)
    }
  }
  if (nrow(areas) > 0) p <- p + scale_fill_manual(values = area_col, drop = FALSE) + guides(fill = guide_legend(nrow = 1))
  p + geom_point(aes(x = r$Q0, y = r$P0), size = 2.6, color = COL$ink) +
    coord_cartesian(xlim = xlim, ylim = ylim, expand = FALSE) +
    scale_x_continuous(labels = function(x) num(x)) +
    scale_y_continuous(labels = function(x) num(x)) +
    labs(x = tr2(lg, "원유 수량 (천 톤)", "Raw milk quantity (kt)"), y = tr2(lg, "원유 가격 (원/L)", "Raw milk price (KRW/L)")) +
    theme_plot(dk) +
    theme(panel.grid.major.x = element_line(color = COL$grid, linewidth = 0.4))
}

plot_whatif <- function(df, cur, m, lg, dk = FALSE) {
  COL <- plot_col(dk); CONCEPT <- plot_concept(dk)
  cc <- CONCEPT[[METRIC_CONCEPT[[m]]]]
  f <- if (lg == "en" && m != "stock") 0.1 else 1          # 영어: 억 원 → ₩ bn
  df$y <- df$y * f; cur$y <- cur$y * f
  rng <- range(c(df$y, 0)); pad <- diff(rng) * 0.18 + 1e-9
  cur$lab <- if (m == "stock") kt(cur$y, lg) else money(cur$y / f, lg)
  cur$hj <- ifelse(cur$xpos > 0.6, 1.1, -0.1)
  rising <- m %in% c("dPS", "stock")
  cur$vj <- ifelse(xor(cur$xpos > 0.6, rising), 1.5, -0.5)
  ggplot(df, aes(x, y)) +
    geom_hline(yintercept = 0, color = COL$line_strong, linewidth = 0.5) +
    geom_line(color = cc$line, linewidth = 1.2) +
    geom_point(data = cur, shape = 21, size = 3.4, stroke = 1.4, color = cc$ink, fill = COL$bg) +
    geom_label(data = cur, aes(label = lab, hjust = hj, vjust = vj), family = PLOT_FONT, fontface = "bold",
               size = TXT, color = cc$ink, fill = COL$bg, linewidth = 0, label.padding = unit(2, "pt")) +
    facet_wrap(~panel, nrow = 1, scales = "free_x") +
    scale_y_continuous(labels = function(x) num(x, if (f < 1) 0 else 0), limits = c(rng[1] - pad, rng[2] + pad)) +
    scale_x_continuous(labels = function(x) num(x, if (max(abs(x), na.rm = TRUE) < 10) 1 else 0)) +
    labs(x = NULL, y = NULL) +
    theme_plot(dk) +
    theme(panel.spacing.x = unit(28, "pt"))
}

# 실제 시장 대조: 원유 생산량 변화를 모형 단기, 실제, 모형 장기 점으로 비교한다 (편차 비교 점 그래프)
plot_reality <- function(v, lg, dk = FALSE) {
  COL <- plot_col(dk); CONCEPT <- plot_concept(dk)
  lab <- tr2(lg, c("모형 단기", "실제 2014년", "모형 장기"), c("Model, short run", "Actual 2014", "Model, long run"))
  df <- data.frame(who = factor(lab, levels = rev(lab)), x = c(v$sr, v$act, v$lr),
                   kind = c("model", "actual", "model"))
  col <- c(model = COL$muted, actual = CONCEPT$farm$ink)
  lim <- range(c(0, df$x)); pad <- diff(lim) * 0.25 + 0.5
  ggplot(df, aes(x, who)) +
    geom_vline(xintercept = 0, color = COL$line_strong, linewidth = 0.5) +
    geom_segment(aes(x = 0, xend = x, yend = who), color = COL$line_strong, linewidth = 0.8) +
    geom_point(aes(color = kind), size = 4.2) +
    geom_text(aes(label = paste0(sgn(x, 1), "%"), color = kind), hjust = -0.35, family = PLOT_FONT, fontface = "bold", size = TXT) +
    scale_color_manual(values = col, guide = "none") +
    scale_x_continuous(labels = function(x) paste0(num(x), "%"), limits = c(min(lim[1], 0) - 0.3, lim[2] + pad)) +
    labs(x = NULL, y = NULL) +
    theme_plot(dk) +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = COL$grid, linewidth = 0.4),
          axis.text.y = element_text(color = COL$ink, size = 12))
}

# ---- 서버 ----------------------------------------------------------------------
server <- function(input, output, session) {

  lang <- reactive(if (identical(input$lang, "en")) "en" else "ko")
  tr <- function(ko, en) if (lang() == "en") en else ko
  # 다크 모드: 브라우저(www/app.js)가 theme_mode를 보낸다. 그래프 색과 캐시 키에 쓴다.
  dark <- reactive(identical(input$theme_mode, "dark"))

  # 언어가 바뀌면: 정보 아이콘 툴팁과 선택 목록의 이름을 바꾼다 (선택값은 유지)
  observeEvent(lang(), {
    lg <- lang()
    for (id in ls(TIPS)) update_tooltip(id, TIPS[[id]][[lg]])
    updateSelectInput(session, "scenario",
                      choices = setNames(SCENARIOS$id, if (lg == "en") SCENARIOS_EN$name else SCENARIOS$name),
                      selected = isolate(input$scenario))
    updateSelectInput(session, "metric", choices = setNames(METRIC_IDS, METRIC_NAMES[[lg]]),
                      selected = isolate(input$metric))
  }, ignoreInit = TRUE)

  setBookmarkExclude(c("bookmark", "demo_preset", "reset", "to_method", "tt_ps", "tt_cs", "tt_g", "tt_dw", "theme_mode", ls(TIPS)))
  observeEvent(input$bookmark, session$doBookmark())
  onBookmarked(function(url) {
    updateQueryString(url)
    showModal(modalDialog(
      title = tr("이 설정 링크", "Link to these settings"),
      p(tr("아래 링크를 열면 지금의 시나리오, 원유가격, 탄력성, 잉여 원유 처리 설정, 탭, 언어가 그대로 재현됩니다. 발표 Q&A용으로 미리 저장해 두세요.",
           "Opening this link restores the current scenario, raw milk price, elasticities, surplus handling, tab and language. Save it ahead of a presentation Q&A.")),
      tags$textarea(id = "bm_url", class = "form-control", rows = 3, readonly = NA, `aria-label` = "URL", url),
      footer = tagList(
        tags$button(type = "button", class = "btn btn-primary",
                    onclick = sprintf("navigator.clipboard.writeText(document.getElementById('bm_url').value); this.textContent='%s';",
                                      tr("복사됨", "Copied")),
                    tr("링크 복사", "Copy link")),
        modalButton(tr("닫기", "Close"))),
      easyClose = TRUE))
  })
  observeEvent(input$to_method, { nav_select("nav", "method"); session$sendCustomMessage("goSection", "sub_method:valid") })
  # 설정 패널: 처음엔 접혀 있고 ≡ 단추로 연다. 설정을 쓰지 않는 탭으로 가면 닫는다
  observeEvent(input$nav, if (!input$nav %in% c("sim", "welfare")) toggle_sidebar("settings", open = FALSE), ignoreInit = TRUE)

  # 시나리오를 고르면 가격, 기간, 탄력성을 한 번에 바꾼다. 바뀔 입력은 새 값이 도착할 때까지 얼려 두어
  # '새 가격 + 이전 탄력성' 같은 중간 결과가 화면에 잠깐 보이지 않게 한다
  observeEvent(input$scenario, {
    s <- SCENARIOS[SCENARIOS$id == input$scenario, ]
    set_now <- function(id, value, update) {
      if (!isTRUE(all.equal(input[[id]], value))) { freezeReactiveValue(input, id); update() }
    }
    if (!is.na(s$price)) set_now("policy_price", s$price, function() updateSliderInput(session, "policy_price", value = s$price))
    if (!is.na(s$run)) {
      e <- ELAST_PRESET[[s$run]]
      set_now("run", s$run, function() updateRadioButtons(session, "run", selected = s$run))
      set_now("eta_r", e$eta_r, function() updateSliderInput(session, "eta_r", value = e$eta_r))
      set_now("eps_s", e$eps_s, function() updateSliderInput(session, "eps_s", value = e$eps_s))
    }
  }, ignoreInit = TRUE)
  observeEvent(input$policy_price, {
    s <- SCENARIOS[SCENARIOS$id == input$scenario, ]
    if (!is.na(s$price) && input$policy_price != s$price) updateSelectInput(session, "scenario", selected = "custom")
  }, ignoreInit = TRUE)

  output$scenario_meta <- renderUI({
    i <- which(SCENARIOS$id == input$scenario)
    if (SCENARIOS$id[i] == "custom") return(NULL)
    div(class = "scenario-meta", span(tr("출처: ", "Source: "), tr(SCENARIOS$source[i], SCENARIOS_EN$source[i])),
        HTML(status_chip(SCENARIOS$상태[i], lang())))
  })

  observeEvent(input$run, {
    p <- ELAST_PRESET[[input$run]]
    updateSliderInput(session, "eta_r", value = p$eta_r)
    updateSliderInput(session, "eps_s", value = p$eps_s)
  }, ignoreInit = TRUE)

  preset_now <- reactive({
    p <- ELAST_PRESET[[input$run]]
    if (isTRUE(all.equal(c(input$eta_r, input$eps_s), c(p$eta_r, p$eps_s)))) input$run else "custom"
  })
  run_label <- reactive(switch(preset_now(), SR = tr("단기 기본값", "Short-run default"),
                               LR = tr("장기 기본값", "Long-run default"), tr("직접 조정", "Custom")))
  output$preset_state <- renderUI({
    if (preset_now() != "custom") return(NULL)
    p <- ELAST_PRESET[[input$run]]
    div(class = "preset-note", bs_icon("pencil"),
        paste0(tr("직접 조정 중입니다. ", "Custom values. "),
               if (input$run == "SR") tr("단기", "short-run") else tr("장기", "long-run"),
               tr(" 기본값은 ε ", " default is ε "), num(p$eps_s, 2), ", η ", num(p$eta_r, 2), tr("입니다.", ".")))
  })

  observeEvent(input$demo_preset, {
    id <- input$demo_preset
    if (!is.character(id) || length(id) != 1L || !id %in% names(DEMO_PRESETS)) return()
    p <- DEMO_PRESETS[[id]]
    d <- SCENARIOS[match(p$scenario, SCENARIOS$id), ]
    e <- ELAST_PRESET[[p$run]]
    updateSelectInput(session, "scenario", selected = p$scenario)
    updateSliderInput(session, "policy_price", value = d$price)
    updateRadioButtons(session, "run", selected = p$run)
    updateSliderInput(session, "eta_r", value = e$eta_r)
    updateSliderInput(session, "eps_s", value = e$eps_s)
    updateSliderInput(session, "Sa", value = ELAST_DEFAULT$Sa)
    updateSliderInput(session, "sigma", value = ELAST_DEFAULT$sigma)
    updateSliderInput(session, "Pv", value = SURPLUS_DEFAULT$Pv)
    updateRadioButtons(session, "payer", selected = p$payer)
    nav_select("nav", "sim")
    session$sendCustomMessage("goSection", "sub_sim:result")
  }, once = TRUE)

  observeEvent(input$reset, {
    updateSelectInput(session, "scenario", selected = "base")
    updateSliderInput(session, "policy_price", value = BASE$policy_default)
    updateRadioButtons(session, "run", selected = "SR")
    updateSliderInput(session, "eta_r", value = ELAST_PRESET$SR$eta_r)
    updateSliderInput(session, "eps_s", value = ELAST_PRESET$SR$eps_s)
    updateSliderInput(session, "Sa", value = ELAST_DEFAULT$Sa)
    updateSliderInput(session, "sigma", value = ELAST_DEFAULT$sigma)
    updateRadioButtons(session, "payer", selected = SURPLUS_DEFAULT$payer)
    updateSliderInput(session, "Pv", value = SURPLUS_DEFAULT$Pv)
  })

  make_inp <- function(policy_price, eta_r, eps_s, Sa = input$Sa, sigma = input$sigma) {
    list(policy_price = policy_price, P0 = BASE$P0, Q0 = BASE$Q0,
         eta_farm = derived_eta(eta_r, Sa, sigma), eps_s = eps_s, Sa = Sa,
         Pv = if (is.null(input$Pv)) SURPLUS_DEFAULT$Pv else input$Pv,
         payer = if (is.null(input$payer)) SURPLUS_DEFAULT$payer else input$payer,
         household = HOUSEHOLD)
  }
  run_preset <- function(run, price = input$policy_price) {
    p <- ELAST_PRESET[[run]]
    simulate(make_inp(price, p$eta_r, p$eps_s))
  }

  inp <- reactive(make_inp(input$policy_price, input$eta_r, input$eps_s))
  res <- reactive(simulate(inp()))
  chk <- reactive(identity_check(res()))
  why <- reactive({
    w <- explain(res())
    if (lang() == "en") {
      w <- lapply(w, function(s) paste0(s, "  (KRW 100M)"))
      w$TE <- sub("이전효율", "Transfer efficiency", w$TE)
    }
    w
  })
  payer_name <- reactive(if (res()$payer == "gov") tr("정부", "government") else tr("유업체", "processors"))
  M  <- function(x) money(x, lang())
  KT <- function(x) kt(x, lang())

  output$price_big <- renderUI({
    r <- res()
    div(class = "price-readout",
        div(class = "price-big", span(class = "price-num", num(input$policy_price)),
            span(class = "price-unit", tr("원/L", "KRW/L"))),
        div(class = "price-delta",
            if (r$binding) paste0(tr("도입 전 P* 대비 ", "vs. pre-scheme P*: "), sgn(r$dp), tr("원/L (", " KRW/L ("), sgn(r$farm_pct, 1), "%)")
            else tr("도입 전 P* 이하라서 가격하한이 효력을 갖지 않습니다", "At or below pre-scheme P*, so the floor does not bind")))
  })

  output$eta_farm_txt <- renderUI({
    HTML(paste0(tr("→ 원유 수요탄력성 η<sub>a</sub> = <b>", "→ Raw milk demand elasticity η<sub>a</sub> = <b>"),
                num(inp()$eta_farm, 2), "</b>",
                "<span class='derived-sub'>", tr("Sa·η − Sb·σ로 계산", "Computed as Sa·η − Sb·σ"),
                " (Sa ", num(input$Sa, 2), ", σ ", num(input$sigma, 2), ")</span>"))
  })

  # ---- 머리글 ----
  cond_ui <- function() {
    r <- res()
    item <- function(k, v) span(class = "cond", span(class = "cond-k", k), span(class = "cond-v", v))
    tagList(span(class = "cond-lead", tr("이 조건이면", "With")),
            item(tr("원유가격", "Raw milk price"), wonL(r$Ps, lang())),
            item(tr("공급탄력성 ε", "Supply elasticity ε"), num(input$eps_s, 2)),
            item(tr("원유 수요탄력성 ηa", "Raw milk demand elasticity ηa"), num(inp()$eta_farm, 2)),
            item(tr("기간", "Horizon"), run_label()))
  }
  # 시뮬레이터와 후생 결과의 모든 서브 페이지 머리에 같은 입력 조건을 보여 준다
  for (id in c("cond_result", "cond_sd", "cond_whatif", "cond_elast", "cond_stake", "cond_srlr", "cond_sens", "cond_hh"))
    local({ output[[id]] <- renderUI(cond_ui()) })

  output$hero_title <- renderUI({
    r <- res()
    if (!r$binding) return(HTML(tr("가격하한 효력이 없어<br>시장은 도입 전 균형에서 거래됩니다",
                                   "The price floor does not bind,<br>so the market trades at the pre-scheme equilibrium")))
    if (lang() == "en")
      HTML(paste0("<span class='hl-gov'>", KT(r$stock), "</span> of raw milk is left over,<br>",
                  "and total welfare falls by <span class='hl-dwl'>", money(-r$dW, "en") |> sub(pattern = "^\\+", replacement = ""), "</span>"))
    else
      HTML(paste0("원유 <span class='hl-gov'>", KT(r$stock), "</span>이 남고,<br>",
                  "사회 전체 후생은 <span class='hl-dwl'>", num(-r$dW), "억 원</span> 줄어듭니다"))
  })
  output$hero_sub <- renderUI({
    r <- res()
    if (!r$binding) tr("연동제 가격이 도입 전 균형가격 P*(980.29원/L) 이하입니다. 가격을 올려 보세요.",
                       "The linked price is at or below the pre-scheme equilibrium P* (980.29 KRW/L). Try raising it.")
    else {
      lg <- lang()
      kv_inline(list(
        c("인상폭", paste0(sgn(r$dp), "원/L (", sgn(r$farm_pct, 1), "%)"), "Increase", paste0(sgn(r$dp), " KRW/L (", sgn(r$farm_pct, 1), "%)")),
        c("기준 수량", "2013년 연간 원유 생산량", "Base quantity", "2013 annual raw milk output"),
        c("반응 기간", if (input$run == "SR") "1년 안 (단기)" else "착유우 수 조정 후 (장기)",
          "Horizon", if (input$run == "SR") "Within one year (short run)" else "After herd adjustment (long run)")), lg = lg)
    }
  })

  # ---- 지표 카드 ----
  output$vb_ps <- renderText(M(res()$dPS))
  output$vb_cs <- renderText(M(res()$dCS))
  output$vb_g  <- renderText(M(-res()$G))
  output$vb_dw <- renderText(M(res()$dW))
  output$vb_ps_title <- renderUI(tr("낙농가", "Farms"))
  output$vb_cs_title <- renderUI(tr("유업체", "Processors"))
  output$vb_g_title  <- renderUI(paste0(tr("잉여 원유 처리 (", "Surplus handling ("), payer_name(), ")"))
  output$vb_dw_title <- renderUI(tr("사회 전체", "Total"))

  observe({
    w <- why()
    update_tooltip("tt_ps", w$dPS)
    update_tooltip("tt_cs", w$dCS)
    update_tooltip("tt_g",  paste0(w$G, tr(" → 후생 변화는 −G", " → welfare change is −G")))
    update_tooltip("tt_dw", paste0(w$dW, tr(" = −사중손실. ", " = −deadweight loss. "), w$DWL))
  })

  output$story <- renderUI({
    r <- res(); c <- chk(); lg <- lang(); h <- r$household
    if (!r$binding) return(p(tr("연동제 가격이 도입 전 균형가격 P* 이하이므로 가격하한이 효력을 갖지 않습니다. 시장은 P*와 Q*에서 거래되고 후생 변화는 없습니다.",
                                "The linked price is at or below the pre-scheme equilibrium P*, so the floor does not bind. The market trades at P*, Q* and welfare does not change.")))
    txt <- if (lg == "en") paste0(
      "Processors pay <b>", sgn(r$dp), " KRW</b> more per litre and cut purchases to <b>", KT(r$Qd),
      "</b>. Farms produce <b>", KT(r$Qs), "</b>, leaving <b>", KT(r$stock), "</b> of surplus that the ",
      payer_name(), " buys and turns into milk powder. If the cost passes into retail prices, the white milk retail price rises by about <b>",
      sgn(r$retail_pct, 1), "%</b> and the burden on a household in ", tolower(HOUSEHOLD_GROUP_EN[1]), " rises by about <b>",
      pct(h$income_pct[1], 3), "</b> of its spending.")
    else paste0(
      "유업체는 원유를 리터당 <b>", sgn(r$dp), "원</b> 더 주고 사며 구매량을 <b>", KT(r$Qd),
      "</b>으로 줄입니다. 낙농가는 <b>", KT(r$Qs), "</b>을 생산해 <b>", KT(r$stock),
      "</b>이 남고, ", payer_name(), "가 이를 사서 분유로 전환합니다. ",
      "부담이 소매가로 전가되면 흰 우유 소매가는 약 <b>", sgn(r$retail_pct, 1), "%</b> 오르고, ",
      h$group[1], " 가구의 소비지출 대비 부담은 약 <b>", pct(h$income_pct[1], 3), "</b> 늘어납니다.")
    tagList(
      p(HTML(txt)),
      p(class = "check-line",
        if (c$ok) tagList(bs_icon("check-circle"), tr(" 검산: ΔCS + ΔPS − G = ΔW, 곡선 아래 적분값과 일치",
                                                      " Check: ΔCS + ΔPS − G = ΔW matches integration under the curves"))
        else tagList(bs_icon("x-circle"), paste0(tr(" 검산 불일치: 차이 ", " Check failed: gap "), num(c$gap, 1)))))
  })

  output$sd_title <- renderUI({
    r <- res()
    if (!r$binding) tr("연동제 가격이 P* 이하이므로 가격하한 효력이 없습니다", "The linked price is at or below P*, so the floor does not bind")
    else if (lang() == "en") paste0("At ", wonL(r$Ps, "en"), ", farm output of ", KT(r$Qs), " exceeds processor purchases of ",
                                    KT(r$Qd), ", leaving ", KT(r$stock), " of surplus")
    else paste0("원유 ", wonL(r$Ps, "ko"), "에서 낙농가 생산량 ", KT(r$Qs), "이 유업체 구매량 ",
                KT(r$Qd), "을 넘어 ", KT(r$stock), "이 남습니다")
  })
  # 그래프 캐시: 같은 설정(과 언어)이 다시 오면 저장해 둔 그림을 바로 보낸다
  output$sd_plot <- bindCache(renderPlot(plot_sd(res(), lang(), dark()), res = 96, alt = reactive({
    r <- res()
    tr(paste0("수요와 공급 그래프. 원유가격 ", num(r$Ps), "원/L에서 공급량 ", num(r$Qs), "천 톤, 수요량 ", num(r$Qd), "천 톤, 잉여 ", num(r$stock), "천 톤."),
       paste0("Supply-demand chart. At ", num(r$Ps), " KRW/L, supply ", num(r$Qs), " kt, demand ", num(r$Qd), " kt, surplus ", num(r$stock), " kt."))
  })), inp(), lang(), dark(), cache = PLOT_CACHE)

  # ---- 가격과 탄력성이 바뀌면 ----
  whatif <- reactive({
    m <- input$metric; lg <- lang()
    pg <- seq(980, 1300, by = 10)
    eg <- seq(0.05, 2, by = 0.05)
    lab_p <- tr2(lg, "원유가격(원/L)에 따라", "By raw milk price (KRW/L)")
    lab_e <- tr2(lg, "원유 공급탄력성 ε에 따라", "By supply elasticity ε")
    df <- rbind(
      data.frame(panel = lab_p, x = pg,
                 y = vapply(pg, function(p) metric_val(simulate(make_inp(p, input$eta_r, input$eps_s)), m), 0)),
      data.frame(panel = lab_e, x = eg,
                 y = vapply(eg, function(e) metric_val(simulate(make_inp(input$policy_price, input$eta_r, e)), m), 0)))
    df$panel <- factor(df$panel, levels = c(lab_p, lab_e))
    v <- metric_val(res(), m)
    cur <- data.frame(panel = factor(c(lab_p, lab_e), levels = c(lab_p, lab_e)),
                      x = c(input$policy_price, input$eps_s), y = c(v, v),
                      xpos = c((input$policy_price - 980) / 320, (input$eps_s - 0.05) / 1.95))
    list(df = df, cur = cur, m = m, lg = lg)
  })
  output$whatif_plot <- bindCache(renderPlot({
    w <- whatif(); plot_whatif(w$df, w$cur, w$m, w$lg, dark())
  }, res = 96, alt = reactive({
    w <- whatif()
    paste0(METRIC_NAMES[[w$lg]][METRIC_IDS == w$m],
           tr2(w$lg, ": 원유가격과 공급탄력성에 따른 변화를 보여 주는 선 그래프.", ": line chart of changes by raw milk price and supply elasticity."))
  })), input$metric, inp(), lang(), dark(), cache = PLOT_CACHE)

  output$market_tbl <- renderTable({
    r <- res()
    # 생산자 가격(낙농가 수취가격), 원유 구매자 가격(유업체 실질 구매가격), 최종 소비자 가격(흰 우유 소매가격)
    # 소매가격: 인상 전 서울우유 1L 대형마트 가격(2-4-pre)에 Sa × 원유가 변화율을 적용한 근사값
    retail0 <- research_num("2-4-pre")
    base  <- c(r$P0, r$P0, r$Q0, r$Q0, 0, retail0)
    after <- c(r$Ps, r$P_proc_eff, r$Qs, r$Qd, r$stock, retail0 * (1 + r$retail_pct / 100))
    chg   <- after - base
    rate  <- ifelse(base > 0, paste0(" (", sgn(chg / ifelse(base > 0, base, NA_real_) * 100, 1), "%)"), "")
    df <- data.frame(
      a = tr(c("낙농가 수취가격 (원/L)", "유업체 실질 구매가격 (원/L)", "낙농가 생산량 (천 톤)", "유업체 구매량 (천 톤)",
               "남는 원유 (천 톤)", "흰 우유 소매가격 (원/L, 모형)"),
             c("Farm price (KRW/L)", "Processors' effective purchase price (KRW/L)", "Farm output (kt)", "Processor purchases (kt)",
               "Surplus milk (kt)", "White milk retail price (KRW/L, model)")),
      b = num(base), c = num(after), d = paste0(sgn(chg), rate))
    names(df) <- tr(c("항목", "기준", "현재", "변화"), c("Item", "Base", "Current", "Change"))
    df
  }, hover = TRUE, width = "100%", align = "lrrr")

  output$elast_now_tbl <- renderUI({
    r <- research(ELAST_IDS)
    df <- data.frame(
      a = c(tr(r$label, r$label_en), tr("ηa 원유 수요 (계산)", "ηa raw milk demand (derived)")),
      b = num(c(input$eps_s, input$eta_r, input$Sa, input$sigma, inp()$eta_farm), 2),
      c = c(num(elast_values(), 2), tr("계산", "derived")),
      d = c(num(elast_values("long"), 2), tr("계산", "derived")),
      e = c(elasticity_ranges(), "–"))
    names(df) <- tr(c("탄력성", "현재", "단기 기본", "장기 기본", "등록 범위"),
                    c("Elasticity", "Current", "SR default", "LR default", "Recorded range"))
    tbl_ui(add_status(df, c(elast_status(), derived_status()), lang()), "lrrrrl")
  })

  # ---- 후생 결과 ----
  output$welfare_title <- renderUI({
    r <- res()
    if (!r$binding || is.na(r$TE) || r$TE <= 0) return(tr("가격하한 효력이 없어 후생 변화가 없습니다", "The floor does not bind, so welfare does not change"))
    if (lang() == "en")
      HTML(paste0("For every ₩1 farms gain,<br>", if (r$payer == "gov") "processors and government pay " else "processors pay ",
                  "<span class='hl-dwl'>₩", num(1 / r$TE, 2), "</span>"))
    else HTML(paste0("낙농가가 1원을 얻을 때<br>", if (r$payer == "gov") "유업체와 정부가" else "유업체가",
                     " <span class='hl-dwl'>", num(1 / r$TE, 2), "원</span>을 냅니다"))
  })

  output$stake_rows <- renderUI({
    r <- res(); w <- why()
    vals <- c(r$dPS, r$dCS, -r$G, r$dW)
    mx <- max(abs(vals), 1e-9)
    row <- function(icon, name, sub, v, cls, tip, total = FALSE) {
      wd <- abs(v) / mx * 48
      pos <- if (v >= 0) sprintf("left:50%%;width:%.1f%%", wd) else sprintf("right:50%%;width:%.1f%%", wd)
      div(class = paste("srow", if (total) "total"),
          span(class = "srow-icon", art(icon, 40)),
          div(div(class = "srow-name", name, tooltip(span(class = "tip-icon", tabindex = "0", bs_icon("info-circle")), tip)),
              div(class = "srow-sub", sub)),
          div(class = "srow-track", div(class = "axis"), div(class = paste("dbar", cls), style = pos)),
          div(class = paste("srow-val", cls), M(v)))
    }
    div(class = "srows",
      row("cow", tr("낙농가", "Farms"), tr("생산자잉여 변화 ΔPS", "Producer surplus change ΔPS"), r$dPS, "farm", w$dPS),
      row("factory", tr("유업체", "Processors"), tr("구매자잉여 변화 ΔCS", "Buyer surplus change ΔCS"), r$dCS, "proc", w$dCS),
      row("sack", paste0(tr("잉여 원유 처리 (", "Surplus handling ("), payer_name(), ")"),
          tr("처리 비용 G를 뺀 값 (−G)", "Minus the handling cost (−G)"), -r$G, "gov", w$G),
      row("scale", tr("사회 전체", "Total"), tr("순후생 변화 ΔW = 위 세 줄의 합", "Net welfare change ΔW = sum of the rows above"),
          r$dW, "dwl", w$dW, total = TRUE)
    )
  })

  output$metric_rows <- renderUI({
    r <- res(); w <- why()
    row <- function(icon, name, sub, val, tip = NULL)
      div(class = "mrow",
          span(class = "mrow-icon", art(icon, 36)),
          div(div(class = "mrow-name", name, if (!is.null(tip)) tooltip(span(class = "tip-icon", tabindex = "0", bs_icon("info-circle")), tip)),
              div(class = "mrow-sub", sub)),
          div(class = "mrow-val", val))
    div(class = "mbox",
        row("cycle", tr("이전효율", "Transfer efficiency"),
            tr("낙농가가 얻은 몫 ÷ 다른 주체가 낸 몫 (1에 가까울수록 효율적)", "Farm gain ÷ what others pay (closer to 1 is more efficient)"),
            if (is.na(r$TE)) "-" else num(r$TE, 2), w$TE),
        row("sack", tr("남는 원유", "Surplus milk"), tr("낙농가 생산량 − 유업체 구매량", "Farm output − processor purchases"), KT(r$stock)),
        row("milk", tr("흰 우유 소매가 변화율", "White milk retail change"),
            paste0(tr("원유가 변화율의 Sa(", "Sa ("), num(input$Sa, 2), tr(")만큼 전가", ") of the raw milk change passed through")),
            paste0(sgn(r$retail_pct, 1), "%")))
  })

  srlr <- reactive(list(SR = run_preset("SR"), LR = run_preset("LR")))

  output$srlr_plot <- bindCache(renderPlot({
    dk <- dark(); COL <- plot_col(dk)
    s <- srlr(); lg <- lang(); f <- if (lg == "en") 0.1 else 1
    lv <- tr2(lg, c("낙농가", "유업체", "잉여 처리", "사회 전체"), c("Farms", "Processors", "Surplus handling", "Total"))
    pl <- tr2(lg, c("단기 기본값", "장기 기본값"), c("Short-run default", "Long-run default"))
    df <- do.call(rbind, lapply(names(s), function(n) data.frame(
      기간 = ifelse(n == "SR", pl[1], pl[2]), 항목 = lv,
      값 = c(s[[n]]$dPS, s[[n]]$dCS, -s[[n]]$G, s[[n]]$dW) * f)))
    df$항목 <- factor(df$항목, levels = rev(lv))
    df$기간 <- factor(df$기간, levels = rev(pl))
    lim <- max(1, max(abs(df$값)) * 1.35)
    ggplot(df, aes(값, 항목, fill = 기간)) +
      geom_col(position = position_dodge(0.8), width = 0.74) +
      geom_vline(xintercept = 0, color = COL$ink, linewidth = 0.5) +
      geom_text(aes(label = num(값, if (f < 1) 1 else 0), hjust = ifelse(값 >= 0, -0.15, 1.15)), position = position_dodge(0.8),
                family = PLOT_FONT, size = 3.4, color = COL$sub) +
      scale_fill_manual(values = setNames(c(COL$period_sr, COL$period_lr), pl), breaks = pl) +
      scale_x_continuous(labels = function(x) num(x), limits = c(-lim, lim)) +
      labs(x = NULL, y = NULL) + theme_plot(dk) +
      theme(legend.position = "top", legend.justification = "left",
            panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = COL$grid, linewidth = 0.4),
            axis.text.y = element_text(color = COL$ink, size = 12))
  }, res = 96, alt = reactive(tr("단기와 장기 기본 탄력성에서 이해관계자별 후생 변화를 비교한 막대그래프.",
                                 "Bar chart comparing welfare changes by stakeholder under short- and long-run default elasticities."))), input$policy_price, input$Sa, input$sigma, input$Pv, input$payer, lang(), dark(), cache = PLOT_CACHE)

  # ---- 실제 시장 대조 ----
  # 모형은 2013년 실제 연동제 가격과 단기·장기 기본 탄력성으로 계산한다 (사이드바의 가격과 무관).
  # 관측값은 research.csv(q2014, 2-2, 2-4-pre/post)에서 market_observations()로 가져온다.
  reality <- reactive({
    sr <- run_preset("SR", BASE$P_policy); lr <- run_preset("LR", BASE$P_policy)
    obs <- market_observations()
    list(act = obs[1], stock = obs[2], retail_act = obs[3],
         sr = (sr$Qs / BASE$Q0 - 1) * 100, lr = (lr$Qs / BASE$Q0 - 1) * 100,
         stock_sr = sr$stock, stock_lr = lr$stock, retail = sr$retail_pct)
  })
  output$reality_tbl <- renderUI({
    lg <- lang()
    reference_run <- function(horizon) {
      e <- ELAST_PRESET[[horizon]]
      simulate(make_inp(BASE$P_policy, e$eta_r, e$eps_s, Sa = ELAST_DEFAULT$Sa,
                        sigma = ELAST_DEFAULT$sigma))
    }
    sr <- reference_run("SR"); lr <- reference_run("LR")
    r <- research(c("q2014", "2-2", "2-4"))
    observed <- market_observations()
    fmt_pct <- function(x) if (is.na(x)) tr("원자료 확인 필요", "Primary source pending") else paste0(sgn(x, 1), "%")
    fmt_kt <- function(x) if (is.na(x)) tr("원자료 확인 필요", "Primary source pending") else paste0(num(x, 1), tr("천 톤", " kt"))
    model <- function(x) c(fmt_pct(100 * (x$Qs / BASE$Q0 - 1)), fmt_kt(x$stock), fmt_pct(x$retail_pct))
    # 소매가 관측은 인상 전후 가격(2-4-pre, 2-4-post)으로 계산하므로 시점과 출처도 그 행에서 가져온다
    rp <- research("2-4-post")
    df <- data.frame(
      metric = tr(c("원유 생산량 변화", "잉여 원유 / 연말 재고 증가분", "흰 우유 소매가 변화 (서울우유 1L)"),
                  c("Farm output change", "Model surplus / observed stock change", "White milk retail price change (Seoul Milk 1 L)")),
      sr = model(sr), lr = model(lr),
      obs = c(fmt_pct(observed[1]), fmt_kt(observed[2]), fmt_pct(observed[3])),
      period = c("2013 → 2014", r$period[2], "2013.8.30"),
      source = c(tr(r$source, r$source_en)[1:2], tr(rp$source, rp$source_en)))
    names(df) <- tr(c("지표", "모형 단기", "모형 장기", "실제 관측", "관측 시점", "출처"),
                    c("Measure", "Model SR", "Model LR", "Observed", "Observed period", "Source"))
    tbl_ui(add_status(df, market_status(), lg), "lrrllll")
  })
  output$reality_read <- renderUI({
    v <- reality(); f <- function(x) paste0(sgn(x, 1), "%"); en <- lang() == "en"
    between <- function(x, a, b) x >= min(a, b) && x <= max(a, b)
    where <- function(ok) if (en) (if (ok) "<b>between</b>" else "<b>outside</b>") else (if (ok) "<b>사이</b>에 있습니다." else "<b>범위 밖</b>에 있습니다.")
    st <- v$stock; rt <- v$retail_act
    # 생산량과 재고는 모형의 단기·장기 범위와 비교하고, 소매가는 Sa 전가율로 계산한 모형 값과 비교한다
    lines <- list(
      if (en) paste0("Actual 2014 output change (<b>", f(v$act), "</b>) lies ", where(between(v$act, v$sr, v$lr)),
                     " the model's short run (", f(v$sr), ") and long run (", f(v$lr), ").")
      else paste0("2014년 실제 생산량 변화(<b>", f(v$act), "</b>)는 모형의 단기(", f(v$sr), ")와 장기(", f(v$lr), ") ", where(between(v$act, v$sr, v$lr))),
      if (!is.na(st)) (if (en) paste0("The 2014 stock increase (<b>", KT(st), "</b>, raw milk equivalent) lies ", where(between(st, v$stock_sr, v$stock_lr)),
                                      " the model's surplus in the short run (", KT(v$stock_sr), ") and long run (", KT(v$stock_lr), ").")
                       else paste0("2014년 재고 증가(<b>", KT(st), "</b>, 원유 환산)는 모형의 단기(", KT(v$stock_sr), ")와 장기(", KT(v$stock_lr), ") 남는 원유 ",
                                   where(between(st, v$stock_sr, v$stock_lr)))),
      if (!is.na(rt)) (if (en) paste0("The actual retail rise (<b>", f(rt), "</b>) is ", if (rt > v$retail) "larger" else "smaller",
                                      " than the model's pass-through (", f(v$retail), "): of the 220 KRW rise, raw milk was 106 KRW.")
                       else paste0("실제 소매가는 <b>", f(rt), "</b> 올라 모형의 전가분(", f(v$retail), ")보다 ", if (rt > v$retail) "컸습니다" else "작았습니다",
                                   ". 인상분 220원 중 원유분은 106원이었습니다.")))
    div(class = "note-bar",
        lapply(Filter(Negate(is.null), lines), function(x) p(class = "mb-1", HTML(x))),
        div(class = "note-sub", tr("실제 값 출처: 낙농진흥회 원유수급개황(재고), 서울우유 1L 대형마트 판매가(KREI 2013, 아이뉴스24). 검증 기록은 저장소 docs/출처-검증-기록.md에 있습니다.",
                                   "Sources: KDC raw milk balance (stocks), Seoul Milk 1 L large-mart price (KREI 2013, inews24). The verification log is docs/출처-검증-기록.md in the repository.")))
  })
  output$reality_plot <- bindCache(renderPlot(plot_reality(reality(), lang(), dark()), res = 96,
    alt = reactive(tr("원유 생산량 변화 비교 점 그래프: 모형 단기, 실제 2014년, 모형 장기.",
                      "Dot chart comparing raw milk output change: model short run, actual 2014, model long run."))),
    input$Sa, input$sigma, input$Pv, input$payer, lang(), dark(), cache = PLOT_CACHE)

  output$hh_rows <- renderUI({
    r <- res(); h <- r$household; lg <- lang()
    burden <- h$income_pct
    mx <- max(burden, 1e-12, na.rm = TRUE)
    lab <- tr(c("저소득 가구", "고소득 가구"), c("Low-income", "High-income"))
    grp <- if (lg == "en") HOUSEHOLD_GROUP_EN else h$group
    rows <- lapply(seq_len(nrow(h)), function(i)
      div(class = "hrow",
          span(class = "hrow-icon", art("house", 36)),
          div(div(class = "hrow-name", lab[i]), div(class = "hrow-sub", grp[i])),
          div(div(class = "hrow-val", paste0("+", pct(burden[i], 3))),
              div(class = "hrow-sub text-end", tr("소비지출 대비", "of spending"))),
          div(div(class = "hbar", div(style = sprintf("width:%.0f%%", burden[i] / mx * 100))),
              div(class = "hbar-cap", paste0(tr("유제품·알 지출 비중 ", "Dairy & egg budget share "), pct(h$budget_share[i] * 100, 2))))))
    ratio <- if (burden[2] > 0) burden[1] / burden[2] else NA
    tagList(div(class = "hrows", rows),
            div(class = "note-bar", HTML(if (lg == "en")
              paste0("Relative to spending, the low-income burden is ", if (is.na(ratio)) "-" else paste0("<b>", num(ratio, 1), "×</b>"), " the high-income burden.")
              else paste0("소비지출 대비 부담률은 저소득층이 고소득층의 ", if (is.na(ratio)) "-" else paste0("<b>", num(ratio, 1), "배</b>"), "입니다.")),
              kv_inline(list(c("소매가 상승 가정", paste0(sgn(r$retail_pct, 1), "%"), "Assumed retail rise", paste0(sgn(r$retail_pct, 1), "%")),
                             c("계산 방식", "전가율만 사용 (단기와 장기 결과 동일)", "Method", "Pass-through only (same in short and long run)"),
                             c("가계자료", "KOSIS 2013, 유제품·알", "Household data", "KOSIS 2013, dairy & eggs")), lg = lg)))
  })

  output$sens_tbl <- renderUI({
    eps_grid <- elasticity_grid(if (identical(input$run, "LR")) "LR" else "SR")
    dp_grid  <- c(50, 100, 150)
    m <- outer(eps_grid, dp_grid, Vectorize(function(e, d)
      simulate(make_inp(BASE$P0 + d, input$eta_r, e))$dW))
    cur_i <- which.min(abs(eps_grid - input$eps_s))
    cur_j <- which.min(abs(dp_grid - (input$policy_price - BASE$P0)))
    mx <- max(abs(m), 1e-9)
    rlab <- if (length(eps_grid) == 3) tr(c("하한", "중간", "상한"), c("Lower", "Middle", "Upper")) else tr("기본값", "Default")
    clab <- tr(c("낮은 인상폭", "기준 인상폭", "높은 인상폭"), c("Small increase", "Base increase", "Large increase"))
    tagList(div(class = "mb-2", HTML(status_chip(research("3-1")$status, lang()))), tags$table(class = "sens2",
      tags$caption(class = "visually-hidden", tr("공급탄력성과 인상폭에 따른 사회 전체 후생 변화", "Total welfare change by supply elasticity and increase")),
      tags$thead(tags$tr(tags$th(scope = "col", tr("공급탄력성 \\ 인상폭", "Supply elasticity \\ increase")),
                         lapply(seq_along(dp_grid), function(j)
                           tags$th(scope = "col", clab[j], span(class = "th-sub", paste0("+", dp_grid[j], tr("원/L", " KRW/L"))))))),
      tags$tbody(lapply(seq_along(eps_grid), function(i)
        tags$tr(tags$th(scope = "row", class = "rh", rlab[i], span(class = "th-sub", paste0("ε ", num(eps_grid[i], 2)))),
                lapply(seq_along(dp_grid), function(j)
                  tags$td(class = if (i == cur_i && j == cur_j) "cur",
                          style = sprintf("background: rgba(194,149,47,%.2f)", 0.08 + 0.42 * abs(m[i, j]) / mx),
                          M(m[i, j]))))))))
  })

  # ---- 정책과 시장 ----
  output$structure_tbl <- renderUI({
    lg <- lang()
    r <- research(STRUCTURE_IDS)
    detail <- ifelse(nzchar(r$value), paste(r$value, tr(r$unit, r$unit_en)),
                     ifelse(nzchar(tr(r$note, r$note_en)), tr(r$note, r$note_en), tr("미입력", "Pending")))
    df <- data.frame(item = tr(r$label, r$label_en), detail = detail)
    names(df) <- tr(c("항목", "내용"), c("Item", "Detail"))
    tbl_ui(add_status(df, r$status, lg), "lll")
  })

  output$baseline_tbl <- renderUI({
    lg <- lang(); r <- research(BASELINE_IDS)
    df <- data.frame(item = tr(r$label, r$label_en),
      # 정수는 소수점 없이, 천 톤은 한 자리, 나머지는 두 자리로 보여 준다
      value = mapply(function(x, u) research_fmt(x, if (is.finite(x) && abs(x - round(x)) < 1e-9) 0 else if (u == "천 톤") 1 else 2,
                                                  mark = tr("미입력", "Pending")), research_num(BASELINE_IDS), r$unit),
      unit = tr(r$unit, r$unit_en), period = r$period, source = tr(r$source, r$source_en))
    names(df) <- tr(c("항목", "값", "단위", "시점", "출처"), c("Item", "Value", "Unit", "Period", "Source"))
    tbl_ui(add_status(df, r$status, lg), "lrllll")
  })

  output$m2013_plot <- bindCache(renderPlot({
    dk <- dark(); COL <- plot_col(dk)
    lg <- lang(); m <- MONTHLY_2013
    per <- tr2(lg, c("도입 전 (1-7월)", "도입 후 (8-12월)"), c("Pre-scheme (Jan-Jul)", "Post-scheme (Aug-Dec)"))
    m$기간 <- ifelse(m$month <= 7, per[1], per[2])
    ggplot(m, aes(month, price)) +
      annotate("rect", xmin = 7.5, xmax = 12.6, ymin = -Inf, ymax = Inf, fill = COL$brand100, alpha = 0.8) +
      annotate("segment", x = 0.6, xend = 7.4, y = BASE$P0, yend = BASE$P0, linetype = "dashed", color = COL$muted) +
      annotate("segment", x = 7.6, xend = 12.4, y = BASE$P_policy, yend = BASE$P_policy, linetype = "dashed", color = COL$brand800) +
      geom_line(color = COL$ink, linewidth = 0.8) +
      geom_point(aes(color = 기간), size = 2.8) +
      annotate("text", x = 4, y = BASE$P0 - 18,
               label = paste0("P* ", wonL(BASE$P0, lg, 2), tr2(lg, " (1-7월 평균)", " (Jan-Jul avg.)")),
               family = PLOT_FONT, size = TXT, color = COL$muted) +
      annotate("text", x = 10.3, y = 1010,
               label = paste0(tr2(lg, "연동제 가격\n", "Linked price\n"), wonL(BASE$P_policy, lg, 2), tr2(lg, "\n(8-12월 평균)", "\n(Aug-Dec avg.)")),
               family = PLOT_FONT, size = TXT, color = COL$brand800, lineheight = 1.1) +
      annotate("text", x = 7.4, y = 1080,
               label = tr2(lg, "8월 연동제 적용\n전월 대비 +96.45원/L", "Scheme applied in Aug\n+96.45 KRW/L vs. Jul"),
               family = PLOT_FONT, size = TXT, color = COL$ink, hjust = 1, lineheight = 1.1) +
      annotate("text", x = c(4, 10), y = 1117, label = per, family = PLOT_FONT, size = TXT, fontface = "bold",
               color = c(COL$muted, COL$brand800)) +
      scale_color_manual(values = setNames(c(COL$period_sr, COL$brand800), per), guide = "none") +
      scale_x_continuous(NULL, breaks = 1:12, labels = if (lg == "en") month.abb else paste0(1:12, "월")) +
      scale_y_continuous(NULL, limits = c(940, 1120), labels = function(x) num(x)) +
      theme_plot(dk)
  }, res = 96, alt = reactive(tr("2013년 월별 원유수취가격 선 그래프입니다. 7월 965.10원에서 8월 1,061.55원으로 올랐습니다.",
                                 "Line chart of 2013 monthly farm-gate prices, rising from 965.10 KRW in July to 1,061.55 KRW in August."))), lang(), dark(), cache = PLOT_CACHE)

  # 단위가 다른 두 계열(가격, 생산량)의 '방향'을 비교하는 그래프이므로 2013년 = 100 지수로 한 축에 그린다.
  # 이중 축과 달리 축 눈금을 임의로 맞출 수 없어 정직하다. 절댓값은 '표' 탭에 있다.
  output$trend_plot <- bindCache(renderPlot({
    dk <- dark(); COL <- plot_col(dk); CONCEPT <- plot_concept(dk)
    lg <- lang()
    # 수취가격(농가가 실제 받은 값)과 기본가격(연동제가 정한 값, 연말 음용유)을 함께 그린다
    nm <- tr2(lg, c("수취가격", "기본가격", "생산량"), c("Farm-gate", "Base price", "Output"))
    df <- rbind(data.frame(s = nm[1], year = TREND$year, y = TREND$price / TREND$price[1] * 100),
                data.frame(s = nm[2], year = TREND$year, y = TREND$base / TREND$base[1] * 100),
                data.frame(s = nm[3], year = TREND$year, y = TREND$qty / TREND$qty[1] * 100))
    df$s <- factor(df$s, levels = nm)
    end <- df[df$year == max(df$year), ]
    end$lab <- paste0(end$s, " ", num(end$y))
    ev <- TREND_EVENTS
    # 사건 이름이 서로, 그리고 선과 겹치지 않도록 방향과 높이를 다르게 둔다
    ev_lab <- data.frame(year = ev$year, label = if (lg == "en") TREND_EVENTS_EN else ev$label,
                         hj = c(-0.04, -0.04, 1.04), y = c(127, 122.5, 127))
    cols <- setNames(c(COL$ink, COL$brand800, CONCEPT$farm$line), nm)
    ggplot(df, aes(year, y, color = s, linetype = s)) +
      geom_hline(yintercept = 100, color = COL$line_strong, linewidth = 0.5) +
      geom_vline(data = ev, aes(xintercept = year), linetype = "dashed", color = COL$muted) +
      geom_text(data = ev_lab, aes(x = year, y = y, label = label, hjust = hj), inherit.aes = FALSE,
                family = PLOT_FONT, size = 3.3, color = COL$sub) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 1.8) +
      geom_text(data = end, aes(label = lab), hjust = -0.12, family = PLOT_FONT, fontface = "bold", size = TXT, show.legend = FALSE) +
      scale_color_manual(values = cols, guide = "none") +
      scale_linetype_manual(values = setNames(c("solid", "22", "solid"), nm), guide = "none") +
      scale_x_continuous(NULL, breaks = TREND$year, labels = paste0("'", substr(TREND$year, 3, 4)),
                         expand = expansion(add = c(0.4, 4.9))) +
      scale_y_continuous(tr2(lg, "지수 (2013년 = 100)", "Index (2013 = 100)"), limits = c(88, 128), breaks = seq(90, 125, 5)) +
      theme_plot(dk)
  }, res = 96, alt = reactive(tr("2013년을 100으로 둔 수취가격, 기본가격, 생산량 지수. 2025년 수취가격은 122, 기본가격은 115, 생산량은 93입니다.",
                                 "Index of farm-gate price, base price and output with 2013 = 100. In 2025 they are 122, 115 and 93."))), lang(), dark(), cache = PLOT_CACHE)
  output$trend_tbl <- renderTable({
    lg <- lang()
    ev <- setNames(if (lg == "en") TREND_EVENTS_EN else TREND_EVENTS$label, TREND_EVENTS$year)
    df <- data.frame(a = as.character(TREND$year), b = num(TREND$price, 2), e = num(TREND$base), c = num(TREND$qty, 1),
                     d = ifelse(as.character(TREND$year) %in% names(ev), ev[as.character(TREND$year)], ""))
    names(df) <- tr(c("연도", "원유수취가격 (원/L)", "기본가격, 연말 (원/L)", "생산량 (천 톤)", "정책 변경"),
                    c("Year", "Farm-gate price (KRW/L)", "Base price, year-end (KRW/L)", "Production (kt)", "Policy change"))
    df
  }, hover = TRUE, width = "100%", align = "lrrrl")

  # ---- 방법론 ----
  output$valid_tbl <- renderTable({
    v <- run_validation(VALIDATION_CASE)
    v$기대값 <- num(v$기대값); v$앱 <- num(v$앱)
    if (lang() == "en") { v$항목 <- VALIDATION_ITEMS_EN; names(v) <- c("Item", "Expected", "App", "Match") }
    v
  }, width = "100%", hover = TRUE, align = "lrrc")
  output$check_tbl <- renderTable({
    r <- res(); a <- integrate_dW(r)
    df <- data.frame(a = tr(c("면적 공식 ΔCS + ΔPS − G", "곡선 아래 적분", "차이"),
                            c("Area formulas ΔCS + ΔPS − G", "Integration under the curves", "Difference")),
                     b = c(num(r$dW, 1), num(a, 1), num(a - r$dW, 2)))
    names(df) <- c(tr("방법", "Method"), "ΔW")
    df
  }, width = "100%", hover = TRUE, align = "lr")
  output$source_tbl <- renderUI({
    lg <- lang(); r <- RESEARCH
    counts <- table(factor(r$status, levels = RESEARCH_STATES))
    df <- data.frame(id = r$id, label = tr(r$label, r$label_en),
      value = ifelse(nzchar(r$value), r$value, "–"), unit = tr(r$unit, r$unit_en),
      period = r$period, stage = tr(r$stage, r$stage_en),
      source = ifelse(nzchar(r$url) & grepl("^https?://", r$url),
        sprintf('<a href="%s" target="_blank" rel="noopener noreferrer">%s</a>',
                htmltools::htmlEscape(r$url, attribute = TRUE), htmltools::htmlEscape(tr(r$source, r$source_en))),
        htmltools::htmlEscape(tr(r$source, r$source_en))),
      accessed = r$accessed, note = tr(r$note, r$note_en))
    names(df) <- tr(c("번호", "자료", "값", "단위", "시점", "시장 단계", "출처", "조회일", "비고"),
                    c("ID", "Data", "Value", "Unit", "Period", "Market stage", "Source", "Accessed", "Note"))
    tagList(div(class = "mb-2", lapply(names(counts), function(st)
      span(class = "me-2", HTML(status_chip(st, lg)), paste0(" ", counts[[st]])))),
      tbl_ui(add_status(df, r$status, lg), "llllllllll", html_cols = tr("출처", "Source")))
  })
  output$elast_tbl <- renderUI({
    lg <- lang(); r <- research(ELAST_IDS)
    df <- data.frame(symbol = tr(r$label, r$label_en),
       sr = num(elast_values(), 2), lr = num(elast_values("long"), 2),
       range = elasticity_ranges(),
       source = ifelse(nzchar(tr(r$source, r$source_en)), tr(r$source, r$source_en), tr("미입력", "Pending")),
       note = tr(r$note, r$note_en),
       level = tr(r$stage, r$stage_en))
    names(df) <- tr(c("기호", "단기", "장기", "등록 범위", "출처", "비고", "시장 수준"),
                    c("Symbol", "Short run", "Long run", "Recorded range", "Source", "Note", "Market level"))
    tbl_ui(add_status(df, elast_status(), lg), "lrrrllll")
  })
}

shinyApp(ui, server, enableBookmarking = "url")
