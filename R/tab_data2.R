# =====================================================================
# R/tab_data2.R  |  Data 2 tab: Night light images (Seoul, 2018-2023)
# =====================================================================
# 구성
#   Step 0  Context   : Project 1 피드백 반영, 야간 조도의 의미 정의
#   Step 1  EDA       : 사진 보기 (구별 갤러리)
#   Step 2  EDA       : 사진을 숫자로 요약 (점 그림, 순위 표, 순위 선 그래프)
#   Step 3  EDA       : 625픽셀 전체로 구 묶기 (군집화 나무, silhouette)
#   Step 4: Convert pixel brightness to PCA scores and choose candidate K values
#   Step 5: Evaluate the image scores against M1, the final Data 1 model
#
# 파일 순서
#   A 데이터 읽기 / B CSS와 JS / C 도우미 함수 / E UI / F server
#
# 데이터 (data/ 폴더, zip에는 넣지 않음)
#   night_light_precomputed.rds : 무거운 계산 결과 (prep_data2_precompute.R이 만듦)
#   night_light_features.csv    : 구-연도별 특성 (poly_median 열 포함)
#   rds의 재료는 night_light_meta.csv, night_light_X.csv, night_light_features.csv
#
# 팀 규칙
#   - data2_ui / data2_server 이름과 첫 줄은 템플릿과 같게 둔다
#   - UI id는 모두 ns("...")로 감싸고, server의 output$...에는 ns()를 쓰지 않는다
#   - 데이터는 파일 맨 위에서 한 번만 읽고, 무거운 계산은 앱 밖(prep 스크립트)에서 미리 한다
#   - 새 패키지는 ggplot2뿐이다 (scales는 ggplot2와 함께 설치됨). 디자인은 CSS로만 만든다
#   - 전역 이름 충돌을 막으려고 함수와 변수는 모두 d2_ 로 시작한다
#   - Step 4 uses s4_ input/output IDs and d2_s4_ global variables.
#   - 화면(UI)은 회색 톤, 그림 안의 데이터 색은 회색을 쓰지 않는다
# =====================================================================

library(shiny)
library(ggplot2)

# ---------------------------------------------------------------------
# A. 데이터 읽기: 앱 시작 때 한 번만 실행된다
#    무거운 계산(긴 표, 군집화, silhouette)은 prep_data2_precompute.R에서 미리 하고 결과만 읽는다
# ---------------------------------------------------------------------
# 미리 계산한 결과 읽기 (파일이 없으면 안내 문구와 함께 멈춘다)
d2_pre_file <- "data/night_light_precomputed.rds"
stopifnot("night_light_precomputed.rds is missing. Run prep_data2_precompute.R once." =
            file.exists(d2_pre_file))
d2_pre <- readRDS(d2_pre_file)

# Step 2용 구-연도별 특성 (150행이라 가벼워서 CSV에서 바로 읽는다)
d2_feat <- read.csv("data/night_light_features.csv",
                    colClasses = c(SIG_CD = "character"),
                    fileEncoding = "UTF-8-BOM")
# poly_median 열이 없으면 전처리(prep_data2.R)를 다시 실행하라고 알려 준다
stopifnot("poly_median is missing in night_light_features.csv. Run prep_data2.R again." =
            all(c("poly_mean", "poly_median", "poly_max", "poly_sd") %in% names(d2_feat)))

# 미리 계산한 값을 꺼낸다. 이름은 기존 코드와 같게 유지하므로 아래 UI와 server는 그대로 쓴다
# 이미지 메타데이터와 이미지 크기 (한 변 25픽셀, 이미지당 625픽셀, 이미지 150장)
d2_meta          <- d2_pre$meta
# 구 코드, 구 이름, 연도, 평균 밝기를 연결한 표 (Step 4 호환용, 이 파일에서는 직접 쓰지 않음)
d2_s3_meta       <- d2_pre$s3_meta
d2_win           <- d2_pre$win
d2_npix          <- d2_pre$npix
d2_nimg          <- d2_pre$nimg
# Step 1 갤러리용: 색 상한(전체 픽셀의 99% 지점)과 긴 표(150장 x 625픽셀 = 93,750행)
d2_cap           <- d2_pre$cap
d2_long          <- d2_pre$long
# 연도와 구 목록 (radio, select 선택지에 사용)
d2_years         <- sort(unique(d2_meta$year))
d2_dist          <- sort(unique(d2_meta$district_en))
# Step 3용 군집화 결과: k 목록, 나무, k별 묶음, silhouette 표, 최고 점수 k
d2_s3_k_values   <- d2_pre$s3_k_values
d2_s3_tree       <- d2_pre$s3_tree
d2_s3_details    <- d2_pre$s3_details
d2_s3_silhouette <- d2_pre$s3_silhouette
d2_s3_best_k     <- d2_pre$s3_best_k

# ---------------------------------------------------------------------
# Step 4 reads one optional cache. Steps 0-3 can run without it.
d2_s4_path <- "data/night_light_pca.rds"
d2_s4_cache <- if (file.exists(d2_s4_path)) readRDS(d2_s4_path) else NULL
d2_s4_has_curve <- !is.null(d2_s4_cache$variance_curve) &&
  identical(as.integer(d2_s4_cache$candidate_k), c(0L, 1L, 3L, 9L, 14L)) &&
  ncol(d2_s4_cache$loadings) >= 14L
d2_s4_eval_path <- "data/night_light_rf_validation.rds"
d2_s4_eval <- if (file.exists(d2_s4_eval_path)) readRDS(d2_s4_eval_path) else NULL
if ("Model" %in% names(d2_s4_eval)) {
  exploratory <- startsWith(as.character(d2_s4_eval$Model), "M1 + pixel mean")
  d2_s4_eval <- d2_s4_eval[!(exploratory %in% TRUE), , drop = FALSE]
}
d2_s4_forecast_path <- "data/forecast_results.rds"
d2_s4_baseline <- if (is.null(d2_s4_eval) && file.exists(d2_s4_forecast_path)) {
  subset(readRDS(d2_s4_forecast_path)$error_summary, model == "M1" & period == "전체")$MAE
}

# B. CSS와 JS: 회색 톤 대시보드 디자인 (모든 클래스는 .d2- 로 시작)
# ---------------------------------------------------------------------
d2_css <- "
.d2-root { --bg:#f3f4f6; --card:#ffffff; --line:#e5e7eb; --ink:#111827;
           --muted:#6b7280; --soft:#f9fafb; --dark:#1f2937; --mid:#374151;
           background: var(--bg); color: var(--ink); border-radius: 16px;
           padding: 20px; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI',
           'Pretendard', 'Apple SD Gothic Neo', 'Malgun Gothic', Roboto, sans-serif;
           line-height: 1.5; }
html { scroll-behavior: smooth; }

/* ---------- 소개 띠 (hero, 맨 위) ---------- */
.d2-hero { background: linear-gradient(135deg, #111827 0%, #374151 100%);
           color: #fff; border-radius: 16px; padding: 28px 32px; margin-bottom: 20px; }
.d2-hero-eyebrow { font-size: 12px; letter-spacing: .14em; color: #9ca3af;
                   font-weight: 600; }
.d2-hero h1 { margin: 4px 0 6px; font-size: 32px; font-weight: 700; color: #fff; }
.d2-hero p  { margin: 0 0 20px; color: #d1d5db; max-width: 640px; }
.d2-kpis { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; }
.d2-kpi  { background: rgba(255,255,255,.08); border: 1px solid rgba(255,255,255,.12);
           border-radius: 12px; padding: 12px 16px; }
.d2-kpi-l { font-size: 12px; color: #9ca3af; }
.d2-kpi-v { font-size: 26px; font-weight: 700; line-height: 1.2; }

/* ---------- 왼쪽 단계 목록 (스크롤해도 따라옴) ---------- */
.d2-layout { display: flex; gap: 20px; align-items: flex-start; }
.d2-rail   { position: sticky; top: 72px; width: 200px; flex: none;
             background: var(--card); border: 1px solid var(--line);
             border-radius: 14px; padding: 10px; }
.d2-rail-title { font-size: 11px; letter-spacing: .1em; color: var(--muted);
                 font-weight: 700; padding: 6px 10px; }
.d2-rail a { display: flex; align-items: center; gap: 10px; padding: 8px 10px;
             border-radius: 8px; color: var(--mid); text-decoration: none;
             font-size: 14px; }
.d2-rail a:hover { background: var(--soft); }
.d2-rail a .n { width: 22px; height: 22px; border-radius: 50%; flex: none;
                background: var(--line); color: var(--mid); font-size: 12px;
                font-weight: 700; display: grid; place-items: center; }
.d2-rail a.active { background: #f3f4f6; color: var(--ink); font-weight: 600; }
.d2-rail a.active .n { background: var(--ink); color: #fff; }
.d2-main { flex: 1; min-width: 0; }

/* ---------- 단계 제목 ---------- */
.d2-step { margin-bottom: 36px; scroll-margin-top: 72px; }
.d2-eyebrow { display: flex; align-items: center; gap: 8px; margin-bottom: 4px; }
.d2-num  { font-size: 12px; font-weight: 700; letter-spacing: .1em; color: var(--muted); }
.d2-tag  { font-size: 11px; font-weight: 600; color: var(--mid); background: #e5e7eb;
           border-radius: 999px; padding: 2px 9px; }
.d2-h    { margin: 0 0 6px; font-size: 24px; font-weight: 700; color: var(--ink); }
.d2-lede { color: var(--muted); margin: 0 0 14px; max-width: 760px; }

/* ---------- 카드와 작은 부품 ---------- */
/* .d2-quote, .d2-pill, .d2-badge, .d2-flow, .d2-metric-v, .d2-muted 는 현재 화면에서 쓰지 않는 예비 스타일 */
.d2-panel { background: var(--card); border: 1px solid var(--line); border-radius: 14px;
            padding: 18px 20px; box-shadow: 0 1px 2px rgba(17,24,39,.04); margin-bottom: 14px; }
.d2-panel h4 { margin: 0 0 8px; font-size: 16px; font-weight: 700; }
.d2-two   { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; }
.d2-quote { background: var(--card); border: 1px solid var(--line);
            border-left: 5px solid var(--dark); border-radius: 14px;
            padding: 18px 22px; margin-bottom: 14px; }
.d2-quote-l { font-size: 11px; letter-spacing: .1em; color: var(--muted); font-weight: 700; }
.d2-quote p { font-size: 18px; font-weight: 600; margin: 4px 0 12px; }
.d2-pill { display: inline-block; background: #f3f4f6; border: 1px solid var(--line);
           border-radius: 999px; padding: 4px 12px; margin: 0 6px 6px 0;
           font-size: 13px; color: var(--mid); font-weight: 600; }
.d2-badge { display: inline-block; font-size: 11px; font-weight: 700; border-radius: 6px;
            padding: 2px 8px; margin-bottom: 6px; background: var(--dark); color: #fff; }
.d2-badge.alt { background: #e5e7eb; color: var(--mid); }
.d2-flow  { display: flex; flex-wrap: wrap; align-items: stretch; gap: 8px; }
.d2-flow .it { flex: 1; min-width: 150px; background: var(--soft); border: 1px solid var(--line);
               border-radius: 10px; padding: 10px 12px; font-size: 13px; }
.d2-flow .it b { display: block; font-size: 12px; color: var(--muted); }
.d2-fact  { display: inline-block; background: #fff; border: 1px solid var(--line);
            border-radius: 10px; padding: 6px 12px; margin: 0 8px 8px 0; font-size: 13px; }
.d2-muted { color: var(--muted); }
.d2-note  { color: var(--muted); font-size: 13px; }
.d2-soon  { border: 2px dashed #d1d5db; border-radius: 14px; padding: 22px;
            color: #9ca3af; text-align: center; background: transparent; }

/* ---------- Step 0: 지적받은 점(왼쪽) -> 우리의 해결(오른쪽) ---------- */
.d2-fb { display: grid; grid-template-columns: 1fr 24px 1fr; gap: 10px 8px;
         align-items: stretch; margin-top: 12px; }
.d2-fb-h { font-size: 11px; letter-spacing: .1em; font-weight: 700; color: var(--muted); }
.d2-fb-l, .d2-fb-r { border-radius: 10px; padding: 12px 14px; font-size: 14px; }
.d2-fb-l { background: var(--soft); border: 1px solid var(--line);
           border-left: 4px solid #9ca3af; }
.d2-fb-r { background: #fff; border: 1px solid var(--line);
           border-left: 4px solid var(--dark); }
.d2-fb-r b { display: block; margin-bottom: 2px; }
.d2-fb-arrow { display: grid; place-items: center; color: #9ca3af; font-size: 18px; }

/* ---------- 필터 줄 (카드 위쪽) ---------- */
.d2-toolbar { display: flex; flex-wrap: wrap; gap: 14px 28px; align-items: flex-end;
              padding-bottom: 14px; margin-bottom: 14px; border-bottom: 1px solid var(--line); }
.d2-toolbar .form-group { margin: 0; }
.d2-toolbar .control-label, .d2-toolbar .d2-cap {
  display: block; font-size: 11px; font-weight: 700; letter-spacing: .06em;
  text-transform: uppercase; color: var(--muted); margin-bottom: 6px; }
.d2-metric-v { font-size: 26px; font-weight: 700; line-height: 1.1; }
.d2-grow { flex: 1; }

/* 하나만 고르는 선택(radio): 회색 트랙 위의 구간 버튼. Step 1 연도, Step 3 k */
.d2-seg .shiny-options-group { display: inline-flex; background: #e5e7eb;
                               padding: 3px; border-radius: 10px; }
.d2-seg .radio-inline { margin: 0 !important; padding: 0 !important; }
.d2-seg .radio-inline input { position: absolute; opacity: 0; pointer-events: none; }
.d2-seg .radio-inline span { display: inline-block; padding: 5px 13px; border-radius: 8px;
                             font-size: 13px; font-weight: 600; color: var(--muted);
                             cursor: pointer; }
.d2-seg .radio-inline input:checked + span { background: #fff; color: var(--ink);
                                             box-shadow: 0 1px 3px rgba(0,0,0,.15); }

/* 여러 개 고르는 둥근 버튼(체크박스): Step 2 연도, Step 1 색 범위 */
.d2-chips .checkbox, .d2-chips .checkbox-inline { display: inline-block;
                       margin: 0 8px 0 0 !important; padding: 0 !important; }
.d2-chips .checkbox label { padding: 0 !important; min-height: 0; }
.d2-chips input[type=checkbox] { position: absolute; opacity: 0; margin: 0 !important;
                                 pointer-events: none; }
.d2-chips .checkbox span, .d2-chips .checkbox-inline span {
  display: inline-block; padding: 6px 14px; border-radius: 999px;
  border: 1px solid #d1d5db; background: #fff; color: var(--mid);
  font-size: 13px; font-weight: 600; cursor: pointer; }
.d2-chips input:checked + span { background: var(--dark); border-color: var(--dark);
                                 color: #fff; }

/* ---------- Insight card: 2 x 2 ---------- */
.d2-insight { margin-top: 14px; background: var(--soft); border: 1px solid var(--line);
              border-radius: 12px; padding: 14px; }
.d2-insight-t { font-size: 11px; letter-spacing: .1em; font-weight: 700; color: var(--muted);
                margin-bottom: 10px; }
.d2-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 10px; }
.d2-cell { background: #fff; border: 1px solid var(--line); border-top: 3px solid var(--dark);
           border-radius: 10px; padding: 10px 14px; font-size: 14px; }
.d2-cell-h { font-size: 12px; font-weight: 700; color: var(--mid); margin-bottom: 3px;
             display: flex; align-items: center; }
.d2-cn { display: inline-grid; place-items: center; width: 18px; height: 18px;
         border-radius: 50%; background: var(--dark); color: #fff; font-size: 11px;
         font-weight: 700; margin-right: 6px; flex: none; }
.d2-cell .blank { color: #9ca3af; font-style: italic; }

.d2-caption { margin: 10px 0 0; line-height: 1.55; }
.d2-year-hint { margin-left: 5px; color: var(--muted); font-size: 11px;
                font-weight: 400; text-transform: none; letter-spacing: normal; }

/* ---------- 그림 위에 뜨는 hover 설명창 ---------- */
.d2-plotbox { position: relative; }
.d2-tip { position: absolute; z-index: 100; pointer-events: none; white-space: nowrap;
          background: #111827; color: #f9fafb; border-radius: 8px; padding: 7px 11px;
          font-size: 12px; line-height: 1.45; box-shadow: 0 6px 16px rgba(0,0,0,.25); }
.d2-tip .m { color: #9ca3af; }

/* ---------- Step 2: 순위 표(왼쪽, 내용만큼만) + 점 그림(오른쪽, 남는 폭 전부) ---------- */
.d2-split { display: grid; grid-template-columns: max-content minmax(0, 1fr);
            gap: 16px; align-items: start; }
.d2-tbl { max-height: 480px; overflow: auto; border: 1px solid var(--line);
          border-radius: 10px; }
.d2-tbl table { width: auto; margin: 0; font-size: 11px; }
.d2-tbl th, .d2-tbl td { padding: 2px 5px !important; text-align: center;
                         white-space: nowrap; }

/* ---------- Step 3: silhouette 표(왼쪽) + 군집화 나무(오른쪽), 2 : 3 비율 ---------- */
.d2-chart-pair { grid-template-columns: minmax(0, 2fr) minmax(0, 3fr); }
.d2-chart-pair .d2-tbl th, .d2-chart-pair .d2-tbl td { white-space: normal; }
/* Step 3 왼쪽 표: 상자와 표가 칸 너비를 꽉 채우도록 */
.d2-chart-pair .d2-tbl { max-height: none; overflow: visible; width: 100%; }
.d2-chart-pair .d2-tbl .shiny-html-output { width: 100%; }
.d2-chart-pair .d2-tbl table { width: 100% !important; margin: 0 !important; }
/* 표 머리글 고정 (Step 2, Step 3 공통) */
.d2-tbl th { position: sticky; top: 0; background: #f3f4f6; }
/* Step 4 점수 표: 상자가 표 내용에 맞게 줄어들고, 열 간격은 고르게 */
.d2-tbl-full { width: fit-content; max-width: 100%; min-width: 260px; }
.d2-tbl-full table { width: 100% !important; margin: 0 !important; font-size: 13px; }
.d2-tbl-full th, .d2-tbl-full td { padding: 6px 24px !important; text-align: center !important; }
/* Step 4: 그림과 표를 한 쌍으로 묶어 가운데에 놓는다. 좁은 화면에서는 위아래로 쌓인다 */
.d2-center-pair { display: flex; flex-wrap: wrap; justify-content: center; align-items: flex-start; gap: 48px; }

/* ---------- Step 3: 군집 묶음 목록 ---------- */
.d2-groups { margin-top: 10px; font-size: 13px; color: var(--mid); }
.d2-groups div { margin-bottom: 6px; }
.d2-groups b { color: var(--ink); }


/* ---------- 표와 버튼 공통 ---------- */
.d2-root table { font-size: 13px; }
.d2-root .btn-default { border-radius: 8px; border: 1px solid #d1d5db; background: #fff;
                        color: var(--mid); font-weight: 600; }

.d2-eval-table table { width: 100%; border-collapse: collapse; }
.d2-eval-table th, .d2-eval-table td { padding: 8px 10px !important; text-align: right; }
.d2-eval-table th:first-child, .d2-eval-table td:first-child { text-align: left; }
.d2-eval-table tr.d2-selected td { background: #ecf5f1; font-weight: 700; }
.d2-eval-table tr.d2-selected td:first-child { box-shadow: inset 3px 0 #296950; }
.d2-picked { display: block; color: #285944; font-size: 11px; }

/* ---------- 좁은 화면 ---------- */
@media (max-width: 980px) {
  .d2-rail { display: none; }
  .d2-kpis, .d2-two, .d2-grid, .d2-split { grid-template-columns: 1fr; }
  .d2-fb { grid-template-columns: 1fr; }
  .d2-fb-arrow { display: none; }
}
"

# 스크롤 위치에 따라 왼쪽 단계 목록에서 현재 단계를 강조한다 (IntersectionObserver)
d2_js <- "
(function () {
  var links = Array.prototype.slice.call(document.querySelectorAll('.d2-rail a'));
  var secs  = document.querySelectorAll('.d2-step');
  if (!('IntersectionObserver' in window) || !links.length) return;
  var io = new IntersectionObserver(function (entries) {
    entries.forEach(function (e) {
      if (!e.isIntersecting) return;
      links.forEach(function (a) {
        a.classList.toggle('active', a.getAttribute('href') === '#' + e.target.id);
      });
    });
  }, { rootMargin: '-30% 0px -60% 0px' });
  secs.forEach(function (s) { io.observe(s); });
})();
"

# ---------------------------------------------------------------------
# C. 그림 테마와 도우미 함수
# ---------------------------------------------------------------------
# 그림 테마: 카드와 같은 흰 배경, 글자만 회색. 데이터 색은 건드리지 않는다
d2_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.grid      = element_blank(),
          strip.text      = element_text(size = 9, face = "bold", colour = "#374151"),
          axis.text       = element_text(colour = "#6b7280"),
          axis.title      = element_text(colour = "#6b7280"),
          plot.title      = element_text(face = "bold", colour = "#111827"),
          legend.title    = element_text(colour = "#6b7280"))
}

# Step 1 이미지 색: magma (어두운 곳 검정 -> 밝은 곳 노랑). 회색 계열을 쓰지 않는다
d2_fill <- function(limits, name) {
  scale_fill_viridis_c(option = "magma", limits = limits,
                       oob = scales::squish, name = name)
}

# 단계 제목 블록: 번호, 분류 태그(Context / EDA / Analysis), 제목, 한 줄 설명 + 내용(...)
d2_section <- function(id, num, tag, title, ..., lede = NULL) {
  div(class = "d2-step", id = id,
      div(class = "d2-eyebrow",
          span(class = "d2-num", paste("STEP", num)),
          span(class = "d2-tag", tag)),
      h3(class = "d2-h", title),
      if (!is.null(lede)) p(class = "d2-lede", lede),
      ...)
}

d2_panel   <- function(...) div(class = "d2-panel", ...)
d2_toolbar <- function(...) div(class = "d2-toolbar", ...)

# 소개 띠(hero)의 요약 숫자 한 칸
d2_kpi <- function(label, value) {
  div(class = "d2-kpi",
      div(class = "d2-kpi-l", label),
      div(class = "d2-kpi-v", value))
}

# Findings: observations, interpretation, next question and optional reading guide
#  - 인터랙티브 그림 바로 아래에 둔다
#  - "[Fill in"으로 시작하는 문장은 연한 기울임체로 보여 준다
#  - 문장이 여러 개인 칸(문자 벡터)은 목록으로 보여 준다
d2_insight_card <- function(look, see, learned, next_q, next_label = "Next question") {
  one <- function(s) {
    if (isTRUE(grepl("^\\[Fill in", s))) span(class = "blank", s) else s
  }
  content <- function(body) {
    if (length(body) > 1) tags$ul(lapply(body, function(s) tags$li(one(s))))
    else if (length(body) == 1) span(one(body))
  }
  div(class = "bp-findings",
      div(class = "bp-findings-grid",
          div(class = "bp-finding", h4("What we see"), content(see)),
          div(class = "bp-finding bp-finding-meaning", h4("What we learned"), content(learned))),
      div(class = "bp-finding-next", tags$strong(next_label), div(content(next_q))),
      tags$details(class = "bp-reading-note",
                   tags$summary("Look at · How to read the chart"), div(content(look))))
}

# Step 0: 지적받은 점(왼쪽) 한 줄 + 우리의 해결(오른쪽) 한 줄
d2_fb_row <- function(problem, solution_title, solution) {
  tagList(
    div(class = "d2-fb-l", problem),
    div(class = "d2-fb-arrow", "→"),
    div(class = "d2-fb-r", tags$b(solution_title), solution))
}

# hover 설명창: 그림 왼쪽 위 기준 좌표(coords_css)에서 조금 떨어진 곳에 띄운다
d2_tip <- function(hover, html) {
  div(class = "d2-tip",
      style = sprintf("left:%dpx; top:%dpx;",
                      round(hover$coords_css$x) + 14,
                      round(hover$coords_css$y) + 14),
      HTML(html))
}

# hover 옵션: throttle은 마우스가 움직이는 동안에도 40ms마다 갱신, nullOutside는 그림 밖에서 NULL
d2_hover <- function(id) hoverOpts(id, delay = 40, delayType = "throttle", nullOutside = TRUE)

# Step 2 특성: 화면에 보이는 이름 = 데이터 열 이름
d2_feat_choices <- c("Average"         = "poly_mean",
                     "Median"          = "poly_median",
                     "Brightest pixel" = "poly_max",
                     "Spread"          = "poly_sd")

# Step 2 특성 설명 (select 옆 "What it means"에 표시)
d2_feat_desc <- c(
  poly_mean   = "How active the whole district is.",
  poly_median = "The usual brightness.",
  poly_max    = "How strong the busiest spot is.",
  poly_sd     = "How uneven the activity is."
)


# Step 2 표의 마지막 열 이름과 순위 선 그래프의 x축 이름에 쓰는 짧은 이름
d2_feat_short <- c(poly_mean = "Average", poly_median = "Median",
                   poly_max = "Brightest", poly_sd = "Spread")

# ---------------------------------------------------------------------
# D. Insight 문구 (화면에 보이는 영어 문구)
#    "[Fill in ..."으로 시작하는 문장은 그림을 보고 직접 채운다
# ---------------------------------------------------------------------
# 빈칸 안내 문구 (예비용, 현재 코드에서는 직접 쓰지 않음)
d2_blank <- "[Fill in after viewing the plot]"

d2_txt <- list(
  # Step 1: 사진 보기
  s1 = list(
    look    = "Find where the brightest and the darkest tiles are. Check if the bright part is at the center of the tile or spreads to the edge. See what changes when the color range changes.",
    see     = c("With the same color range for all districts, Jung-gu, Yongsan-gu and Seongdong-gu look the brightest.",
                "With each district's own range, only a few pixels are very bright inside districts such as Jung-gu, Jongno-gu, Yongsan-gu, Dongdaemun-gu, Seongbuk-gu and Seongdong-gu."),
    learned = c("Average brightness alone cannot fully describe a district's night light pattern.",
                "The location and concentration of bright areas also differ between districts.",
                "Night light should be considered not only as an average value but also through measures that capture the intensity and distribution of bright areas."),
    next_q  = "Average brightness alone may not be enough. How about other statistical measures?"
  ),
  # Step 2: 사진을 숫자로
  s2 = list(
    look    = "See where each district is on the axis (check the rank). See if the dots of a district are close together or spread out. Compare the average and the median. In the rank lines, find districts whose line moves a lot between features.",
    see     = c("Ordered by average brightness, Jung-gu is the highest and Dobong-gu is the lowest.",
                "Ordered by median, Jung-gu is the highest and Gangbuk-gu is the lowest.",
                "Ordered by the brightest pixel, Jung-gu is the highest and Dobong-gu is the lowest.",
                "Ordered by spread, Jung-gu is still the highest and Dongdaemun-gu is the lowest."),
    learned = c("Jung-gu is first in all features, and the lowest ranks change with the feature. The top is stable and the bottom is unstable.",
                "A district with high overall brightness does not necessarily have the brightest individual areas or the greatest variation.",
                "Average, median, maximum brightness, and spread provide different information. These summary measures should be considered when choosing how to represent night light in the forecast model."),
    next_q  = "Summary statistics describe different aspects of brightness. Can districts with similar spatial patterns be represented by cluster labels?"
  ),
  # Step 3: 군집화 (Insight 카드는 server에서 이 문구로 만든다)
  s3_silhouette = list(
    look    = "Look at which districts join first (low on the tree) and how tall the last joins are. Compare the mean silhouette scores and group sizes for k = 2 to 6.",
    see     = c("The 25 districts of Seoul are divided into 6 clusters, with Group 2 being the largest (10 districts).",
                "Jongno-gu and Seongbuk-gu each form an individual cluster.",
                "The highest silhouette score is at k = 2 (0.1307), indicating that it has the best clustering performance among the tested options."),
    learned = c("Districts with similar overall brightness do not always have similar spatial patterns.",
                "The low silhouette scores suggest that the tested clusterings provide only weak separation between districts."),
    next_q  = "Cluster labels alone may not capture enough image information. Can we use PCA to preserve the main patterns in fewer variables?"
  )
)


# ---------------------------------------------------------------------
# E. UI  (첫 줄은 팀 템플릿과 같아야 한다)
# ---------------------------------------------------------------------
data2_ui <- function(id) {
  ns <- NS(id)
  
  # 왼쪽 단계 목록 링크: key는 각 단계 div의 id(ns("s0") 등)와 같아야 한다
  nav_link <- function(key, num, label, active = FALSE) {
    tags$a(href = paste0("#", ns(key)), class = if (active) "active",
           span(class = "n", num), label)
  }
  
  tagList(
    tags$style(HTML(d2_css)),
    
    div(class = "d2-root",
        
        # ---------- 소개 띠 (hero) ----------
        div(class = "d2-hero",
            h1("Night Light Images"),
            p("Can night-light image features improve the Data 1 forecast model?"),
            div(class = "d2-kpis",
                d2_kpi("Images", d2_nimg),
                d2_kpi("Districts", length(d2_dist)),
                d2_kpi("Pixels per image", d2_npix),
                d2_kpi("Years", paste(min(d2_years), max(d2_years), sep = "–")))),
        
        div(class = "d2-layout",
            
            # ---------- 왼쪽 단계 목록 ----------
            div(class = "d2-rail",
                div(class = "d2-rail-title", "STEPS"),
                nav_link("s0", 0, "Research question", active = TRUE),
                nav_link("s1", 1, "Look at photos"),
                nav_link("s2", 2, "Image features"),
                nav_link("s3", 3, "Groups of districts"),
                nav_link("s4", 4, "From pixels to scores"),
                nav_link("s5", 5, "Model comparison")),
            
            div(class = "d2-main",
                
                # ================= Step 0. Reflection of Project 1 feedback =================
                d2_section(ns("s0"), 0, "Context", "Can night light improve M1?",
                           lede = "Data 1 found that M1, using past parcel volume and calendar information, gave the lowest forecast error. Now we test whether district-level night-light patterns add useful information.",
                           d2_panel(
                             div(class = "bp-context-row",
                                 div(class = "bp-context-item",
                                     h4("Why night light?"),
                                     p("As a proxy for urban activity, night light may capture differences between districts not represented by parcel history and calendar variables. It is not direct evidence of logistics infrastructure.")),
                                 div(class = "bp-context-item",
                                     h4("What we test"),
                                     p("Explore different ways to represent the images, then add night-light PCA scores to M1 and compare out-of-sample MAE."))),
                             div(class = "bp-image-flow d2-research-flow",
                                 div(tags$b("Explore"), p("Images and brightness patterns")),
                                 span(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                                 div(tags$b("Represent"), p("Summary statistics and clusters")),
                                 span(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                                 div(tags$b("Compress"), p("PCA scores")),
                                 span(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                                 div(tags$b("Evaluate"), p("M1 vs M1 + PCA"))))
                ),

                # ================= Step 1. Look at the photos first =================
                d2_section(ns("s1"), 1, "EDA", "District image gallery",
                           lede = "Look for differences in overall brightness and spatial patterns before choosing image features.",
                           
                           d2_panel(
                             div(class = "d2-gallery-workbench",
                                 div(class = "d2-gallery-controls",
                                     div(class = "d2-seg",
                                         radioButtons(ns("s1_year"), "Year",
                                                      choices = d2_years, selected = max(d2_years),
                                                      inline = TRUE)),
                                     div(class = "d2-gallery-scale",
                                         div(class = "d2-cap", "Color range"),
                                         div(class = "d2-chips",
                                             checkboxInput(ns("s1_same"), "Same for all districts", value = TRUE),
                                             checkboxInput(ns("s1_own"), "Each district's own", value = FALSE)))),
                                 p(class = "d2-gallery-note", "Same range compares brightness across districts; own range highlights patterns within each district."),
                                 div(class = "d2-gallery-plot",
                                     plotOutput(ns("s1_gallery"), height = "820px"))),

                             d2_insight_card(d2_txt$s1$look, d2_txt$s1$see,
                                             d2_txt$s1$learned, d2_txt$s1$next_q))
                ),
                
                # ================= Step 2. Turn each photo into a few numbers =================
                d2_section(ns("s2"), 2, "EDA", "Compare image features",
                           lede = "Compare summary statistics to understand which aspects of night-light patterns each feature captures or misses.",
                           
                           d2_panel(
                             d2_toolbar(
                               selectInput(ns("s2_feature"), "Feature",
                                           choices = d2_feat_choices, selected = "poly_mean",
                                           width = "260px"),
                               # 연도는 여러 개 선택 가능 (점 그림, 순위 표, 순위 선 그래프가 같이 바뀐다)
                               div(class = "d2-chips",
                                   checkboxGroupInput(ns("s2_years"), "Years",
                                                      choices = d2_years, selected = d2_years,
                                                      inline = TRUE)),
                               div(class = "d2-grow",
                                   div(class = "d2-cap", "What it means"),
                                   textOutput(ns("s2_desc")))),
                             
                             div(class = "d2-split",
                                 div(
                                   div(class = "d2-tbl", tableOutput(ns("s2_table"))),
                                   downloadButton(ns("s2_download"), "Download CSV",
                                                  style = "margin-top:8px;"),
                                   # width:0 + min-width:100% : 문구 길이 때문에 표 칸이 넓어지지 않게 함
                                   p(class = "d2-note",
                                     style = "margin-top:8px; width:0; min-width:100%;",
                                     "One row is one district and one year. Same order as the plot. Rank 1 has the highest average over the selected years.")),
                                 div(class = "d2-plotbox",
                                     plotOutput(ns("s2_dots"), height = "760px",
                                                hover = d2_hover(ns("s2_hover"))),
                                     uiOutput(ns("s2_tip")))),

                             # Rank by feature: 특성이 바뀔 때 구의 순위가 어떻게 바뀌는지 보는 선 그래프
                             div(style = "margin-top:18px;",
                                 h4("Rank by feature"),
                                 p(class = "d2-note",
                                   "One line is one district. Rank 1 is the highest value. A line that goes up or down a lot means the district's rank changes a lot when the feature changes. It uses the years selected above."),
                                 d2_toolbar(
                                   selectizeInput(ns("s2_hl"), "Highlight districts",
                                                  choices = d2_dist, multiple = TRUE,
                                                  width = "340px",
                                                  options = list(
                                                    plugins = list("remove_button"),   # 선택한 구 옆에 X 표
                                                    placeholder = "Pick one or more districts")),
                                   div(class = "d2-grow d2-note",
                                       "Color shows the rank change: the largest rank minus the smallest rank across the four features.")),
                                 div(class = "d2-plotbox",
                                     plotOutput(ns("s2_rank_plot"), height = "640px",
                                                hover = d2_hover(ns("s2_rank_hover"))),
                                     uiOutput(ns("s2_rank_tip")))),
                             
                             d2_insight_card(d2_txt$s2$look, d2_txt$s2$see,
                                             d2_txt$s2$learned, d2_txt$s2$next_q))
                ),
                

                # ================= Step 3. Can you sort districts into groups from the photos alone? =================
                d2_section(ns("s3"), 3, "EDA", "Cluster districts by night light",
                           lede = "Test whether distinct groups of districts emerge from all 625 pixel positions, and whether cluster labels would be a useful representation.",
                           d2_panel(
                             h4("Can districts be grouped?"),
                             p(class = "d2-note", "Average the six yearly images per district, keeping all 625 pixel positions. This gives each district one long-term profile. Use Euclidean distance on unscaled pixels and Ward.D2 hierarchical clustering. Compare mean silhouette scores for k = 2 to 6. Scores near zero mean weak separation."),
                             d2_toolbar(
                               div(class = "d2-seg",
                                   radioButtons(ns("s3_k"), "Number of groups (k) drawn on the tree",
                                                choices = d2_s3_k_values, selected = d2_s3_best_k,
                                                inline = TRUE)),
                               div(class = "d2-grow d2-note",
                                   "The colored boxes on the tree are the groups. The table shows how well each k separates the districts.")),
                             div(class = "d2-two d2-chart-pair", style = "align-items:start;",
                                 div(
                                   div(class = "d2-tbl", tableOutput(ns("s3_silhouette_table"))),
                                   p(class = "d2-note", style = "margin:8px 0 0;",
                                     "Silhouette runs from -1 to 1. Close to 1 means districts sit clearly in their own group. Close to 0 means groups overlap."),
                                   uiOutput(ns("s3_groups"))),
                                 plotOutput(ns("s3_tree_plot"), height = "480px")),
                             uiOutput(ns("s3_silhouette_insight")))
                ),
                # ================= Step 4. Feature preparation =================
                d2_section(ns("s4"), 4, "Feature Engineering", "From pixels to scores",
                           lede = "Because the clusters separate weakly, PCA offers continuous image scores that retain major patterns while reducing dimensionality.",
                           d2_panel(
                             h4("How many image scores should we keep?"),
                             if (d2_s4_has_curve) {
                               tagList(
                                 p(sprintf("Each pixel was centered using its mean across the %d training images (%d–%d). Brightness stayed in its original units.",
                                           d2_s4_cache$n_fit, min(d2_s4_cache$fit_years),
                                           max(d2_s4_cache$fit_years))),
                                 plotOutput(ns("s4_variance"), height = "320px"),
                                 p(class = "d2-caption", textOutput(ns("s4_variance_note"), inline = TRUE)))
                             } else if (is.null(d2_s4_cache)) {
                               p("Place night_light_pca.rds in data/ and restart the app.")
                             } else {
                               p("Replace data/night_light_pca.rds with the 14-component file and restart the app.")
                             },
                             tags$hr(),
                             h4("Where does each image pattern appear?"),
                             if (!is.null(d2_s4_cache)) {
                               tagList(
                                 d2_toolbar(
                                   selectInput(ns("s4_pc"), "Pattern", colnames(d2_s4_cache$loadings)),
                                   selectInput(ns("s4_year"), tagList("Image year",
                                               tags$small(class = "d2-year-hint", "(score table only)")),
                                               sort(unique(d2_s4_cache$scores$image_year))),
                                   actionButton(ns("s4_apply"), "Apply")),
                                 div(class = "d2-center-pair",
                                     plotOutput(ns("s4_loadings"), width = "480px", height = "320px"),
                                     div(class = "d2-tbl d2-tbl-full", style = "max-height:320px; overflow:auto;",
                                         tableOutput(ns("s4_scores")))),
                                 p(class = "d2-note", "Stronger colors show larger absolute pixel weights. PC1 and PC2 give the most weight to different parts of the image. The scores show how strongly each district matches a pattern. Retaining more variance does not guarantee lower forecast error — the next step compares MAE."))
                             } else p("The pixel map is unavailable."))),
                # ================= Step 5. Forecast evaluation =================
                d2_section(ns("s5"), 5, "Model Evaluation", "Do the image scores improve M1?",
                           lede = "Compare M1 with M1 + PCA on the same forecasting periods. Choose K on 2022 validation data and evaluate on 2023 test data.",
                           d2_panel(
                             p("M1 uses past parcel volume and calendar information. For each district and month, the augmented models also use scores from the previous year's image."),
                             p(class = "d2-note",
                               tags$b("Consistent forecast target. "),
                               "The comparison uses Data 1's monthly district–direction totals from forecast_results.rds. Inbound counts arrivals from outside Seoul only; outbound uses the original monthly totals. Image features are the additional inputs being evaluated."),
                             if (is.null(d2_s4_eval)) {
                               tagList(
                                 if (length(d2_s4_baseline) == 1L)
                                   p(sprintf("M1 forecast 2023 volumes with a mean absolute error of %s parcels per district and direction.",
                                             format(round(d2_s4_baseline), big.mark = ",", trim = TRUE))),
                                 p(class = "d2-note", "To display the comparison, run compare_M1_night_light.R once from the project folder and restart the app."))
                             } else if (all(c("Year", "Model", "MAE", "Holiday_MAE",
                                              "Nonholiday_MAE",
                                              "Selected_on_2022") %in% names(d2_s4_eval))) {
                               tagList(
                                 div(class = "d2-toolbar",
                                     div(class = "d2-seg", radioButtons(ns("s5_year"), "Evaluation period",
                                         choices = c("2022 validation" = "2022", "2023 test" = "2023"),
                                         selected = "2023", inline = TRUE))),
                                 uiOutput(ns("s5_table")),
                                 p(class = "d2-note", "Each year has 600 forecasts (25 districts × 2 directions × 12 months). MAE is measured in parcels. ΔMAE = model MAE − M1 MAE for the same year. Negative values indicate lower error."),
                                 uiOutput(ns("s5_results_note")))
                             } else {
                               div(class = "d2-tbl", tableOutput(ns("s5_legacy")))
                             })),
                tags$details(class = "bp-research-notes", tags$summary("Future research"),
                           div(class = "d2-insight d2-grid",
                               div(class = "d2-cell",
                                   div(class = "d2-cell-h", style = "font-size: 15px;","Local business activity"),
                                   p("Digital goods and appliances accounted for a large share of Yongsan-gu’s outbound parcels. Could the mix of local businesses help predict which goods a district ships?"),
                                   span("Find data that show which types of businesses are most common in each district, or use existing data to estimate the share of each business type.")),
                               div(class = "d2-cell",
                                   div(class = "d2-cell-h", style = "font-size: 15px;","Interest rates and parcel demand"),
                                   p("A change in borrowing costs may affect household purchases. Could recent interest rate changes help predict next month’s parcel arrivals?"),
                                   span("Add the previous month’s change in the Bank of Korea base rate to M1. Compare inbound MAE with the original model over the same forecast months."))))
            )
        )
    ),
    
    NULL
  )
}

# ---------------------------------------------------------------------
# F. Server  (첫 줄은 팀 템플릿과 같아야 한다. 인자가 더 있으면 그대로 추가)
# ---------------------------------------------------------------------
data2_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # ---------- Step 1: 사진 갤러리 ----------
    # 체크박스 두 개 중 하나를 켜면 다른 하나는 끈다
    observeEvent(input$s1_same, {
      if (isTRUE(input$s1_same)) updateCheckboxInput(session, "s1_own", value = FALSE)
    })
    observeEvent(input$s1_own, {
      if (isTRUE(input$s1_own)) updateCheckboxInput(session, "s1_same", value = FALSE)
    })
    
    # 미리 만들어 둔 긴 표(d2_long)에서 선택한 연도의 25장만 골라 쓴다
    s1_data <- reactive({
      req(input$s1_year)
      df <- d2_long[d2_long$year == as.integer(input$s1_year), ]
      df$tile <- factor(df$tile, levels = unique(df$tile))   # 구 순서 유지
      df
    })
    
    # 갤러리: 25장을 5열 타일로 그린다. 같은 선택이면 다시 그리지 않도록 bindCache (캐시 키: 연도, 색 범위 방식)
    output$s1_gallery <- bindCache(
      renderPlot({
        df  <- s1_data()
        own <- isTRUE(input$s1_own)                 # 둘 다 꺼져 있으면 "같은 기준"
        col <- if (own) "value_rel" else "value"    # own: 구마다 최댓값을 1로 맞춘 값
        
        ggplot(df, aes(x = col, y = row, fill = .data[[col]])) +
          geom_raster() +
          scale_y_reverse() +
          d2_fill(if (own) c(0, 1) else c(0, d2_cap),
                  if (own) "Relative\nbrightness" else "Brightness") +
          coord_fixed() +
          facet_wrap(~ tile, ncol = 5) +
          labs(x = NULL, y = NULL) +
          d2_theme() +
          theme(axis.text = element_blank(),
                panel.spacing = grid::unit(0.55, "lines"),
                strip.text = element_text(size = 10, face = "plain", colour = "#374151",
                                          margin = margin(3, 0, 4, 0)),
                legend.position = "bottom",
                legend.key.width = grid::unit(35, "pt"),
                plot.margin = margin(4, 4, 4, 4))
      }),
      input$s1_year, isTRUE(input$s1_own)
    )
    
    # ---------- Step 2: 특성 요약 ----------
    # 선택한 특성과 연도만 남기고, 선택한 연도의 평균으로 구를 줄 세운다 (점 그림, 순위 표, hover가 공유)
    # 점 그림과 표가 이 표 하나를 같이 쓰므로 순서가 항상 같다
    s2_data <- reactive({
      req(input$s2_feature, length(input$s2_years) > 0)
      df <- d2_feat[d2_feat$year %in% as.integer(input$s2_years), ]
      df$value <- df[[input$s2_feature]]
      
      # 평균이 작은 구부터 factor 순서를 정함 -> 그림에서는 값이 큰 구가 맨 위
      ord <- sort(tapply(df$value, df$district_en, mean))
      df$district_en <- factor(df$district_en, levels = names(ord))
      df
    })
    
    # select 옆 "What it means" 문구
    output$s2_desc <- renderText({
      d2_feat_desc[[input$s2_feature]]
    })
    
    # 점 그림: 구마다 연도별 점과 최소~최대 범위선. 캐시 키는 특성과 연도
    output$s2_dots <- bindCache(
      renderPlot({
        validate(need(length(input$s2_years) > 0, "Select at least one year."))
        df  <- s2_data()
        lab <- names(d2_feat_choices)[d2_feat_choices == input$s2_feature]
        
        # 연도를 범주로 바꾼 열. levels를 전체 연도로 고정해서
        # 연도를 골라도 연도별 색이 바뀌지 않게 함
        df$year_f <- factor(df$year, levels = d2_years)
        
        # 구마다 선택한 연도 중 최솟값 ~ 최댓값 범위를 잇는 선
        lo  <- tapply(df$value, df$district_en, min)
        hi  <- tapply(df$value, df$district_en, max)
        rng <- data.frame(district_en = factor(names(lo), levels = levels(df$district_en)),
                          lo = as.numeric(lo), hi = as.numeric(hi))
        
        ggplot(df, aes(x = value, y = district_en)) +
          geom_segment(data = rng, inherit.aes = FALSE,
                       aes(x = lo, xend = hi, y = district_en, yend = district_en),
                       colour = "#d1d5db", linewidth = 1.1) +   # 범위 선만 연회색(보조선)
          geom_point(aes(colour = year_f), size = 3) +
          scale_colour_viridis_d(name = "Year", drop = FALSE) +
          labs(x = lab, y = NULL) +
          d2_theme() +
          theme(panel.grid.major.y = element_line(colour = "#f3f4f6"))
      }),
      input$s2_feature, input$s2_years
    )
    
    # 순위 표 (점 그림 옆): 위에서부터 순위 1 = 값이 가장 큰 구, 그림 맨 위와 같은 순서
    output$s2_table <- renderTable({
      validate(need(length(input$s2_years) > 0, "Select at least one year."))
      df <- s2_data()
      lv <- rev(levels(df$district_en))                  # 큰 구부터 (그림 맨 위와 같은 순서)
      
      df$rank <- match(as.character(df$district_en), lv) # 순위 1 = 값이 가장 큰 구
      df <- df[order(df$rank, df$year), ]                # 순위 순, 같은 구 안에서는 연도 순
      
      # 한 행에 연도 하나. 마지막 열 이름은 선택한 특성 이름
      out <- data.frame(Rank = as.character(df$rank),
                        District = ifelse(duplicated(df$district_en), "",
                                          as.character(df$district_en)),
                        Year = as.character(df$year),
                        value = df$value)
      names(out)[4] <- d2_feat_short[[input$s2_feature]]
      out
    }, striped = TRUE, digits = 2, align = "c")
    
    # hover: 점 그림에서 마우스와 가장 가까운 점 하나의 정보
    output$s2_tip <- renderUI({
      h <- input$s2_hover
      if (is.null(h)) return(NULL)
      req(length(input$s2_years) > 0)
      
      p1 <- nearPoints(s2_data(), h, xvar = "value", yvar = "district_en",
                       threshold = 10, maxpoints = 1)
      if (nrow(p1) == 0) return(NULL)
      
      lab <- names(d2_feat_choices)[d2_feat_choices == input$s2_feature]
      d2_tip(h, sprintf(
        paste0("<b>%s</b> <span class='m'>%d</span><br>%s <b>%.2f</b><br>",
               "<span class='m'>Average %.2f | Median %.2f<br>",
               "Brightest %.2f | Spread %.2f</span>"),
        as.character(p1$district_en), p1$year, lab, p1$value,
        p1$poly_mean, p1$poly_median, p1$poly_max, p1$poly_sd))
    })
    
    # 순위 선 그래프용 표: 특성 4개 각각에서, 선택한 연도의 평균으로 구 순위를 매긴다 (1 = 값이 가장 큼)
    s2_rank <- reactive({
      req(length(input$s2_years) > 0)
      df <- d2_feat[d2_feat$year %in% as.integer(input$s2_years), ]
      shorts <- unname(d2_feat_short[unname(d2_feat_choices)])
      out <- do.call(rbind, lapply(seq_along(d2_feat_choices), function(j) {
        v <- tapply(df[[d2_feat_choices[[j]]]], df$district_en, mean)
        data.frame(district = names(v), fx = j, feature = shorts[j],
                   value = as.numeric(v),
                   rank = rank(-as.numeric(v), ties.method = "min"),
                   stringsAsFactors = FALSE)
      }))
      # 구마다 순위 변화 폭 = 최대 순위 번호 - 최소 순위 번호
      rg <- tapply(out$rank, out$district, function(r) max(r) - min(r))
      out$change <- as.numeric(rg[out$district])
      out
    })
    
    # 순위 선 그래프: 강조한 구만 굵고 진하게 그린다. 캐시 키는 연도와 강조한 구
    output$s2_rank_plot <- bindCache(
      renderPlot({
        validate(need(length(input$s2_years) > 0, "Select at least one year."))
        df  <- s2_rank()
        hl  <- input$s2_hl
        has <- length(hl) > 0                       # 하나라도 고르면 강조 모드
        # 고른 구들만 굵고 진하게, 나머지는 얇고 연하게
        df$lw <- if (has) ifelse(df$district %in% hl, 1.8, 0.5) else 0.9
        df$al <- if (has) ifelse(df$district %in% hl, 1, 0.35) else 0.85
        shorts <- unname(d2_feat_short[unname(d2_feat_choices)])
        
        ggplot(df, aes(x = fx, y = rank, group = district, colour = change)) +
          geom_line(aes(linewidth = lw, alpha = al)) +
          geom_point(aes(alpha = al), size = 2.2) +
          geom_text(data = df[df$fx == 1, ], aes(label = district),
                    hjust = 1.2, size = 3, show.legend = FALSE) +
          geom_text(data = df[df$fx == length(shorts), ], aes(label = district),
                    hjust = -0.2, size = 3, show.legend = FALSE) +
          scale_linewidth_identity() + scale_alpha_identity() +
          scale_colour_viridis_c(option = "plasma", end = 0.85,
                                 name = "Rank change\n(max - min)") +
          scale_x_continuous(breaks = seq_along(shorts), labels = shorts,
                             expand = expansion(add = 1.2)) +
          scale_y_reverse(breaks = c(1, 5, 10, 15, 20, 25)) +
          labs(x = NULL, y = "Rank (1 = highest)") +
          d2_theme() +
          theme(panel.grid.major.y = element_line(colour = "#f3f4f6"))
      }),
      input$s2_years, input$s2_hl
    )
    
    # hover: 순위 선 그래프에서 가장 가까운 점 하나의 구, 특성, 순위, 값
    output$s2_rank_tip <- renderUI({
      h <- input$s2_rank_hover
      if (is.null(h)) return(NULL)
      req(length(input$s2_years) > 0)
      p1 <- nearPoints(s2_rank(), h, xvar = "fx", yvar = "rank",
                       threshold = 12, maxpoints = 1)
      if (nrow(p1) == 0) return(NULL)
      d2_tip(h, sprintf("<b>%s</b><br>%s: rank <b>%d</b> <span class='m'>(value %.2f)</span><br><span class='m'>Rank change %d</span>",
                        htmltools::htmlEscape(p1$district), p1$feature, p1$rank,
                        p1$value, as.integer(p1$change)))
    })
    
    # 내려받기: 모든 연도와 모든 특성 (한국어 이름 열은 제외)
    output$s2_download <- downloadHandler(
      filename = function() "night_light_features.csv",
      content  = function(file) {
        out <- d2_feat[, c("district_en", "year", "poly_mean", "poly_median",
                           "poly_max", "poly_sd")]
        names(out) <- c("District", "Year", "Average", "Median",
                        "Brightest pixel", "Spread")
        write.csv(out, file, row.names = FALSE)
      }
    )
    
    
    # ---------- Step 3: 군집화 ----------
    # 군집화 나무 (base R, 새 패키지 없음). 고른 k만큼 색 상자로 묶음을 표시한다
    output$s3_tree_plot <- bindCache(
      renderPlot({
        req(input$s3_k)
        k   <- as.integer(input$s3_k)
        pal <- hcl.colors(k, "Dark 3")
        op  <- par(mar = c(1, 4.5, 3, 1))
        on.exit(par(op))
        plot(d2_s3_tree, hang = -1, cex = 0.85, xlab = "", sub = "",
             ylab = "Height (distance between groups)",
             main = sprintf("Hierarchical clustering of 25 districts (k = %d)", k))
        rect.hclust(d2_s3_tree, k = k, border = pal)
      }),
      input$s3_k
    )
    
    # k별 silhouette 표
    output$s3_silhouette_table <- renderTable({
      a <- d2_s3_silhouette
      data.frame(k = a$k, `Mean silhouette` = sprintf("%.4f", a$silhouette),
                 `Districts per group` = a$sizes, `Negative scores` = a$negative,
                 check.names = FALSE)
    }, striped = TRUE, align = "c")
    
    # 고른 k의 묶음별 자치구 목록 (표 아래 빈 공간을 채운다)
    output$s3_groups <- renderUI({
      req(input$s3_k)
      a <- d2_s3_details[[as.character(input$s3_k)]]
      div(class = "d2-groups",
          tags$b(sprintf("Groups when k = %s", input$s3_k)),
          lapply(sort(unique(a$cluster)), function(g) {
            m <- sort(a$district[a$cluster == g])
            div(tags$b(sprintf("Group %d (%d): ", g, length(m))), paste(m, collapse = ", "))
          }))
    })
    
    output$s3_silhouette_insight <- renderUI({
      # Insight 문구는 d2_txt$s3_silhouette에서 가져온다 ("[Fill in ..." 문장은 그림을 보고 직접 채운다)
      d2_insight_card(d2_txt$s3_silhouette$look, d2_txt$s3_silhouette$see,
                      d2_txt$s3_silhouette$learned, d2_txt$s3_silhouette$next_q)
    })
    
    if (d2_s4_has_curve) {
      output$s4_variance_note <- renderText({
        curve <- d2_s4_cache$variance_curve
        share <- curve$cumulative_pct[match(c(1, 3, 9, 14), curve$k)]
        sprintf("PC1 captures %.2f%% of the image variation. The first 3, 9 and 14 PCs together capture %.2f%%, %.2f%% and %.2f%%. Step 5 compares these four choices against M1 (K = 0), the model selected in Data 1.", share[1], share[2], share[3], share[4])
      })
      output$s4_variance <- renderPlot({
        curve <- d2_s4_cache$variance_curve
        ks <- d2_s4_cache$candidate_k
        curve <- curve[curve$k <= max(ks), ]
        marks <- curve[match(ks, curve$k), ]
        marks$label <- sprintf("%.2f%%", marks$cumulative_pct)
        marks$align <- 0.5
        marks$align[marks$k == 0] <- 0
        marks$align[marks$k == max(ks)] <- 1
        ggplot(curve, aes(k, cumulative_pct)) +
          geom_line(colour = "#41516a", linewidth = 1) +
          geom_point(data = marks, colour = "#216a77", size = 3) +
          geom_text(data = marks, aes(label = label, hjust = align), vjust = -1,
                    size = 3.6, colour = "#124c55") +
          scale_x_continuous(breaks = ks, expand = expansion(add = 0.8)) +
          scale_y_continuous(breaks = seq(0, 100, 20), limits = c(0, 100),
                             labels = function(x) paste0(x, "%")) +
          labs(x = "Number of image scores (K)", y = "Cumulative explained variance") +
          d2_theme()
      })
    }
    if (!is.null(d2_s4_cache)) {
      s4_choice <- eventReactive(input$s4_apply, {
        req(input$s4_pc, input$s4_year)
        list(pc = input$s4_pc, year = as.integer(input$s4_year))
      }, ignoreNULL = FALSE)
      output$s4_loadings <- renderPlot({
        pc <- s4_choice()$pc
        weights <- d2_s4_cache$loadings[, pc]
        pixels <- expand.grid(row = 1:25, col = 1:25)
        pixels$weight <- as.numeric(weights)
        limit <- max(abs(weights))
        ggplot(pixels, aes(col, row, fill = weight)) +
          geom_raster() + scale_y_reverse() + coord_fixed() +
          scale_fill_gradient2(low = "#315caa", mid = "white", high = "#bf491c",
                               limits = c(-limit, limit), name = "Weight") +
          labs(title = paste(pc, "pixel weights"), x = NULL, y = NULL) + d2_theme()
      })
      output$s4_scores <- renderTable({
        pick <- s4_choice()
        scores <- d2_s4_cache$scores
        rows <- scores[scores$image_year == pick$year, , drop = FALSE]
        rows <- rows[order(rows[[pick$pc]], decreasing = TRUE), , drop = FALSE]
        data.frame(District = rows$district_en, Score = rows[[pick$pc]])
      }, digits = 2, striped = TRUE, align = "c")
    }
    if (!is.null(d2_s4_eval)) {
      output$s5_legacy <- renderTable(d2_s4_eval, digits = 0, striped = TRUE)
      s5_rows <- reactive({
        req(input$s5_year)
        d2_s4_eval[d2_s4_eval$Year == as.integer(input$s5_year), , drop = FALSE]
      })
      s5_fmt <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
      output$s5_table <- renderUI({
        rows <- s5_rows()
        baseline <- rows$MAE[rows$Model == "M1 (K=0)"]
        validate(need(length(baseline) == 1L && is.finite(baseline), "M1 MAE is unavailable for this year."))
        headers <- c("Model", "MAE", "Holiday MAE", "Other months MAE", "ΔMAE vs M1")
        lowest_mae <- min(rows$MAE[is.finite(rows$MAE)])
        label <- if (input$s5_year == "2023") "Lowest test MAE" else "Lowest validation MAE"
        body <- lapply(seq_len(nrow(rows)), function(i) {
          selected <- isTRUE(rows$MAE[i] == lowest_mae)
          tags$tr(class = if (selected) "d2-selected",
                  tags$td(rows$Model[i], if (selected) span(class = "d2-picked", label)),
                  tags$td(s5_fmt(rows$MAE[i])), tags$td(s5_fmt(rows$Holiday_MAE[i])),
                  tags$td(s5_fmt(rows$Nonholiday_MAE[i])), tags$td(s5_fmt(rows$MAE[i] - baseline)))
        })
        div(class = "d2-tbl d2-eval-table",
            tags$table(tags$thead(tags$tr(lapply(headers, function(x) tags$th(scope = "col", x)))),
                       tags$tbody(body)))
      })
      output$s5_results_note <- renderUI({
        rows <- s5_rows()
        base <- rows[rows$Model == "M1 (K=0)", ]
        pcs <- rows[startsWith(rows$Model, "M1 + PCA"), ]
        req(nrow(base) == 1L, nrow(pcs) > 0)
        best <- pcs[which.min(pcs$MAE), ]
        finding <- if (best$MAE >= base$MAE) {
          "Adding night-light PCA scores to the random forest did not reduce M1’s overall MAE."
        } else {
          "Adding night-light PCA scores to the random forest reduced M1’s overall MAE."
        }
        p(class = "d2-caption", tags$strong(finding), " ",
          sprintf("In %s, M1 averaged %s parcels of absolute error per forecast. The best PCA model in this displayed period (%s) averaged %s.",
                  input$s5_year, s5_fmt(base$MAE), best$Model, s5_fmt(best$MAE)),
          " This evaluates incremental predictive value under the tested representation; it does not establish whether night light is unrelated to parcel demand.")
      })
    }
  })
}
