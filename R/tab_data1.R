# =====================================================================
# app.R | Data 1: 명절·계절성 기반 서울 택배 물량 예측 (Step 0~4, 5~6 자리)
# 필요 파일: inbound_monthly.csv, outbound_monthly.csv (자치구, 품목, 월, 물동량)
#           창고 파일(이름에 warehouse 또는 창고 포함, 자치구·연면적 컬럼)
# =====================================================================
# plotly를 dplyr보다 먼저 불러와 dplyr 함수(filter 등)가 그대로 우선하도록 함
library(shiny); library(plotly); library(dplyr); library(ggplot2); library(scales)

# ---- 작업 폴더 보정 ----
# RStudio의 Run App 버튼은 이 파일이 있는 폴더(project_3/R)를 작업 폴더로 잡는다.
# data/ 폴더가 없고 한 칸 위에 있으면 project_3 으로 올라가서 실행한다.
if (!dir.exists("data") && dir.exists(file.path("..", "data"))) setwd("..")
# 앱이 실행되는 동안 Shiny가 작업 폴더를 다시 바꿀 수 있으므로, RDS 위치는 절대경로로 고정
d1_rds_path <- normalizePath(file.path("data", "forecast_results.rds"), mustWork = FALSE)

# ---- Step 5 / Step 6 모듈 ----
# 파일이 있으면 항상 다시 읽는다. (이미 메모리에 있는 함수를 그대로 쓰면, 예전 세션이나 .RData에 남은
# 옛 버전이 실행되기 때문. 팀 앱이 R/ 폴더를 먼저 불러왔어도 같은 파일을 한 번 더 읽을 뿐이라 문제없음)
d1_find <- function(f) { p <- c(file.path("R", f), f); p[file.exists(p)][1] }
d1_step5_file <- d1_find("step5_forecast.R")
if (!is.na(d1_step5_file)) source(d1_step5_file, encoding = "UTF-8") else
  if (!exists("step5_ui", mode = "function")) stop("Step 5 module not found: put step5_forecast.R in the R/ folder (working folder: ", getwd(), ")")
d1_step6_file <- d1_find("step6_decision.R")
if (!is.na(d1_step6_file)) source(d1_step6_file, encoding = "UTF-8") else
  message("[Staff Allocation] step6_decision.R not found.")
d1_has_step6 <- exists("step6_ui", mode = "function") && exists("step6_server", mode = "function")

# ---------- A. 데이터 ----------
# 품목 이름: 파일을 읽을 때 한 번만 영어로 바꿈 (Step 5·6에서 쓰는 영어 이름과 동일)
# 표에 없는 품목은 원래 이름 그대로 둠
d1_item_en <- c("패션의류" = "Apparel", "생활/건강" = "Living & Health", "식품" = "Food",
                "기타" = "Other", "패션잡화" = "Fashion Accessories",
                "디지털/가전" = "Digital & Appliances", "화장품/미용" = "Beauty",
                "도서/음반" = "Books & Music", "스포츠/레저" = "Sports & Leisure",
                "가구/인테리어" = "Furniture & Interior", "출산/육아" = "Baby & Kids")
d1_item_tr <- function(x) {
  x <- trimws(as.character(x))
  out <- unname(d1_item_en[x])
  ifelse(is.na(out), x, out)
}

d1_read <- function(f, dir) {
  p <- c(f, file.path("data", f), file.path("data", "forecast", f)); p <- p[file.exists(p)][1]
  if (is.na(p)) stop("파일을 찾을 수 없습니다: ", f, " (작업 폴더: ", getwd(), ")")
  df <- NULL
  for (enc in c("UTF-8-BOM", "UTF-8", "CP949")) {            # 인코딩 자동 재시도
    t <- tryCatch(suppressWarnings(read.csv(p, fileEncoding = enc, check.names = FALSE)),
                  error = function(e) NULL)
    if (!is.null(t) && all(c("자치구", "품목", "월", "물동량") %in% names(t))) { df <- t; break }
  }
  if (is.null(df)) stop(f, ": 컬럼(자치구, 품목, 월, 물동량)을 확인하세요.")
  m <- gsub("[./]", "-", trimws(as.character(df$월)))
  m <- ifelse(grepl("^[0-9]{6}$", m), paste0(substr(m, 1, 4), "-", substr(m, 5, 6)), m)
  d <- as.Date(paste0(substr(m, 1, 7), "-01"))
  data.frame(district = trimws(df$자치구), item = d1_item_tr(df$품목), ym = format(d, "%Y-%m"),
             year = as.integer(format(d, "%Y")), mon = as.integer(format(d, "%m")),
             volume = as.numeric(gsub(",", "", df$물동량)), direction = dir) %>%
    filter(year >= 2018, year <= 2023)
}
d1_data  <- bind_rows(d1_read("outbound_monthly.csv", "Outbound"),
                      d1_read("inbound_monthly.csv", "Inbound"))
d1_years <- sort(unique(d1_data$year))
d1_dist  <- sort(unique(d1_data$district))
d1_items <- sort(unique(d1_data$item))
d1_dirs  <- c("Outbound", "Inbound")
d1_num   <- function(x) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)

# ---- 창고 연면적 (2021년 값). 못 찾으면 NULL → Step 4에 안내 문구만 표시 ----
d1_wh_read <- function() {
  cand <- list.files(c(".", "data", file.path("data", "forecast")), pattern = "(warehouse|창고).*\\.csv$",
                     ignore.case = TRUE, full.names = TRUE)
  for (p in cand) for (enc in c("UTF-8-BOM", "UTF-8", "CP949")) {
    t <- tryCatch(suppressWarnings(read.csv(p, fileEncoding = enc, check.names = FALSE)),
                  error = function(e) NULL)
    if (is.null(t) || ncol(t) < 2) next
    nm <- names(t)
    cd <- nm[grepl("자치구|district|구$", nm, ignore.case = TRUE)][1]   # 자치구 컬럼
    ca <- nm[grepl("연면적|면적|area", nm, ignore.case = TRUE)][1]       # 면적 컬럼
    if (is.na(cd) || is.na(ca)) next
    cy <- nm[grepl("연도|년도|year", nm, ignore.case = TRUE)][1]         # 연도 컬럼이 있으면 2021만
    if (!is.na(cy)) {
      yr <- suppressWarnings(as.integer(substr(gsub("[^0-9]", "", as.character(t[[cy]])), 1, 4)))
      t <- t[!is.na(yr) & yr == 2021, , drop = FALSE]
    }
    if (nrow(t) == 0) next
    out <- data.frame(district = sub(".*\\s", "", trimws(t[[cd]])),      # "서울특별시 강남구" → "강남구"
                      area = suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(t[[ca]]))))) %>%
      filter(!is.na(area)) %>% group_by(district) %>%
      summarise(area = sum(area), .groups = "drop") %>% filter(district %in% d1_dist)
    if (nrow(out) > 0) return(out)
  }
  NULL
}
d1_wh <- d1_wh_read()
if (is.null(d1_wh)) message("[Step 4] 창고 파일을 찾지 못했습니다. 파일명(warehouse/창고 포함)과 컬럼(자치구, 연면적)을 확인하세요.")

# ---------- B. 달력: 설·추석 전 14일 ----------
d1_hol <- data.frame(
  name = rep(c("설날", "추석"), each = 6),
  date = as.Date(c("2018-02-16", "2019-02-05", "2020-01-25", "2021-02-12", "2022-02-01", "2023-01-22",
                   "2018-09-24", "2019-09-13", "2020-10-01", "2021-09-21", "2022-09-10", "2023-09-29")))
d1_hol$year  <- as.integer(format(d1_hol$date, "%Y"))
d1_hol$start <- d1_hol$date - 14
d1_hol$pre_ym <- sapply(seq_len(nrow(d1_hol)), function(i) {   # 전 14일이 가장 많이 걸친 달
  names(which.max(table(format(seq(d1_hol$start[i], d1_hol$date[i] - 1, by = "day"), "%Y-%m"))))
})
d1_x <- function(d) vapply(d, function(z) {                      # 날짜 -> 그래프 x (m월 = m-0.5 ~ m+0.5)
  f <- as.Date(format(z, "%Y-%m-01")); n <- as.numeric(seq(f, by = "month", length.out = 2)[2] - f)
  as.numeric(format(z, "%m")) - 0.5 + (as.numeric(format(z, "%d")) - 0.5) / n }, 0)
d1_hol$xmin <- d1_x(d1_hol$start); d1_hol$xmax <- d1_x(d1_hol$date)
# "2021-02" -> "설날" 처럼, 그 달이 어느 명절의 14일 전 달인지 (Step 3 hover에 사용)
d1_pre_lab <- vapply(split(d1_hol$name, d1_hol$pre_ym), paste, "", collapse = "/")
# 날짜 -> "Jan 29" (OS 언어와 상관없이 영어 월 이름)
d1_md <- function(z) sprintf("%s %d", month.abb[as.integer(format(z, "%m"))], as.integer(format(z, "%d")))

# ---------- C. 스타일·도우미 ----------
d1_css <- "
.d1-root{background:#f3f4f6;border-radius:16px;padding:20px;color:#111827;line-height:1.5;
  font-family:-apple-system,'Segoe UI','Pretendard','Malgun Gothic',sans-serif}
.d1-hero{background:linear-gradient(135deg,#111827,#374151);color:#fff;border-radius:16px;padding:24px 30px;margin-bottom:20px}
.d1-hero h1{margin:4px 0;font-size:28px;font-weight:700;color:#fff}.d1-hero p{margin:0;color:#d1d5db}
.d1-eb{font-size:12px;letter-spacing:.12em;font-weight:700;color:#6b7280}
.d1-layout{display:flex;gap:20px;align-items:flex-start}.d1-main{flex:1;min-width:0}
.d1-rail{position:sticky;top:12px;width:200px;flex:none;background:#fff;border:1px solid #e5e7eb;border-radius:14px;padding:10px}
.d1-rail a{display:flex;align-items:center;gap:10px;padding:8px 10px;border-radius:8px;color:#374151;text-decoration:none;font-size:14px}
.d1-rail a .n{width:22px;height:22px;border-radius:50%;flex:none;background:#e5e7eb;color:#374151;font-size:12px;font-weight:700;display:grid;place-items:center}
.d1-rail a:hover{background:#f9fafb}.d1-rail a.soon{opacity:.5}
.d1-rail a.active{background:#f3f4f6;color:#111827;font-weight:600}.d1-rail a.active .n{background:#111827;color:#fff}
.d1-step{margin-bottom:34px;scroll-margin-top:12px}.d1-step h3{margin:2px 0 6px;font-weight:700}
.d1-panel{background:#fff;border:1px solid #e5e7eb;border-radius:14px;padding:16px 20px;margin-bottom:14px}
.d1-ph{font-size:18px;font-weight:700;color:#111827;margin-bottom:6px}
.d1-quote{background:#fff;border:1px solid #e5e7eb;border-left:5px solid #1f2937;border-radius:14px;padding:16px 22px;margin-bottom:10px;font-size:16px;font-weight:400}
.d1-guide{background:#eff6ff;border:1px solid #bfdbfe;border-radius:12px;padding:10px 14px;margin-bottom:12px;font-size:13px;color:#1e3a8a}
.d1-grid2{display:grid;grid-template-columns:1fr 1fr;gap:12px}.d1-grid3{display:grid;grid-template-columns:repeat(3,1fr);gap:12px}
.d1-fact{display:inline-block;background:#fff;border:1px solid #e5e7eb;border-radius:10px;padding:5px 12px;margin:0 8px 8px 0;font-size:13px}
.d1-stat{display:inline-flex;align-items:baseline;gap:8px;background:#f9fafb;border:1px solid #e5e7eb;border-radius:12px;padding:10px 18px;margin:0 10px 10px 0;font-size:16px}
.d1-stat b{font-size:22px;font-weight:700;color:#111827}.d1-stat span{color:#374151}
.d1-note{color:#6b7280;font-size:13px}.d1-en{color:#6b7280;font-size:13px;font-style:italic}
.d1-soon{border:2px dashed #d1d5db;border-radius:14px;padding:26px;color:#9ca3af;text-align:center}
.d1-bar{display:flex;flex-wrap:wrap;gap:12px 26px;align-items:flex-end;border-bottom:1px solid #e5e7eb;padding-bottom:12px;margin-bottom:12px}
.d1-bar .form-group{margin:0}.d1-bar label.control-label{font-size:11px;font-weight:700;color:#6b7280}
.d1-seg .shiny-options-group{display:inline-flex;background:#e5e7eb;padding:3px;border-radius:10px}
.d1-seg .radio-inline{margin:0!important;padding:0!important}
.d1-seg input{position:absolute;opacity:0;pointer-events:none}
.d1-seg span{display:inline-block;padding:5px 12px;border-radius:8px;font-size:13px;font-weight:600;color:#6b7280;cursor:pointer}
.d1-seg input:checked+span{background:#fff;color:#111827;box-shadow:0 1px 3px rgba(0,0,0,.15)}
.d1-ins{margin-top:14px;background:#f9fafb;border:1px solid #e5e7eb;border-radius:12px;padding:12px}
.d1-cell{background:#fff;border:1px solid #e5e7eb;border-top:3px solid #1f2937;border-radius:10px;padding:10px 14px;font-size:14px}
.d1-cell b{display:block;font-size:12px;color:#374151;margin-bottom:2px}
.d1-box{position:relative}.d1-tip{position:absolute;z-index:100;pointer-events:none;white-space:nowrap;background:#111827;color:#f9fafb;
  border-radius:8px;padding:7px 11px;font-size:12px;line-height:1.45}
.d1-hero .d1-desk{background:none;border-radius:0;padding:0;margin:18px 0 0}
.d1-desk{background:linear-gradient(135deg,#111827,#374151);color:#fff;border-radius:16px;padding:22px 26px;margin-bottom:14px}
.d1-desk .d1-eb{color:#9ca3af}
.d1-desk h4{margin:4px 0 16px;font-size:18px;font-weight:700;color:#fff}
.d1-kpis{display:grid;grid-template-columns:repeat(4,1fr);gap:12px}
.d1-kpis.t3{grid-template-columns:repeat(3,1fr);margin-top:12px}
.d1-kpi{background:rgba(255,255,255,.08);border:1px solid rgba(255,255,255,.12);border-radius:12px;padding:12px 16px}
.d1-kpi-l{font-size:12px;color:#9ca3af}
.d1-kpi-v{font-size:26px;font-weight:700;line-height:1.2}
.d1-kpi-v.sm{font-size:15px;line-height:1.4}
@media(max-width:980px){.d1-rail{display:none}.d1-grid2,.d1-grid3,.d1-kpis,.d1-kpis.t3{grid-template-columns:1fr}}"

# Highlight the current section, including the first visit to Data 1.
d1_js <- "
(function () {
  function init() {
    var rail = document.querySelector('.d1-rail');
    if (!rail || rail.dataset.stepSync === 'true') return;
    rail.dataset.stepSync = 'true';
    var links = Array.from(rail.querySelectorAll('a'));
    var pending = false;
    function refresh() {
      pending = false;
      if (!rail.offsetWidth || !links.length) return;
      var current = links[0];
      var nav = document.querySelector('.navbar-fixed-top');
      var bottom = nav ? Math.max(0, nav.getBoundingClientRect().bottom) : 60;
      var limit = bottom + (window.innerWidth <= 980 ? rail.offsetHeight + 24 : 28);
      links.forEach(function (link) {
        var section = document.getElementById(link.hash.slice(1));
        if (section && section.getBoundingClientRect().top <= limit) current = link;
      });
      if (window.scrollY > 150 && window.scrollY + window.innerHeight >= document.documentElement.scrollHeight - 25) {
        current = links[links.length - 1];
      }
      links.forEach(function (link) {
        var active = link === current;
        link.classList.toggle('active', active);
        if (active) link.setAttribute('aria-current', 'location');
        else link.removeAttribute('aria-current');
      });
    }
    function schedule() {
      if (!pending) {
        pending = true;
        window.requestAnimationFrame(refresh);
      }
    }
    window.addEventListener('scroll', schedule, {passive: true});
    window.addEventListener('resize', schedule);
    if (window.jQuery) window.jQuery(document).on('shown.bs.tab', schedule);
    schedule();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
"

d1_theme <- function() theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"), axis.text = element_text(colour = "#6b7280"))
d1_seg   <- function(...) div(class = "d1-seg", ...)
d1_panel <- function(...) div(class = "d1-panel", ...)
d1_bar   <- function(...) div(class = "d1-bar", ...)
d1_stat  <- function(big, small = NULL) span(class = "d1-stat", tags$b(big), if (!is.null(small)) span(small))
d1_dist_en <- function(x) {
  out <- unname(STEP5_DISTRICT_EN[as.character(x)])
  ifelse(is.na(out), as.character(x), out)
}
d1_kpi <- function(label, value, small = FALSE) div(class = "d1-kpi", div(class = "d1-kpi-l", label), div(class = if (small) "d1-kpi-v sm" else "d1-kpi-v", value))
d1_insight <- function(look, see, learned, nxt) {
  div(class = "bp-findings",
      div(class = "bp-findings-grid",
          div(class = "bp-finding", h4("What we see"), see),
          div(class = "bp-finding bp-finding-meaning", h4("What we learned"), learned)),
      div(class = "bp-finding-next", tags$strong("Next question"), div(nxt)),
      tags$details(class = "bp-reading-note",
                   tags$summary("Look at · How to read the chart"), p(look)))
}

# ---------- D. UI ----------
data1_ui <- function(id) {
  ns <- NS(id)
  step <- function(n, tag, title, ...) div(class = "d1-step", id = ns(paste0("s", n)),
                                           div(class = "d1-eb", paste0("STEP ", n, " · ", tag)), h3(title), ...)
  link <- function(n, label, soon = FALSE) tags$a(href = paste0("#", ns(paste0("s", n))),
                                                  class = if (soon) "soon" else if (n == 0) "active",
                                                  `aria-current` = if (n == 0) "location",
                                                  span(class = "n", n), label)
  
  tagList(tags$style(HTML(d1_css)),
          div(class = "d1-root",
              div(class = "d1-hero",
                  h1("Seoul Parcel Demand Forecasting"),
                  p("Forecast next month's inbound and outbound volume and identify where additional staff are needed."),
                  div(class = "d1-kpis",
                      d1_kpi("Districts", length(d1_dist)),
                      d1_kpi("Period", sprintf("%d–%d", min(d1_years), max(d1_years))),
                      d1_kpi("Item Categories", length(d1_items)),
                      d1_kpi("Directions", 2))),
              div(class = "d1-layout",
                  div(class = "d1-rail", div(class = "d1-eb", style = "padding:4px 10px", "STEPS"),
                      link(0, "Mission"), link(1, "Volume"), link(2, "Hot spots"), link(3, "Calendar"),
                      link(4, "Warehouse"), link(5, "Forecast")),
                  div(class = "d1-main",
                      
                                            # ---- Step 0 ----
                                            step(0, "Mission", "Plan next month's staffing",
                                                 div(class = "d1-panel bp-mission-panel",
                                                   div(class = "bp-mission",
                                                       div(class = "bp-mission-text",
                                                           span(class = "bp-mission-role", "Seoul parcel operations manager"),
                                                           h4("Find where extra staff are needed most."),
                                                           p("Forecast next month's parcel volume and prioritize the district–job pairs expected to rise most above their recent average."),
                                                           p(class = "bp-mission-limit", "This analysis adds temporary staff to rising locations. It does not yet reassign staff from locations with falling demand.")),
                                                       div(class = "bp-allocation",
                                                           div(class = "bp-allocation-content",
                                                               span(class = "bp-allocation-label", "Monthly priority spots"),
                                                               div(class = "bp-allocation-number", tags$b("5"), span("/ 50")),
                                                               div(class = "bp-allocation-grid", `aria-hidden` = "true",
                                                                   lapply(seq_len(50), function(i) span(class = if (i <= 5) "bp-chosen" else "bp-available"))),
                                                               p("25 districts × 2 jobs")))),
                                                   div(class = "bp-question-row",
                                                       div(h4("Where and what?"), p("Locate rising demand and examine the usual item mix.")),
                                                       div(h4("Which information helps?"), p("Compare past volume, calendar, item mix and warehouse area.")),
                                                       div(h4("Who to check first?"), p("Find the model that best identifies the five largest actual increases."))),
                                                   div(class = "bp-direction-row",
                                                       div(class = "bp-direction-item",
                                                           span(class = "bp-task-chip", span(class = "bp-task-dot"), "Pickup", span(class = "bp-task-divider"), "Outbound"),
                                                           p("Collect parcels leaving the district.")),
                                                       div(class = "bp-direction-item",
                                                           span(class = "bp-task-chip", span(class = "bp-task-dot"), "Sorting & Delivery", span(class = "bp-task-divider"), "Inbound"),
                                                           p("Sort and deliver parcels arriving in the district."))))),

                                            # ---- Step 1 ----
                                                step(1, "EDA 1", "Monthly parcel volume",
                                                     d1_panel(
                                                       div(class = "d1-guide",
                                                           tags$b("Exploratory data scope (Steps 1–4). "),
                                                           "The original inbound EDA CSV includes all recorded arrivals into Seoul districts, including parcels sent from within Seoul. Step 5 uses a more restricted inbound definition for forecasting."),
                                                       div(class = "bp-analysis-workbench",
                                                           div(class = "bp-settings",
                                                               h4("Explore volume"),
                                                               div(class = "bp-direction-select", d1_seg(radioButtons(ns("s1_dir"), "Direction", d1_dirs, inline = TRUE))),
                                                               p(class = "d1-note", tags$b("Outbound:"), " parcels sent out of a district."),
                                                               p(class = "d1-note", tags$b("Inbound:"), " parcels arriving in a district.")),
                                                           div(class = "bp-analysis-results",
                                                               div(class = "d1-box", plotOutput(ns("s1_plot"), height = "320px", hover = hoverOpts(ns("s1_h"), delay = 40, nullOutside = TRUE)), uiOutput(ns("s1_tip"))),
                                                               p(class = "d1-note", "Orange dot = the month that the 14 days before 설날/추석 mostly fall in. Hover over a point."))),
                                                       uiOutput(ns("s1_ins")))),
                                            
                                            # ---- Step 2 ----
                                            step(2, "EDA 2", "District and item hot spots",
                                                 d1_panel(
                                                   div(class = "d1-guide", "Models in Step 5 predict the total of each district and direction. This heatmap shows what each district's volume is made of."),
                                                   d1_bar(d1_seg(radioButtons(ns("s2_dir"), "Direction", d1_dirs, inline = TRUE)),
                                                           d1_seg(radioButtons(ns("s2_year"), "Year", d1_years, selected = max(d1_years), inline = TRUE)),
                                                              div(class = "d1-note", "Color = share (%) of the district's volume that the item makes up · Row order is fixed by the 2023 Seoul-average share")),
                                                       div(class = "d1-box", plotOutput(ns("s2_plot"), height = "520px", hover = hoverOpts(ns("s2_h"), delay = 40, nullOutside = TRUE)), uiOutput(ns("s2_tip"))),
                                                       uiOutput(ns("s2_ins")),
                                                       p(class = "d1-note", style = "margin:6px 0 0", "This shows the usual mix. It does not show which item grows."))),
                                                
                                                # ---- Step 3 ----
                                                step(3, "EDA 3", "Calendar and seasonal peaks",
                                                     d1_panel(
                                                       p(class = "d1-note", "Compare the same month across years to see whether the calendar month alone shows a repeating pattern. Pick a year to highlight it and see the 14 days before 설날/추석 for that year."),
                                                       d1_bar(selectInput(ns("s3_dist"), "District", c("All Seoul" = "ALL", d1_dist), width = "160px"),
                                                              d1_seg(radioButtons(ns("s3_dir"), "Direction", d1_dirs, inline = TRUE)),
                                                              d1_seg(radioButtons(ns("s3_year"), "Year",
                                                                                  c("All years" = "ALL", setNames(as.character(d1_years), d1_years)),
                                                                                  selected = as.character(max(d1_years)), inline = TRUE)),
                                                              checkboxInput(ns("s3_show"), "Show 14 days before holidays", TRUE)),
                                                       div(class = "d1-box", plotOutput(ns("s3_plot"), height = "420px", hover = hoverOpts(ns("s3_h"), delay = 40, nullOutside = TRUE)), uiOutput(ns("s3_tip"))),
                                                       p(class = "d1-note", "Shading = 14 days before the holiday (orange: 설날, green: 추석). Hover over a point."),
                                                       uiOutput(ns("s3_cap")),
                                                       uiOutput(ns("s3_ins")))),
                                                
                                                # ---- Step 4 ----
                                                step(4, "EDA 4", "Warehouse area and parcel volume",
                                                     d1_panel(
                                                       div(class = "d1-guide", "Each dot is a district. Do districts with larger warehouses also handle more parcels?"),
                                                       d1_bar(d1_seg(radioButtons(ns("s4_dir"), "Direction", d1_dirs, inline = TRUE)),
                                                              d1_seg(radioButtons(ns("s4_year"), "Year", d1_years, selected = max(d1_years), inline = TRUE)),
                                                              checkboxInput(ns("s4_log"), "Show axes on a log scale", TRUE)),
                                                       uiOutput(ns("s4_rho")),
                                                       div(class = "d1-box", plotOutput(ns("s4_plot"), height = "460px", hover = hoverOpts(ns("s4_h"), delay = 40, nullOutside = TRUE)), uiOutput(ns("s4_tip"))),
                                                       p(class = "d1-note", "x = warehouse floor area (2021 value, fixed when the year changes) · y = monthly mean volume of the selected year · dashed line = trend line"),
                                                       uiOutput(ns("s4_ins")),
                                                       p(class = "d1-note", style = "margin:6px 0 0", "This shows a link, not a cause."))),
                                                
                                                # ---- Step 5: R/step5_forecast.R 모듈 (사전 계산된 data/forecast_results.rds만 사용) ----
                                                step(5, "Forecast", "Compare forecast models",
                                                     d1_panel(
                                                       h4("Forecast data scope"),
                                                       div(class = "bp-direction-row",
                                                           div(class = "bp-direction-item",
                                                               tags$b("Outbound"), p("Uses the existing outbound_monthly.csv without additional destination filtering.")),
                                                           div(class = "bp-direction-item",
                                                               tags$b("Inbound"), p("Uses 72 raw monthly files of daily records. Excludes parcels sent from Seoul (sender province code 11), then aggregates the remaining arrivals by month, district and item."))),
                                                       p(class = "d1-note", style = "margin:8px 0 0;",
                                                         "Unlike the original EDA inbound CSV, the forecasting inbound panel contains only arrivals from outside Seoul. The panel was built inside prepare_forecast.R; predictions and district-level monthly totals were saved in forecast_results.rds.")),
                                                     step5_ui(ns("step5"))),
                                                
                                                div(class = "bp-next bp-next-analysis",
                                                    div(h4("Can night-light images improve M1?"),
                                                        p("Warehouse area and item mix did not improve forecast accuracy. Data 2 tests whether night light adds information about district activity beyond past volume and the calendar.")),
                                                    div(class = "bp-next-actions",
                                                        actionButton(ns("open_data2"), "Explore Data 2 →", class = "bp-primary"),
                                                        if (d1_has_step6) actionButton(ns("open_allocation"),
                                                            "Open Staff Allocation", class = "bp-secondary")
                                                        else p(class = "d1-note", "Staff Allocation module is unavailable.")))
                                            ))),
                                        tags$script(HTML(d1_js)))
}

# ---------- E. Server ----------
data1_server <- function(id) moduleServer(id, function(input, output, session) {
  tip <- function(h, html) div(class = "d1-tip", HTML(html),
                               style = sprintf("left:%dpx;top:%dpx;", round(h$coords_css$x) + 14, round(h$coords_css$y) + 14))
  
  # 세 EDA 카드(Step 2~4)의 What we learned 맨 아래에 들어가는 안내 문구
  # ----- Step 1 -----
  s1 <- reactive(d1_data %>% filter(direction == input$s1_dir) %>% group_by(year, mon, ym) %>%
                   summarise(v = sum(volume), .groups = "drop") %>%
                   mutate(t = (year - min(d1_years)) * 12 + mon, pre = ym %in% d1_hol$pre_ym))
  output$s1_plot <- renderPlot(
    ggplot(s1(), aes(t, v)) + geom_line(colour = "#6b7280") +
      geom_point(aes(colour = pre), size = 2.4) +
      scale_colour_manual(values = c("TRUE" = "#f59e0b", "FALSE" = "#9ca3af"), guide = "none") +
      scale_x_continuous(breaks = (seq_along(d1_years) - 1) * 12 + 1, labels = d1_years) +
      scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
      labs(x = NULL, y = "Monthly volume", title = "Seoul total monthly volume") + d1_theme())
  output$s1_tip <- renderUI({
    h <- input$s1_h; req(h)
    p <- nearPoints(s1(), h, xvar = "t", yvar = "v", threshold = 15, maxpoints = 1); req(nrow(p) > 0)
    tip(h, sprintf("<b>%s</b> %s<br>Monthly volume <b>%s</b>", p$ym, ifelse(p$pre, "(pre-holiday month)", ""), d1_num(p$v)))
  })
  output$s1_ins <- renderUI({
    dir <- input$s1_dir
    ul  <- function(...) tags$ul(style = "padding-left:18px;margin:0", ...)
    tot <- function(dr) d1_data %>% filter(direction == dr) %>% group_by(year, ym) %>%
      summarise(v = sum(volume), .groups = "drop") %>% arrange(ym)
    swing <- function(dr) { x <- tot(dr)$v
    if (length(x) < 2) NA_real_ else mean(abs(diff(x) / head(x, -1))) * 100 }   # 전월 대비 평균 변동폭(%)
    M <- function(x) sprintf("%.1fM", x / 1e6)
    
    d <- tot(dir); req(nrow(d) > 0)
    yr  <- d %>% group_by(year) %>% summarise(m = mean(v), .groups = "drop")
    yhi <- yr[which.max(yr$m), ]; ylo <- yr[which.min(yr$m), ]
    mhi <- d[which.max(d$v), ];   mlo <- d[which.min(d$v), ]
    sw   <- swing(dir); sw_o <- swing("Outbound"); sw_i <- swing("Inbound")
    out_more <- isTRUE(sw_o > sw_i)
    
    see_ui <- ul(
      tags$li(sprintf("Monthly volume was highest in %d (average %s per month) and lowest in %d (%s).",
                      yhi$year, M(yhi$m), ylo$year, M(ylo$m))),
      if (nrow(yr) >= 2) {
        y1 <- yr[1, ]; y2 <- yr[nrow(yr), ]; chg <- (y2$m / y1$m - 1) * 100
        tags$li(sprintf("From %d to %d, the yearly average %s by %.1f%%.",
                        y1$year, y2$year, ifelse(chg >= 0, "rose", "fell"), abs(chg)))
      },
      tags$li(sprintf("The busiest month was %s (%s) and the quietest was %s (%s).",
                      mhi$ym, M(mhi$v), mlo$ym, M(mlo$v))),
      tags$li(sprintf("Volume moves by about %.1f%% from one month to the next. Outbound: %.1f%%, Inbound: %.1f%%.",
                      sw, sw_o, sw_i)))
    
    learned_ui <- ul(
      tags$li("The volume level shifts from year to year, so next month is likely to look like recent months. Past volume is the most basic information for the forecast."),
      tags$li("Volume also swings from month to month, so one month alone can mislead. The recent average and the same month last year help."),
      if (out_more) tags$li("Outbound swings more than inbound, so it may be harder to forecast."),
      tags$li("Link to Step 5: past volume became 3 variables: previous-month volume (", tags$code("lag1", .noWS = "outside"),
              "), 3-month average (", tags$code("roll3_mean", .noWS = "outside"), ") and same month last year (",
              tags$code("lag12", .noWS = "outside"), "). They are inputs to every model, and ",
              tags$code("lag12", .noWS = "outside"), " alone is the Baseline."))
    
    nxt <- if (is.finite(sw_o) && is.finite(sw_i))
      sprintf("Is past volume alone enough to forecast next month? Is %s, which swings more, harder to forecast than %s? (Checked in Step 5)",
              if (out_more) "outbound" else "inbound", if (out_more) "inbound" else "outbound")
    else "Is past volume alone enough to forecast next month? (Checked in Step 5)"
    
    d1_insight(
      "Follow the line over time. See whether the level stays flat or shifts between years, how much it jumps from month to month, and compare outbound with inbound.",
      see_ui, learned_ui, nxt)
  })
  
  # ----- Step 2: 자치구 × 품목 비중 히트맵 -----
  s2 <- reactive({
    d <- d1_data %>% filter(direction == input$s2_dir, year == as.integer(input$s2_year)) %>%
      group_by(district, item) %>% summarise(v = sum(volume), .groups = "drop") %>%
      group_by(district) %>% mutate(tot = sum(v), share = v / tot) %>% ungroup()
    validate(need(nrow(d) > 0, "No data for this selection."))
    # 품목 순서: 최신 연도(2023) 서울 평균 비중 순으로 고정 → 연도를 바꿔도 행이 움직이지 않음
    ord <- d1_data %>% filter(direction == input$s2_dir, year == max(d1_years)) %>%
      group_by(district, item) %>% summarise(v = sum(volume), .groups = "drop") %>%
      group_by(district) %>% mutate(share = v / sum(v)) %>% ungroup() %>%
      group_by(item) %>% summarise(m = mean(share)) %>% arrange(desc(m)) %>% pull(item)
    ord <- c(ord, setdiff(unique(as.character(d$item)), ord))   # 2023년에 없던 품목이 있어도 안 사라지게
    d$item <- factor(d$item, levels = rev(ord))                  # 비중이 큰 품목이 맨 위
    d$district <- factor(d$district, levels = d1_dist)
    d
  })
  output$s2_plot <- renderPlot(
    ggplot(s2(), aes(district, item, fill = share)) + geom_tile(colour = "white") +
      scale_x_discrete(labels = d1_dist_en) +
      scale_fill_gradient(low = "#fff7ee", high = "#c2410c", labels = percent_format(accuracy = 1), name = "Item share") +
      labs(x = NULL, y = NULL, title = sprintf("%s %s: item share by district", input$s2_year, input$s2_dir)) +
      d1_theme() + theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
  )
  output$s2_tip <- renderUI({
    h <- input$s2_h; req(h)
    p <- nearPoints(s2(), h, xvar = "district", yvar = "item", threshold = 30, maxpoints = 1); req(nrow(p) > 0)
    tip(h, sprintf("<b>%s · %s</b><br>Item volume %s<br>District total volume %s<br>Share <b>%.1f%%</b>",
                   d1_dist_en(p$district), p$item, d1_num(p$v), d1_num(p$tot), p$share * 100))
  })
  output$s2_ins <- renderUI(
    d1_insight(
      "Look for the dark cells. See whether the dark item differs by district or most districts look alike, and compare outbound with inbound.",
      tagList(
        tags$ul(style = "padding-left:18px;margin:0",
                tags$li(tags$strong("Outbound: "),
                        "In most districts Apparel has the top share (18 of 25 districts in 2023; Seoul average about 26%). The second and lower items (Living & Health, Food, Other, etc.) differ slightly by district. Some districts lean heavily on one item (용산구 Digital & Appliances 52%, 송파구 Food)."),
                tags$li(tags$strong("Inbound: "),
                        "In almost every district the order is Food → Apparel → Living & Health, and the differences between districts are small."))),
      tagList(
        tags$ul(style = "padding-left:18px;margin:0",
                tags$li("Inbound looks similar in every district, so item mix may tell little about one district from another."),
                tags$li("Outbound mix differs by district, and some districts lean on a single item. Even with the same total volume, the workload differs when the mix differs."),
                tags$li("However, this figure shows only the usual mix. It does not tell which item is growing."),
                tags$li("Link to Step 5: the item mix became 11 item-share variables (", tags$code("share_*", .noWS = "outside"),
                        "), each item's share of the district's volume over the previous 12 months. Only past months are used, so no future information leaks in. These variables are inputs to M2-2 and M3."),
                tags$li("Staff Allocation: the same item shares appear in the placement table as 'Top items' (the top 3 items over the past 12 months, with a note when an item is at least 1.5× the Seoul average). They are a reference for planning staff, not a forecast."))),
      "If we know the item mix, does the forecast of next month's total improve? In particular, for outbound where the mix differs by district, does M2-2 improve more over M1? (Checked in Step 5)")
  )
  
  # ----- Step 3: 달력 -----
  s3 <- reactive({
    d <- d1_data %>% filter(direction == input$s3_dir)
    if (input$s3_dist != "ALL") d <- d %>% filter(district == input$s3_dist)
    validate(need(nrow(d) > 0, "No data for this selection."))
    d %>% group_by(year, mon) %>% summarise(v = sum(volume), .groups = "drop") %>%
      arrange(year, mon) %>%
      mutate(yf = factor(year), ym = sprintf("%d-%02d", year, mon),
             chg = (v / dplyr::lag(v) - 1) * 100)          # 전월 대비 증감률(%) → hover에 표시
  })
  output$s3_plot <- renderPlot({
    d <- s3(); sel <- input$s3_year
    pal <- setNames(hcl.colors(length(d1_years), "Dark 3"), d1_years)
    p <- ggplot()
    if (sel == "ALL") {
      # 모든 연도: 선만 겹쳐서 표시 (연도별 14일 구간이 겹쳐 보이므로 음영은 숨김)
      p <- p + geom_line(data = d, aes(mon, v, colour = yf, group = yf), linewidth = 1) +
        geom_point(data = d, aes(mon, v, colour = yf), size = 2) +
        scale_colour_manual(values = pal, name = "Year")
    } else {
      # 선택한 연도: 색 선으로 강조, 나머지 연도는 연회색. 음영은 선택한 연도의 설날·추석만
      if (isTRUE(input$s3_show)) {
        p <- p + geom_rect(data = d1_hol[d1_hol$year == as.integer(sel), ],
                           aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = name), alpha = 0.18) +
          scale_fill_manual(values = c("설날" = "#f59e0b", "추석" = "#10b981"), name = "14 days before holiday")
      }
      other <- d[d$year != as.integer(sel), ]; cur <- d[d$year == as.integer(sel), ]
      p <- p + geom_line(data = other, aes(mon, v, group = yf), colour = "#d1d5db", linewidth = 0.7) +
        geom_point(data = other, aes(mon, v), colour = "#d1d5db", size = 1.6) +
        geom_line(data = cur, aes(mon, v, group = yf), colour = pal[[sel]], linewidth = 1.2) +
        geom_point(data = cur, aes(mon, v), colour = pal[[sel]], size = 2.6)
    }
    p + scale_x_continuous(breaks = 1:12, labels = month.abb, limits = c(0.5, 12.5), expand = c(0, 0)) +
      scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
      labs(x = NULL, y = "Monthly volume", title = sprintf("%s · %s · %s",
                                                           ifelse(input$s3_dist == "ALL", "All Seoul", input$s3_dist),
                                                           input$s3_dir,
                                                           ifelse(sel == "ALL", "All years", sel))) + d1_theme()
  })
  output$s3_tip <- renderUI({
    h <- input$s3_h; req(h)
    p <- nearPoints(s3(), h, xvar = "mon", yvar = "v", threshold = 15, maxpoints = 1); req(nrow(p) > 0)
    lab <- unname(d1_pre_lab[p$ym])
    tip(h, sprintf("<b>%s</b>%s<br>Monthly volume <b>%s</b>%s", p$ym,
                   if (!is.na(lab)) sprintf(" (14 days before %s mostly fall in this month)", lab) else "",
                   d1_num(p$v),
                   if (is.finite(p$chg)) sprintf("<br>vs. previous month <b>%+.1f%%</b>", p$chg) else ""))
  })
  output$s3_cap <- renderUI({
    sel <- input$s3_year
    if (sel == "ALL") {
      p(class = "d1-note", "Shading is hidden when all years are shown, because the 14-day windows of different years would overlap. Pick a year to see its windows.")
    } else {
      h <- d1_hol[d1_hol$year == as.integer(sel), ]; h <- h[order(h$date), ]
      p(class = "d1-note", sprintf("%s: ", sel),
        paste(sprintf("%s %s (shaded %s – %s)", h$name, d1_md(h$date), d1_md(h$start), d1_md(h$date - 1)), collapse = " · "))
    }
  })
  output$s3_ins <- renderUI({
    d <- d1_data
    if (input$s3_dist != "ALL") d <- d %>% filter(district == input$s3_dist)
    req(nrow(d) > 0)
    ul  <- function(...) tags$ul(style = "padding-left:18px;margin:0", ...)
    txt <- function(p) paste0(p$year, "-", sprintf("%02d", p$mon), collapse = ", ")
    
    # 1) 연도별 피크 달 (발송·도착 각각)
    mo <- d %>% group_by(direction, year, mon) %>% summarise(v = sum(volume), .groups = "drop")
    pk <- mo %>% group_by(direction, year) %>% slice_max(v, n = 1, with_ties = FALSE) %>% ungroup()
    po <- pk %>% filter(direction == "Outbound"); pn <- pk %>% filter(direction == "Inbound")
    both <- inner_join(po, pn, by = "year", suffix = c("_o", "_i"))
    n_same <- sum(both$mon_o == both$mon_i); n_both <- nrow(both)
    n_pkm  <- n_distinct(pk$mon)
    
    # 2) 달별 패턴: 각 해의 평균 대비 비율을 연도 평균낸 값 (가장 낮은 달·높은 달)
    si <- mo %>% group_by(direction, year) %>% mutate(r = v / mean(v)) %>% ungroup() %>%
      group_by(direction, mon) %>% summarise(r = mean(r), .groups = "drop")
    si_txt <- function(dir) {
      x <- si[si$direction == dir, ]
      if (nrow(x) == 0) return(NULL)
      lo <- x[which.min(x$r), ]; hi <- x[which.max(x$r), ]
      sprintf("%s: lowest in %s (%+.0f%% vs the yearly average), highest in %s (%+.0f%%).",
              dir, month.abb[lo$mon], (lo$r - 1) * 100, month.abb[hi$mon], (hi$r - 1) * 100)
    }
    
    # 3) 1월 → 2월 → 3월: 2월에 줄고 3월에 오른 해가 몇 번인지 (발송·도착 각각)
    fm <- mo %>% filter(mon %in% 1:3) %>% group_by(direction, year) %>%
      summarise(j = sum(v[mon == 1]), f = sum(v[mon == 2]), m = sum(v[mon == 3]), .groups = "drop") %>%
      filter(j > 0, f > 0, m > 0) %>% group_by(direction) %>%
      summarise(n = n(), dip = sum(f < j), up = sum(m > f), .groups = "drop")
    fo <- fm[fm$direction == "Outbound", ]; fi <- fm[fm$direction == "Inbound", ]
    has_fm <- nrow(fo) == 1 && nrow(fi) == 1
    
    # ② What we see
    see_ui <- ul(
      tags$li(tags$strong("Outbound peak month: "), txt(po)),
      tags$li(tags$strong("Inbound peak month: "), txt(pn)),
      if (n_both > 0) tags$li(tags$strong("Outbound vs inbound peak: "),
                              sprintf("In %d of %d years, the peak month is the same for outbound and inbound.", n_same, n_both)),
      tags$li(tags$strong("Month pattern (vs each year's average): "),
              tags$br(), si_txt("Outbound"), tags$br(), si_txt("Inbound")),
      if (has_fm) tags$li(tags$strong("Jan → Feb → Mar: "),
                          tags$br(), sprintf("Outbound: Jan→Feb fell in %d of %d years, Feb→Mar rose in %d of %d.", fo$dip, fo$n, fo$up, fo$n),
                          tags$br(), sprintf("Inbound: Jan→Feb fell in %d of %d years, Feb→Mar rose in %d of %d.", fi$dip, fi$n, fi$up, fi$n)))
    
    # ③ What we learned
    learn1 <- if (n_pkm > 1) sprintf("The busiest month changes from year to year (spread over %d different months), so the month alone ('which month is it?') cannot reliably time the surge.", n_pkm)
    else "The busiest month is the same every year, so under this selection the month alone may explain the big picture."
    learn2 <- if (!has_fm) NULL
    else {
      tot <- fo$n + fi$n
      dip <- (fo$dip + fi$dip) / tot; up <- (fo$up + fi$up) / tot
      if (dip >= 2/3 && up >= 2/3) "Volume tends to dip from January to February and recover in March in most years, so the calendar month carries some information about volume."
      else "The Jan–Feb–Mar pattern is not consistent across years, so the month pattern alone is not clear-cut."
    }
    learn3 <- if (n_both == 0) NULL
    else if (n_same == n_both) "Outbound and inbound peak in the same month in every year, so both directions get busy at the same time."
    else if (n_same * 3 >= n_both * 2) "Outbound and inbound peaks are mostly at similar times but not always the same, so check each direction separately."
    else "Outbound and inbound peak months often differ, so the two directions are hard to treat with the same monthly pattern."
    learned_ui <- ul(
      tags$li(learn1), if (!is.null(learn2)) tags$li(learn2), if (!is.null(learn3)) tags$li(learn3),
      tags$li("Based on the selected district and all years; results may change with other choices. The effect of calendar information is checked with the M1 error in Step 5."),
      tags$li("Link to Step 5: the calendar became 3 variables for the forecast month: the number of weekdays (", tags$code("n_weekdays", .noWS = "outside"),
              "), public holidays (", tags$code("n_holidays", .noWS = "outside"), "), and days within the 14 days before Seollal or Chuseok (",
              tags$code("n_pre_festival_days", .noWS = "outside"), "). They are inputs to M1, and therefore also to M2-1, M2-2 and M3."))
    
    d1_insight(
      "Compare the same month across years. See which months are high or low, whether the pattern repeats every year, and whether outbound and inbound peak in the same month. Pick a year to see its 14-day holiday windows.",
      see_ui,
      learned_ui,
      "How much better is the model that adds calendar information (설날/추석, holidays, number of weekdays) to past volume (M1) than the same month last year (Baseline)? (Checked in Step 5)")
  })
  
  # ----- Step 4: 창고 연면적 vs 월평균 물량 -----
  s4_make <- function(dir, yr) {                 # 구별 월평균 물량 + 창고 연면적(2021)
    d1_data %>% filter(direction == dir, year == as.integer(yr)) %>%
      group_by(district, ym) %>% summarise(v = sum(volume), .groups = "drop") %>%
      group_by(district) %>% summarise(avg = mean(v), .groups = "drop") %>%
      inner_join(d1_wh, by = "district") %>% filter(area > 0, avg > 0)
  }
  s4 <- reactive({
    validate(need(!is.null(d1_wh),
                  "Warehouse floor-area file not found. Put a csv whose name contains 'warehouse' or '창고' (with district and floor-area columns) in the working folder or the data folder."))
    d <- s4_make(input$s4_dir, input$s4_year)
    validate(need(nrow(d) >= 3, "Too few districts overlap between the warehouse data and the volume data. Please check the district names."))
    d
  })
  s4_rho <- function(d) suppressWarnings(cor(d$area, d$avg, method = "spearman"))
  
  output$s4_rho <- renderUI({
    d <- s4()
    # 추세선(선형 회귀)의 통계량: 로그 보기를 켰으면 점선과 같은 로그-로그 기준
    fit <- if (isTRUE(input$s4_log)) lm(log10(avg) ~ log10(area), data = d) else lm(avg ~ area, data = d)
    sm  <- summary(fit)
    pv  <- sm$coefficients[2, 4]
    pv_txt <- if (pv < 0.001) "< 0.001" else sprintf("%.3f", pv)
    div(style = "margin-bottom:6px",
        span(class = "d1-fact", tags$b(sprintf("Rank correlation (Spearman): %.2f", s4_rho(d)))),
        span(class = "d1-note", sprintf("%d dots", nrow(d))),
        div(class = "d1-note", style = "font-size:12px;margin-top:2px",
            sprintf("Trend line (linear fit%s): R² = %.2f · p-value = %s",
                    if (isTRUE(input$s4_log)) " on log–log axes" else "", sm$r.squared, pv_txt)))
  })
  output$s4_plot <- renderPlot({
    d <- s4()
    p <- ggplot(d, aes(area, avg)) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#9ca3af", linetype = "dashed", linewidth = 0.8) +
      geom_point(colour = "#c2410c", size = 3, alpha = 0.85) +
      geom_text(aes(label = district), size = 3, vjust = -1, colour = "#6b7280", check_overlap = TRUE)
    if (isTRUE(input$s4_log)) {
      p <- p + scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
        scale_y_log10(labels = label_number(scale_cut = cut_short_scale()))
    } else {
      p <- p + scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
        scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()))
    }
    p + labs(x = "Warehouse floor area (2021)", y = "Monthly mean volume",
             title = sprintf("%s %s: warehouse floor area vs monthly mean volume", input$s4_year, input$s4_dir)) +
      d1_theme() + theme(panel.grid.major.x = element_line(colour = "#e5e7eb"))
  })
  output$s4_tip <- renderUI({
    h <- input$s4_h; req(h)
    p <- nearPoints(s4(), h, xvar = "area", yvar = "avg", threshold = 20, maxpoints = 1); req(nrow(p) > 0)
    tip(h, sprintf("<b>%s</b><br>Warehouse floor area %s<br>Monthly mean volume %s", p$district, d1_num(p$area), d1_num(p$avg)))
  })
  output$s4_ins <- renderUI({
    d <- s4(); rho <- s4_rho(d)
    ul <- function(...) tags$ul(style = "padding-left:18px;margin:0", ...)
    
    # 발송·도착 비교 (선택한 연도 기준)
    r_o <- tryCatch(s4_rho(s4_make("Outbound", input$s4_year)), error = function(e) NA_real_)
    r_i <- tryCatch(s4_rho(s4_make("Inbound",  input$s4_year)), error = function(e) NA_real_)
    has_both <- is.finite(r_o) && is.finite(r_i)
    
    # 추세선에서 가장 멀리 떨어진 구 (로그 보기를 켰으면 로그 기준)
    fit <- if (isTRUE(input$s4_log)) lm(log10(avg) ~ log10(area), data = d) else lm(avg ~ area, data = d)
    res <- resid(fit)
    hi <- d$district[which.max(res)]; lo <- d$district[which.min(res)]
    
    see_ui <- ul(
      tags$li(tags$strong(sprintf("%d %s: ", as.integer(input$s4_year), input$s4_dir)),
              sprintf("rank correlation %.2f (%d dots).", rho, nrow(d))),
      if (has_both) tags$li(tags$strong("Outbound vs inbound: "), sprintf("outbound %.2f, inbound %.2f.", r_o, r_i)),
      tags$li(tags$strong("Districts far from the trend line: "),
              sprintf("%s (more volume than its warehouse size suggests), %s (less volume than its warehouse size suggests).", hi, lo)))
    
    learn1 <- if (!is.finite(rho)) "The correlation could not be computed."
    else if (rho >= 0.6) "Districts with bigger warehouses clearly tend to have more volume. Warehouse floor area can be read as information about a district's basic size."
    else if (rho >= 0.3) "Districts with bigger warehouses tend to have more volume, but the pattern is not clear-cut. Floor area seems to tell only part of a district's basic size."
    else if (rho > -0.3) "The link between warehouse size and volume is weak, so warehouse size alone can hardly explain volume."
    else "Districts with bigger warehouses tend to have less volume, so warehouse size alone cannot explain volume."
    learn2 <- if (!has_both) NULL
    else if (abs(r_o - r_i) < 0.2) "The strength of the link is similar for outbound and inbound."
    else sprintf("The strength of the link differs between outbound and inbound (stronger for %s).", ifelse(r_o > r_i, "outbound", "inbound"))
    learned_ui <- ul(
      tags$li(learn1), if (!is.null(learn2)) tags$li(learn2),
      tags$li("Districts far from the trend line may be driven by reasons other than warehouse size (item mix, population, etc.)."),
      tags$li("Link to Step 5: each district's 2021 warehouse floor area (", tags$code("warehouse_area_m2", .noWS = "outside"),
              ") is used as a fixed district attribute in M2-1 and M3."))
    
    d1_insight(
      "See whether the dots rise toward the upper right. Find the districts far from the line, and compare outbound and inbound and different years.",
      see_ui, learned_ui,
      "If we add warehouse floor area, does the forecast get better than using past volume alone? If past volume already contains a district's size, M2-1 may not improve over M1. (Checked in Step 5 with M2-1)")
  })
  
  # ----- Step 5: Forecast 모듈 (UI의 ns("step5")와 같은 id, 재학습 없이 RDS만 읽음) -----
  step5_server("step5", rds_path = d1_rds_path)
  
})

# The allocation tab shares the same parcel data and RDS as Data 1.
allocation_ui <- function(id) {
  if (d1_has_step6) step6_ui(id)
  else div(class = "bp-allocation-root", h1("Staff Allocation"),
           p("Place step6_decision.R in R/ and restart the app."))
}

allocation_server <- function(id) {
  if (!d1_has_step6) return(invisible(NULL))
  item_ko <- setNames(names(d1_item_en), unname(d1_item_en))
  vol <- d1_data
  vol$item <- ifelse(vol$item %in% names(item_ko),
                     unname(item_ko[vol$item]), vol$item)
  step6_server(id, vol_data = vol, rds_path = d1_rds_path)
}
