# ============================================================
# R/tab_pca.R  -  PCA 탭
# 규칙: 함수 이름 두 개(pca_ui, pca_server)와 id 사용법은 바꾸지 마세요.
#       이 파일 안에서만 작업하면 됩니다.
#
# 필요 패키지: shiny, plotly, magick
# 필요 파일  : data/pca_model.rds, data/pca_eval_cache.rds (prepare_pca_eval.R로 생성),
#              data/shoes/0001.png ..., data/selfcheck/labels.csv (선택)
# 성능 원칙  : 앱 안에서는 prcomp()/Validation 반복을 절대 하지 않음.
#              무거운 평가는 캐시에서 '조회'만, 실시간 계산은 사진 1장의 사영·거리뿐.
# ============================================================

library(shiny)
library(plotly)

# ---- 데이터/모델 1회 로드 (함수 밖 → 앱 시작 시 한 번만 실행, 모든 세션이 공유) ----
PCA_DIR     <- "data"
pca_model   <- readRDS(file.path(PCA_DIR, "pca_model.rds"))
pca_eval    <- readRDS(file.path(PCA_DIR, "pca_eval_cache.rds"))
pca_meta    <- pca_model$meta
pca_cats    <- pca_eval$categories
pca_metrics <- pca_eval$metrics                                 # c(cosine = "Cosine", ...)
pca_metric_choices <- setNames(names(pca_metrics), pca_metrics)
pca_lambda  <- pca_model$pca$sdev^2                             # PC별 분산 λ_k
pca_evr     <- cumsum(pca_lambda[seq_len(pca_model$n_pc)]) / pca_model$total_variance  # 누적 EVR
pca_x_t     <- t(pca_model$pca$x)                               # [150 × 2000] 카탈로그 점수 (전치해 두면 거리 계산이 빠름)
pca_cat_cols    <- setNames(c("#4C78A8", "#F58518", "#54A24B", "#E45756")[seq_along(pca_cats)], pca_cats)
pca_metric_cols <- c(cosine = "#2563eb", euclidean = "#f59e0b", manhattan = "#10b981", std_euclidean = "#a855f7")

pca_sc <- local({                                               # Self-check 라벨 (없으면 NULL)
  f <- Filter(file.exists, file.path(PCA_DIR, "selfcheck", c("labels.csv", "label.csv")))
  if (length(f)) utils::read.csv(f[1], stringsAsFactors = FALSE) else NULL
})

# ============================================================
# CSS & JS (tab_data2.R과 동일한 회색 톤 대시보드, .pca- 접두사로 충돌 방지)
# ============================================================
.pca_css <- "
.pca-root { --bg:#f3f4f6; --card:#ffffff; --line:#e5e7eb; --ink:#111827;
            --muted:#6b7280; --soft:#f9fafb; --dark:#1f2937; --mid:#374151;
            background: var(--bg); color: var(--ink); border-radius: 16px;
            padding: 20px; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI',
            'Pretendard', 'Apple SD Gothic Neo', 'Malgun Gothic', Roboto, sans-serif;
            line-height: 1.5; }
html { scroll-behavior: smooth; }

/* ---------- Hero ---------- */
.pca-hero { background: linear-gradient(135deg, #111827 0%, #374151 100%);
            color: #fff; border-radius: 16px; padding: 28px 32px; margin-bottom: 20px; }
.pca-hero-eyebrow { font-size: 12px; letter-spacing: .14em; color: #9ca3af; font-weight: 600; }
.pca-hero h1 { margin: 4px 0 6px; font-size: 32px; font-weight: 700; color: #fff; }
.pca-hero p  { margin: 0 0 20px; color: #d1d5db; max-width: 680px; }
.pca-kpis { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; }
.pca-kpi  { background: rgba(255,255,255,.08); border: 1px solid rgba(255,255,255,.12);
            border-radius: 12px; padding: 12px 16px; }
.pca-kpi-l { font-size: 12px; color: #9ca3af; }
.pca-kpi-v { font-size: 26px; font-weight: 700; line-height: 1.2; }

/* ---------- Sticky Rail + Main ---------- */
.pca-layout { display: flex; gap: 20px; align-items: flex-start; }
.pca-rail   { position: sticky; top: 72px; width: 200px; flex: none;
              background: var(--card); border: 1px solid var(--line);
              border-radius: 14px; padding: 10px; }
.pca-rail-title { font-size: 11px; letter-spacing: .1em; color: var(--muted);
                  font-weight: 700; padding: 6px 10px; }
.pca-rail a { display: flex; align-items: center; gap: 10px; padding: 8px 10px;
              border-radius: 8px; color: var(--mid); text-decoration: none; font-size: 14px; }
.pca-rail a:hover { background: var(--soft); }
.pca-rail a .n { width: 22px; height: 22px; border-radius: 50%; flex: none;
                 background: var(--line); color: var(--mid); font-size: 12px;
                 font-weight: 700; display: grid; place-items: center; }
.pca-rail a.active { background: #f3f4f6; color: var(--ink); font-weight: 600; }
.pca-rail a.active .n { background: var(--ink); color: #fff; }
.pca-main { flex: 1; min-width: 0; }

/* ---------- Step Header ---------- */
.pca-step { margin-bottom: 36px; scroll-margin-top: 72px; }
.pca-eyebrow { display: flex; align-items: center; gap: 8px; margin-bottom: 4px; }
.pca-num  { font-size: 12px; font-weight: 700; letter-spacing: .1em; color: var(--muted); }
.pca-tag  { font-size: 11px; font-weight: 600; color: var(--mid); background: #e5e7eb;
            border-radius: 999px; padding: 2px 9px; }
.pca-h    { margin: 0 0 6px; font-size: 24px; font-weight: 700; color: var(--ink); }
.pca-lede { color: var(--muted); margin: 0 0 14px; max-width: 760px; }

/* ---------- Panels & Grids ---------- */
.pca-panel { background: var(--card); border: 1px solid var(--line); border-radius: 14px;
             padding: 18px 20px; box-shadow: 0 1px 2px rgba(17,24,39,.04); margin-bottom: 14px; }
.pca-panel h4 { margin: 0 0 10px; font-size: 16px; font-weight: 700; color: var(--ink); }
.pca-two   { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; }
.pca-note  { color: var(--muted); font-size: 13px; margin: 0; }
.pca-grow  { flex: 1; min-width: 180px; }

/* Pipeline Flow */
.pca-flow { display: flex; flex-wrap: wrap; align-items: stretch; gap: 8px; }
.pca-flow .it { flex: 1; min-width: 150px; background: var(--soft); border: 1px solid var(--line);
                border-radius: 10px; padding: 10px 12px; font-size: 13px; color: var(--mid); }
.pca-flow .it b { display: block; font-size: 11px; letter-spacing: .06em; color: var(--muted);
                  text-transform: uppercase; margin-bottom: 3px; }

/* ---------- Toolbar ---------- */
.pca-toolbar { display: flex; flex-wrap: wrap; gap: 14px 24px; align-items: flex-end;
               padding-bottom: 14px; margin-bottom: 16px; border-bottom: 1px solid var(--line); }
.pca-toolbar .form-group { margin: 0; }
.pca-toolbar .control-label {
  display: block; font-size: 11px; font-weight: 700; letter-spacing: .06em;
  text-transform: uppercase; color: var(--muted); margin-bottom: 6px; }
.pca-toolbar .shiny-input-container { margin-bottom: 0; }

/* Segmented Radio Buttons */
.pca-seg .shiny-options-group { display: inline-flex; background: #e5e7eb;
                                padding: 3px; border-radius: 10px; }
.pca-seg .radio-inline { margin: 0 !important; padding: 0 !important; }
.pca-seg .radio-inline input { position: absolute; opacity: 0; pointer-events: none; }
.pca-seg .radio-inline span { display: inline-block; padding: 5px 13px; border-radius: 8px;
                              font-size: 13px; font-weight: 600; color: var(--muted); cursor: pointer; }
.pca-seg .radio-inline input:checked + span { background: #fff; color: var(--ink);
                                              box-shadow: 0 1px 3px rgba(0,0,0,.15); }

/* Action Button */
.pca-btn { background: var(--dark) !important; color: #fff !important; border: none !important;
           border-radius: 8px !important; font-weight: 600 !important; padding: 8px 18px !important; }
.pca-btn:hover { background: var(--ink) !important; }

/* ---------- Table ---------- */
.pca-tbl { border: 1px solid var(--line); border-radius: 10px; overflow: auto; }
.pca-tbl table { width: 100%; margin: 0; font-size: 13px; }
.pca-tbl th { background: #f3f4f6; font-weight: 700; color: var(--mid); }
.pca-tbl th, .pca-tbl td { padding: 7px 10px !important; text-align: center; }
/* 표가 상자 폭을 꽉 채우게 한다. shiny가 table에 width:auto를 직접 넣으므로 !important가 필요하다 */
.pca-tbl .shiny-html-output { width: 100%; }
.pca-tbl table { width: 100% !important; margin: 0 !important; }

/* ---------- Concept & Insight Card ---------- */
.pca-insight { margin-top: 14px; background: var(--soft); border: 1px solid var(--line);
               border-radius: 12px; padding: 14px; }
.pca-insight-t { font-size: 11px; letter-spacing: .1em; font-weight: 700; color: var(--muted);
                 margin-bottom: 10px; }
.pca-grid { display: grid; grid-template-columns: 1fr 2fr; gap: 10px; }
.pca-cell { background: #fff; border: 1px solid var(--line); border-top: 3px solid var(--dark);
            border-radius: 10px; padding: 12px 14px; font-size: 14px; }
.pca-cell-h { font-size: 12px; font-weight: 700; color: var(--mid); margin-bottom: 6px;
              display: flex; align-items: center; }
.pca-cn { display: inline-grid; place-items: center; width: 18px; height: 18px;
          border-radius: 50%; background: var(--dark); color: #fff; font-size: 11px;
          font-weight: 700; margin-right: 6px; flex: none; }
.pca-cell ul { margin: 4px 0 0; padding-left: 18px; }
.pca-cell li { margin-bottom: 4px; }

/* ---------- Responsive ---------- */
@media (max-width: 980px) {
  .pca-rail { display: none; }
  .pca-kpis, .pca-two, .pca-grid { grid-template-columns: 1fr; }
}
"

.pca_js <- "
(function () {
  var links = Array.prototype.slice.call(document.querySelectorAll('.pca-rail a'));
  var secs  = document.querySelectorAll('.pca-step');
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

# ============================================================
# 헬퍼 (다른 탭과 이름 충돌 방지를 위해 .pca_ 접두사)
# ============================================================
.pca_shoe_path <- function(id) file.path(PCA_DIR, "shoes", sprintf("%04d.png", as.integer(id)))
.pca_sc_path <- function(photo) {
  p <- file.path(PCA_DIR, "selfcheck", photo)
  if (!file.exists(p)) { alt <- Sys.glob(paste0(p, ".*")); if (length(alt)) p <- alt[1] }
  p
}

# 이미지 → 4096 벡터 (Grayscale, 64×64, 0~255, row-major) : Project 2와 동일한 전처리
.pca_read <- function(path) {
  img <- magick::image_resize(magick::image_convert(magick::image_read(path), colorspace = "gray"), "64x64!")
  as.numeric(t(matrix(as.integer(magick::image_data(img, channels = "gray")), 64, 64)))
}

# 사영: z = (x - μ) V      (μ = 카탈로그 평균 이미지, V = 회전행렬 4096×150)
.pca_project <- function(v) as.numeric((v - pca_model$pca$center) %*% pca_model$pca$rotation)
# 복원: x̂ = μ + z_{1:K} V_{1:K}ᵀ
.pca_rebuild <- function(s, K) as.numeric(pca_model$pca$center + pca_model$pca$rotation[, seq_len(K), drop = FALSE] %*% s[seq_len(K)])

# K차원 PC 공간에서 2000개 카탈로그까지의 거리
.pca_dist <- function(s, K, metric) {
  Ct <- pca_x_t[seq_len(K), , drop = FALSE]; q <- s[seq_len(K)]; D <- Ct - q
  switch(metric,
         cosine        = 1 - colSums(Ct * q) / pmax(sqrt(colSums(Ct^2) * sum(q^2)), .Machine$double.eps),
         euclidean     = sqrt(colSums(D^2)),
         manhattan     = colSums(abs(D)),
         std_euclidean = sqrt(colSums(D^2 / pca_lambda[seq_len(K)])))
}

# Top5 다수결 (동점 → 가장 가까운 신발의 카테고리)
.pca_vote <- function(cat) { tab <- table(cat); cat[cat %in% names(tab)[tab == max(tab)]][1] }

# 사진 1장 검색: 사영 → 거리 → Top n → 예측
.pca_search <- function(v, K, metric, exclude = NULL, n = 5L) {
  s <- .pca_project(v); d <- .pca_dist(s, K, metric)
  if (length(exclude)) d[pca_meta$id %in% exclude] <- Inf
  o <- order(d, method = "radix")[seq_len(n)]
  top <- data.frame(id = pca_meta$id[o], category = pca_meta$category[o], distance = d[o])
  list(scores = s, rebuilt = .pca_rebuild(s, K), top = top, pred = .pca_vote(top$category))
}

# 변형 (prepare_pca_eval.R의 sweep과 같은 정의)
.pca_clip   <- function(v) pmin(255, pmax(0, v))
.pca_bright <- function(v, d) .pca_clip(v + d)
.pca_noise  <- function(v, sd) if (sd > 0) .pca_clip(v + rnorm(length(v), 0, sd)) else v
.pca_shift  <- function(v, dx = 0L, dy = 0L) {
  if (dx == 0 && dy == 0) return(v)
  m <- matrix(v, 64, 64, byrow = TRUE)
  out <- matrix(stats::median(c(m[1, ], m[64, ], m[, 1], m[, 64])), 64, 64)
  r <- max(1, 1 - dy):min(64, 64 - dy); c <- max(1, 1 - dx):min(64, 64 - dx)
  out[r + dy, c + dx] <- m[r, c]
  as.numeric(t(out))
}

# 이미지 여러 장을 한 줄로 그리기 (err = TRUE면 오차 히트맵, 0~128 고정 스케일)
.pca_draw_row <- function(vecs, titles, err = rep(FALSE, length(vecs))) {
  op <- par(mfrow = c(1, length(vecs)), mar = c(0.3, 0.3, 2.5, 0.3), cex = 1); on.exit(par(op))
  for (i in seq_along(vecs)) {
    m <- matrix(vecs[[i]], 64, 64, byrow = TRUE)
    col <- if (err[i]) grDevices::hcl.colors(129, "Inferno")[1 + round(pmin(m, 128))] else grDevices::gray(.pca_clip(m) / 255)
    plot.new(); plot.window(c(0, 1), c(0, 1), asp = 1)
    rasterImage(as.raster(matrix(col, 64, 64)), 0, 0, 1, 1, interpolate = FALSE)
    title(titles[i], cex.main = 0.95, font.main = 1)
  }
}

# UI 도우미 (tab_data2.R과 동일한 구조)
.pca_kpi <- function(label, value) {
  div(class = "pca-kpi", div(class = "pca-kpi-l", label), div(class = "pca-kpi-v", value))
}
.pca_section <- function(id, num, tag, title, ..., lede = NULL) {
  div(class = "pca-step", id = id,
      div(class = "pca-eyebrow",
          span(class = "pca-num", paste("STEP", num)),
          span(class = "pca-tag", tag)),
      h3(class = "pca-h", title),
      if (!is.null(lede)) p(class = "pca-lede", lede),
      ...)
}
.pca_panel   <- function(...) div(class = "pca-panel", ...)
.pca_toolbar <- function(...) div(class = "pca-toolbar", ...)

# Concept + Insight 카드 (tab_data2.R의 .d2-insight 스타일)
.pca_card <- function(out_id, concept) {
  div(class = "pca-insight",
      div(class = "pca-insight-t", "CONCEPT & INSIGHT"),
      div(class = "pca-grid",
          div(class = "pca-cell",
              div(class = "pca-cell-h", span(class = "pca-cn", 1), "Concept"),
              p(style = "margin:0;", HTML(concept))),
          div(class = "pca-cell",
              div(class = "pca-cell-h", span(class = "pca-cn", 2), "Insight"),
              uiOutput(out_id))))
}
.pca_ins <- function(...) tags$ul(lapply(c(...), function(x) tags$li(HTML(x))))
.pca_vline <- function(x) list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = "gray"))
.pca_pct <- function(x, d = 2) sprintf(paste0("%.", d, "f%%"), 100 * x)

# ---- 화면 (UI) ----
pca_ui <- function(id) {
  ns <- NS(id)
  
  k_slider   <- function(inp, lab = "K (Number of PCs)", w = "220px") {
    sliderInput(ns(inp), lab, 1, pca_eval$K_max, pca_eval$K_default, step = 1, width = w)
  }
  metric_sel <- function(inp, w = "180px") selectInput(ns(inp), "Distance metric", pca_metric_choices, "cosine", width = w)
  cat_choices <- setNames(pca_meta$id, sprintf("%04d (%s)", pca_meta$id, pca_meta$category))
  src_choices <- c("Catalogue" = "catalogue", if (!is.null(pca_sc)) c("Self-check" = "selfcheck"), "Upload" = "upload")
  
  nav_link <- function(key, num, label, active = FALSE) {
    tags$a(href = paste0("#", ns(key)), class = if (active) "active",
           span(class = "n", num), label)
  }
  
  tagList(
    tags$style(HTML(.pca_css)),
    
    div(class = "pca-root",
        
        # ---------- Hero 배너 ----------
        div(class = "pca-hero",
            h1("PCA Shoe Search & Evaluation"),
            p("Image retrieval and model evaluation using principal components."),
            div(class = "pca-kpis",
                .pca_kpi("Catalogue Images", format(nrow(pca_meta), big.mark = ",")),
                .pca_kpi("Categories", length(pca_cats)),
                .pca_kpi("Pixels per Image", "4,096"),
                .pca_kpi("Default / Max K", sprintf("%d / %d", pca_eval$K_default, pca_eval$K_max)))),
        
        div(class = "pca-layout",
            
            # ---------- 좌측 고정 스텝 목차 ----------
            div(class = "pca-rail",
                div(class = "pca-rail-title", "STEPS"),
                nav_link("p1", 1, "Concept & Search", active = TRUE),
                nav_link("p2", 2, "Why Cosine & K=40?"),
                nav_link("p3", 3, "Confusion & Errors"),
                nav_link("p4", 4, "Robustness Test")),
            
            div(class = "pca-main",
                
                # ================= Step 1. Concept & Interactive Search =================
                .pca_section(ns("p1"), 1, "Interactive", "Concept & Interactive Search",
                             lede = "Project a shoe image onto K principal components, reconstruct it, and retrieve the 5 closest catalogue matches.",
                             
                             .pca_panel(
                               div(class = "pca-workbench",
                                   div(class = "pca-settings",
                                       h4("Search settings"),
                                       div(class = "pca-seg",
                                           radioButtons(ns("source"), "Input photo", src_choices, inline = TRUE)),
                                       conditionalPanel("input.source == 'catalogue'", ns = ns,
                                                        selectizeInput(ns("cat_id"), "Catalogue ID", cat_choices, width = "100%")),
                                       conditionalPanel("input.source == 'selfcheck'", ns = ns,
                                                        selectInput(ns("sc_photo"), "Self-check photo",
                                                                    if (is.null(pca_sc)) character(0) else pca_sc$photo, width = "100%")),
                                       conditionalPanel("input.source == 'upload'", ns = ns,
                                                        fileInput(ns("upload"), "Upload image",
                                                                  accept = c("image/png", "image/jpeg"), width = "100%")),
                                       k_slider("k", w = "100%"),
                                       metric_sel("metric", w = "100%"),
                                       actionButton(ns("run"), "Run search", class = "pca-btn")),
                                   div(class = "pca-results",
                                       div(class = "pca-result-group",
                                           h4("Original · Reconstruction · Error"),
                                           plotOutput(ns("recon"), height = "235px")),
                                       div(class = "pca-result-group",
                                           h4("Top 5 Matches"),
                                           plotOutput(ns("top5"), height = "210px")))),
                               .pca_card(ns("ins1"), "Small K captures only coarse silhouettes; larger K restores finer details. Similarity search operates in the K-dimensional PC score space rather than raw pixels.")),
                             .pca_panel(
                               h4("PCA Search Pipeline"),
                               div(class = "pca-flow",
                                   div(class = "it", tags$b("1. Vectorize"), "Grayscale 64×64 → 4,096-dim pixel vector x (0–255)"),
                                   div(class = "it", tags$b("2. Project"), "z = (x − μ)V", tags$sub("K"), " → compress to K PC scores"),
                                   div(class = "it", tags$b("3. Retrieve"), "Compute distance in K-dim PC space → Top 5 nearest shoes"),
                                   div(class = "it", tags$b("4. Predict"), "Top 5 majority vote (ties broken by closest shoe)"),
                                   div(class = "it", tags$b("5. Reconstruct"), "x̂ = μ + zV", tags$sub("K"), tags$sup("T"), " → inspect |x − x̂|")))
                ),
                
                # ================= Step 2. Why Cosine & K=40? =================
                .pca_section(ns("p2"), 2, "Evaluation", "Why Cosine & K=40?",
                             lede = "Compare validation accuracy across four distance metrics and inspect how much pixel variance K components explain.",
                             
                             .pca_panel(
                               .pca_toolbar(
                                 k_slider("k_ev", "Inspect K", w = "260px"),
                                 div(class = "pca-grow pca-note",
                                     "Displays pre-computed Train (1,600) / Validation (400) results from cache (no real-time recomputation).")),
                               
                               div(class = "bp-chart-comparison",
                                   div(class = "bp-chart-unit",
                                       h4("Validation accuracy by K"),
                                       plotlyOutput(ns("acc_plot"), height = "340px")),
                                   div(class = "bp-chart-unit",
                                       h4("Cumulative explained variance (EVR)"),
                                       plotlyOutput(ns("evr_plot"), height = "340px"))),
                               .pca_card(ns("ins2"), "EVR = Σ<sub>k≤K</sub> λ<sub>k</sub> / Total Variance. Higher explained variance does not always improve classification, as trailing PCs often add texture noise that blurs distances."))
                ),
                
                # ================= Step 3. Confusion Matrix & Error Analysis =================
                .pca_section(ns("p3"), 3, "Error Analysis", "Confusion Matrix & Error Analysis",
                             lede = "Examine which categories overlap in PC space and inspect individual misclassified validation cases.",
                             
                             .pca_panel(
                               .pca_toolbar(
                                 k_slider("k_cm"),
                                 metric_sel("metric_cm"),
                                 selectInput(ns("mis_id"), "Misclassified case (Actual → Predicted)", character(0), width = "280px")),
                               
                               div(class = "pca-two",
                                   div(
                                     h4("Confusion Matrix (Row-Normalized, Counts Shown)"),
                                     plotlyOutput(ns("cm_plot"), height = "320px")),
                                   div(
                                     h4("Per-Category Precision / Recall / F1"),
                                     div(class = "pca-tbl", tableOutput(ns("prf"))))),
                               
                               div(class = "pca-two", style = "margin-top: 18px;",
                                   div(
                                     h4("Misclassification: Actual vs. Top-1 Mismatch"),
                                     plotOutput(ns("mis_imgs"), height = "250px")),
                                   div(
                                     h4("PC1–PC2 Score Map (Train PCA)"),
                                     plotlyOutput(ns("score_map"), height = "320px"))),
                               
                               .pca_card(ns("ins3"), "Precision = TP/(TP+FP), Recall = TP/(TP+FN), F1 = 2PR/(P+R). Off-diagonal entries in the confusion matrix reveal which category pairs overlap in PC space."))
                ),
                
                # ================= Step 4. Robustness Stress Test =================
                .pca_section(ns("p4"), 4, "Stress Test", "Robustness Stress Test",
                             lede = "Perturb a catalogue image with brightness, noise, or spatial shifts to test how sensitive pixel-based PCA is.",
                             
                             .pca_panel(
                               div(class = "pca-test-heading",
                                   h4("Interactive image stress test"),
                                   p("Choose a catalogue image and settings, then apply the perturbation.")),
                               div(class = "pca-workbench pca-robust-workbench",
                                   div(class = "pca-settings",
                                       div(class = "pca-rb-primary",
                                           selectizeInput(ns("rb_id"), "Catalogue ID", cat_choices, width = "100%"),
                                           k_slider("rb_k", w = "100%"),
                                           metric_sel("rb_metric", w = "100%"),
                                           div(class = "pca-rb-action",
                                               actionButton(ns("rb_run"), "Apply & compare", class = "pca-btn"))),
                                       div(class = "pca-rb-perturbations",
                                           sliderInput(ns("rb_bright"), "Brightness Δ", -100, 100, 0, step = 10, width = "100%"),
                                           sliderInput(ns("rb_noise"), "Gaussian noise σ", 0, 100, 0, step = 5, width = "100%"),
                                           sliderInput(ns("rb_dx"), "Horizontal shift dx (px)", -10, 10, 0, step = 1, width = "100%"),
                                           sliderInput(ns("rb_dy"), "Vertical shift dy (px)", -10, 10, 0, step = 1, width = "100%"))),
                                   div(class = "pca-results",
                                       uiOutput(ns("rb_applied")),
                                       div(class = "pca-result-group",
                                           h4("Original vs. perturbed"),
                                           plotOutput(ns("rb_imgs"), height = "270px")),
                                       div(class = "pca-rb-live-insight",
                                           h4("Applied test result"),
                                           uiOutput(ns("ins4")))))),
                             .pca_panel(
                               div(class = "pca-fixed-eval",
                                   div(class = "pca-fixed-heading",
                                       div(h4("Validation sensitivity curves"),
                                           p("Precomputed evaluation · unaffected by the interactive settings above.")),
                                       div(class = "pca-fixed-meta",
                                           span(sprintf("n = %d", length(pca_eval$val_id))),
                                           span("Cosine"),
                                           span(sprintf("K = %d", pca_eval$K_robust)))),
                                   plotlyOutput(ns("rb_sweep"), height = "390px"),
                                   div(class = "pca-fixed-explanation",
                                       div(h4("Validation findings"), uiOutput(ns("ins4_fixed"))),
                                       div(h4("Interpretation"),
                                           p("Pixel-based PCA compares fixed pixel coordinates. Even small shifts can alter the PC scores."),
                                           p("Potential fixes: bounding-box alignment, shift data augmentation, or shift-invariant features (e.g., CNN, HOG).")))))
                )
            )
        )
    ),
    
    NULL
  )
}

# ---- 계산 (server) ----
pca_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # ===== 1. Search =====
    q1 <- eventReactive(input$run, {
      id <- NULL; truth <- NA_character_
      if (input$source == "catalogue") {
        id <- as.integer(input$cat_id); path <- .pca_shoe_path(id)
        truth <- pca_meta$category[pca_meta$id == id]
      } else if (input$source == "selfcheck") {
        validate(need(nzchar(input$sc_photo), "Please select a self-check photo."))
        path <- .pca_sc_path(input$sc_photo); truth <- pca_sc$category[pca_sc$photo == input$sc_photo][1]
      } else {
        validate(need(input$upload, "Please upload an image and click Run search."))
        path <- input$upload$datapath
      }
      v <- tryCatch(.pca_read(path), error = function(e) NULL)
      validate(need(v, "Failed to read the image file."))
      c(.pca_search(v, input$k, input$metric, id), list(v = v, truth = truth, K = input$k, metric = input$metric))
    }, ignoreNULL = FALSE)
    
    output$recon <- renderPlot({
      r <- q1(); rb <- .pca_clip(r$rebuilt)
      .pca_draw_row(list(r$v, rb, abs(r$v - rb)),
                    c("Original", sprintf("Reconstruction (K=%d)", r$K), "|Error| (0–128)"), c(FALSE, FALSE, TRUE))
    })
    
    output$top5 <- renderPlot({
      t <- q1()$top
      .pca_draw_row(lapply(t$id, function(i) .pca_read(.pca_shoe_path(i))),
                    sprintf("#%04d %s\nd = %.3f", t$id, t$category, t$distance))
    })
    
    output$ins1 <- renderUI({
      r <- q1(); K <- r$K
      rmse  <- sqrt(mean((r$v - .pca_clip(r$rebuilt))^2))
      votes <- table(r$top$category)
      res <- if (is.na(r$truth)) "No ground-truth label (Uploaded)" else if (r$pred == r$truth)
        sprintf("<b style='color:#16a34a'>Correct</b> (%s)", r$truth) else sprintf("<b style='color:#dc2626'>Incorrect</b> (Actual: %s)", r$truth)
      .pca_ins(
        sprintf("K=%d PCs explain <b>%s</b> of total pixel variance → reconstruction RMSE <b>%.1f</b> (0–255 scale).", K, .pca_pct(pca_evr[K], 1), rmse),
        sprintf("Top 5 votes: %s → Predicted <b>%s</b>, %s.", paste(names(votes), votes, collapse = ", "), r$pred, res),
        sprintf("Validation accuracy at this setting (K=%d, %s) is <b>%s</b>.", K, pca_metrics[r$metric], .pca_pct(pca_eval$accuracy[K, r$metric])))
    })
    
    # ===== 2. Why Cosine & K=40 =====
    output$acc_plot <- renderPlotly({
      A <- pca_eval$accuracy; p <- plot_ly()
      for (m in names(pca_metrics))
        p <- add_lines(p, x = seq_len(nrow(A)), y = 100 * A[, m], name = pca_metrics[[m]],
                       line = list(color = pca_metric_cols[[m]], width = if (m == "cosine") 3 else 1.5))
      layout(p, xaxis = list(title = "K"), yaxis = list(title = "Validation accuracy (%)"),
             hovermode = "x unified", shapes = list(.pca_vline(input$k_ev)),
             margin = list(l = 58, r = 18, t = 12, b = 105),
             font = list(size = 11),
             legend = list(orientation = "h", x = 0, y = -0.21, xanchor = "left", yanchor = "top",
                           font = list(size = 10))) %>% plotly::config(displaylogo = FALSE)
    })
    
    output$evr_plot <- renderPlotly({
      K <- seq_along(pca_evr)
      plot_ly(x = K) %>%
        add_bars(y = 100 * pca_lambda[K] / pca_model$total_variance, name = "Per-PC EVR (%)",
                 yaxis = "y2", marker = list(color = "rgba(100,116,139,0.35)")) %>%
        add_lines(y = 100 * pca_evr, name = "Cumulative EVR (Full 2,000)", line = list(color = "#2563eb", width = 3)) %>%
        add_lines(y = 100 * pca_eval$evr_train, name = "Cumulative EVR (Train 1,600)", line = list(color = "#2563eb", dash = "dot")) %>%
        layout(xaxis = list(title = "K"), yaxis = list(title = "Cumulative EVR (%)", range = c(0, 100)),
               yaxis2 = list(overlaying = "y", side = "right", title = "Per-PC (%)", showgrid = FALSE),
               hovermode = "x unified", shapes = list(.pca_vline(input$k_ev)),
               margin = list(l = 58, r = 64, t = 12, b = 105),
               font = list(size = 11),
               legend = list(orientation = "h", x = 0, y = -0.21, xanchor = "left", yanchor = "top",
                             font = list(size = 10))) %>% plotly::config(displaylogo = FALSE)
    })
    
    output$ins2 <- renderUI({
      K <- input$k_ev; A <- pca_eval$accuracy; Kmax <- nrow(A)
      best <- which(A == max(A), arr.ind = TRUE)[1, ]; cK <- which.max(A[, "cosine"])
      .pca_ins(
        sprintf("Accuracy at K=%d: %s.", K, paste(sprintf("%s <b>%s</b>", pca_metrics, .pca_pct(A[K, names(pca_metrics)])), collapse = " · ")),
        sprintf("Overall peak: <b>%s at K=%d (%s)</b>. Cosine stays stable from %s (K=%d) to %s (K=%d, %+.2f%%p).",
                pca_metrics[best[2]], best[1], .pca_pct(max(A)), .pca_pct(A[cK, "cosine"]), cK,
                .pca_pct(A[Kmax, "cosine"]), Kmax, 100 * (A[Kmax, "cosine"] - A[cK, "cosine"])),
        sprintf("Cumulative EVR is <b>%s</b> at K=%d vs. %s at K=%d. Adding %.1f%%p more variance without accuracy gains indicates trailing PCs capture fine noise rather than shape.",
                .pca_pct(pca_evr[K], 1), K, .pca_pct(pca_evr[Kmax], 1), Kmax, 100 * (pca_evr[Kmax] - pca_evr[K])),
        "Cosine distance compares vector direction only, making it less sensitive to overall contrast or brightness scaling.")
    })
    
    # ===== 3. Confusion & Errors =====
    cm  <- reactive(pca_eval$confusion[, , input$k_cm, input$metric_cm])
    prf <- reactive({
      M <- cm(); tp <- diag(M); P <- tp / pmax(colSums(M), 1); R <- tp / pmax(rowSums(M), 1)
      data.frame(Category = pca_cats, Support = as.integer(rowSums(M)), Precision = P, Recall = R,
                 F1 = ifelse(P + R > 0, 2 * P * R / (P + R), 0))
    })
    mis <- reactive({
      K <- input$k_cm; m <- input$metric_cm; p <- pca_eval$pred[, K, m]
      i <- which(p != pca_eval$val_truth)
      data.frame(i = i, id = pca_eval$val_id[i], truth = pca_cats[pca_eval$val_truth[i]], pred = pca_cats[p[i]],
                 top1 = pca_eval$top1[i, K, m], d = pca_eval$top1_dist[i, K, m])
    })
    observeEvent(mis(), {
      m <- mis(); cur <- isolate(input$mis_id)
      updateSelectInput(session, "mis_id", choices = setNames(m$i, sprintf("#%04d  %s → %s", m$id, m$truth, m$pred)),
                        selected = if (!is.null(cur) && cur %in% m$i) cur else m$i[1])
    })
    sel <- reactive({ req(input$mis_id); m <- mis(); r <- m[m$i == as.integer(input$mis_id), ]; req(nrow(r) == 1); r })
    
    output$cm_plot <- renderPlotly({
      M <- cm(); R <- M / pmax(rowSums(M), 1)
      plot_ly(x = pca_cats, y = pca_cats, z = unclass(R), type = "heatmap", colorscale = "Blues", zmin = 0, zmax = 1,
              text = unclass(M), texttemplate = "%{text}", hovertemplate = "Actual %{y} → Predicted %{x}<br>%{text} cases (%{z:.1%})<extra></extra>") %>%
        layout(xaxis = list(title = "Predicted"), yaxis = list(title = "Actual", autorange = "reversed"))
    })
    output$prf <- renderTable(prf(), striped = TRUE, digits = 3, align = "c")
    
    output$mis_imgs <- renderPlot({
      s <- sel(); a <- .pca_read(.pca_shoe_path(s$id)); b <- .pca_read(.pca_shoe_path(s$top1))
      .pca_draw_row(list(a, b, abs(a - b)),
                    c(sprintf("Val #%04d\nActual: %s", s$id, s$truth),
                      sprintf("Top 1 #%04d\n%s (d=%.3f)", s$top1, pca_meta$category[pca_meta$id == s$top1], s$d),
                      "|Pixel Diff|"), c(FALSE, FALSE, TRUE))
    })
    
    output$score_map <- renderPlotly({
      s <- sel(); St <- pca_eval$scores_train; q <- pca_eval$scores_val[s$i, ]; j <- match(s$top1, pca_eval$train_id)
      plot_ly(colors = pca_cat_cols) %>%
        add_trace(x = St[, 1], y = St[, 2], color = pca_cats[pca_eval$train_cat], type = "scattergl", mode = "markers",
                  marker = list(size = 4, opacity = 0.4), text = sprintf("#%04d", pca_eval$train_id), hoverinfo = "text") %>%
        add_segments(x = q[1], xend = St[j, 1], y = q[2], yend = St[j, 2], line = list(color = "gray", dash = "dot"),
                     showlegend = FALSE, inherit = FALSE) %>%
        add_markers(x = q[1], y = q[2], name = sprintf("Val #%04d", s$id), inherit = FALSE,
                    marker = list(symbol = "star", size = 16, color = "black")) %>%
        add_markers(x = St[j, 1], y = St[j, 2], name = sprintf("Top 1 #%04d", s$top1), inherit = FALSE,
                    marker = list(symbol = "x", size = 14, color = "red")) %>%
        layout(xaxis = list(title = "PC1"), yaxis = list(title = "PC2"), legend = list(orientation = "h"))
    })
    
    output$ins3 <- renderUI({
      M <- cm(); P <- prf(); off <- M; diag(off) <- 0
      w <- which(off == max(off), arr.ind = TRUE)[1, ]
      lines <- c(
        sprintf("K=%d, %s: Accuracy <b>%s</b>, Macro F1 <b>%.3f</b>.", input$k_cm, pca_metrics[input$metric_cm],
                .pca_pct(sum(diag(M)) / sum(M)), mean(P$F1)),
        sprintf("Most frequent confusion: <b>%s → %s</b> (%d cases). Lowest Recall: <b>%s</b> (%.3f); Lowest Precision: <b>%s</b> (%.3f).",
                pca_cats[w[1]], pca_cats[w[2]], off[w[1], w[2]], P$Category[which.min(P$Recall)], min(P$Recall),
                P$Category[which.min(P$Precision)], min(P$Precision)))
      s <- tryCatch(sel(), error = function(e) NULL)
      if (!is.null(s)) lines <- c(lines, sprintf(
        "Selected case #%04d (Actual %s → Predicted %s): Top-1 distance %.3f. If the star and X are close in PC1–PC2, the error stems from similar silhouettes; if far, higher PCs (PC3+) drove the mismatch.",
        s$id, s$truth, s$pred, s$d))
      .pca_ins(lines)
    })
    
    # ===== 4. Robustness =====
    rb <- eventReactive(input$rb_run, {
      id <- as.integer(input$rb_id); v0 <- .pca_read(.pca_shoe_path(id))
      set.seed(1)
      v1 <- .pca_shift(.pca_noise(.pca_bright(v0, input$rb_bright), input$rb_noise), input$rb_dx, input$rb_dy)
      K <- input$rb_k; m <- input$rb_metric
      list(id = id, v0 = v0, v1 = v1, K = K, metric = m,
           brightness = input$rb_bright, noise = input$rb_noise,
           dx = input$rb_dx, dy = input$rb_dy,
           truth = pca_meta$category[pca_meta$id == id],
           r0 = .pca_search(v0, K, m, id), r1 = .pca_search(v1, K, m, id))
    }, ignoreNULL = FALSE)
    
    output$rb_applied <- renderUI({
      x <- rb()
      pending <- !isTRUE(all.equal(
        c(as.integer(input$rb_id), input$rb_k, input$rb_bright, input$rb_noise, input$rb_dx, input$rb_dy),
        c(x$id, x$K, x$brightness, x$noise, x$dx, x$dy))) ||
        !identical(as.character(input$rb_metric), as.character(x$metric))
      div(class = "pca-rb-applied",
          div(class = "pca-rb-applied-main",
              span(class = "pca-rb-applied-label", "Applied settings"),
              tags$b(sprintf("#%04d (%s) · %s · K=%d", x$id, x$truth, pca_metrics[x$metric], x$K))),
          div(class = "pca-rb-applied-values",
              sprintf("Brightness Δ %s · Noise σ %s · Shift (%s, %s) px", x$brightness, x$noise, x$dx, x$dy)),
          if (pending) p(class = "pca-rb-pending", "Settings changed. Select Apply & compare to refresh the results."))
    })

    output$rb_imgs <- renderPlot({
      x <- rb()
      .pca_draw_row(list(x$v0, .pca_clip(x$r0$rebuilt), x$v1, .pca_clip(x$r1$rebuilt)),
                    c(sprintf("Original\n(Actual: %s)", x$truth), sprintf("Rebuilt K=%d\nPred: %s", x$K, x$r0$pred),
                      "Perturbed", sprintf("Rebuilt K=%d\nPred: %s", x$K, x$r1$pred)))
    })
    
    output$rb_sweep <- renderPlotly({
      R <- pca_eval$robust; labs <- c(brightness = "Brightness Δ", noise = "Noise σ", shift = "Shift dx (px)")
      ps <- lapply(names(labs), function(t) {
        d <- R[R$type == t, ]; first <- t == names(labs)[1]
        plot_ly(d, x = ~level) %>%
          add_lines(y = ~100 * accuracy, name = "Accuracy", legendgroup = "a", showlegend = first, line = list(color = "#2563eb")) %>%
          add_lines(y = ~100 * kept, name = "Prediction Kept", legendgroup = "k", showlegend = first, line = list(color = "#E45756", dash = "dash")) %>%
          layout(xaxis = list(title = labs[[t]]))
      })
      subplot(ps, nrows = 1, shareY = TRUE, titleX = TRUE) %>%
        layout(yaxis = list(title = "%", range = c(0, 100)),
               margin = list(l = 55, r = 15, t = 12, b = 100),
               legend = list(orientation = "h", x = .5, xanchor = "center", y = -.27, yanchor = "top"),
               hovermode = "x unified")
    })
    
    output$ins4 <- renderUI({
      x <- rb(); a <- x$r0$scores[seq_len(x$K)]; b <- x$r1$scores[seq_len(x$K)]
      den <- sqrt(sum(a^2) * sum(b^2))
      similarity <- if (is.finite(den) && den > 0) sum(a * b) / den else NA_real_
      .pca_ins(
        sprintf("Pixel RMSE <b>%.1f</b> → K=%d PC-score cosine similarity <b>%s</b>, with <b>%d/5</b> Top-5 matches preserved.",
                sqrt(mean((x$v1 - x$v0)^2)), x$K, if (is.finite(similarity)) sprintf("%.3f", similarity) else "unavailable",
                length(intersect(x$r0$top$id, x$r1$top$id))),
        sprintf("Prediction: %s → %s %s", x$r0$pred, x$r1$pred,
                if (x$r0$pred == x$r1$pred) "<b style='color:#16a34a'>(Preserved)</b>" else "<b style='color:#dc2626'>(Changed)</b>"))
    })

    output$ins4_fixed <- renderUI({
      R <- pca_eval$robust; worst <- tapply(R$kept, R$type, min)
      s2 <- mean(R$kept[R$type == "shift" & abs(R$level) == 2])
      .pca_ins(
        sprintf("Worst prediction retention: Brightness %s · Noise %s · Shift %s.",
                .pca_pct(worst["brightness"], 1), .pca_pct(worst["noise"], 1), .pca_pct(worst["shift"], 1)),
        sprintf("Mean prediction retention at ±2 px horizontal shift: %s.", .pca_pct(s2, 1)))
    })
  })
}