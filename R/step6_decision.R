# ============================================================
# R/step6_decision.R  -  Project 3 · Staff Allocation module
#
#  - Turns Step 5's forecasts into a month-end staffing decision:
#      monthly placement table -> decision sentence -> 12-month check -> insight.
#  - Reads the SAME pre-computed data/forecast_results.rds as Step 5
#    (via step5_load_results(), so step5_forecast.R must be loaded first).
#    No model is trained while the app runs.
#  - Item mix comes from the volume data already loaded in tab_data1.R (d1_data),
#    using ONLY the 12 months before the target month (same rule as share_* in Step 5).
#  - Usage: UI  -> step6_ui("allocation")
#           server -> step6_server("allocation", vol_data = d1_data)
#  - Packages: shiny, ggplot2 (dplyr not required)
# ============================================================

STEP6_LIVE_MONTH <- "2024-01"     # next_month_forecast in the RDS (actual not in our data)
# Deploy-or-reserve rule: a spot's share of temporary staff goes out at once only when its expected
# rise (% of the recent 3-month average) is larger than the model's error (WAPE) for that task over the
# 12 months BEFORE the decision month (rolling; only errors known at decision time).
# A smaller rise cannot be told apart from forecast error, so its share is held in reserve.
# Months that hold the Seollal or Chuseok day (2019-2023), used to link Step 6 results to the Step 1 holiday EDA
STEP6_HOLIDAY_YM <- c("2019-02", "2019-09", "2020-01", "2020-10", "2021-02", "2021-09",
                      "2022-02", "2022-09", "2023-01", "2023-09")

STEP6_ACTION <- list(
  Outbound = c(deploy  = "Send now; re-check pickup routes",
               reserve = "Hold; release if seller orders confirm the rise"),
  Inbound  = c(deploy  = "Send now; extend the sorting shift",
               reserve = "Hold; release if hub arrivals confirm the rise")
)
# Item note: shown ONLY when one item's share is at least 1.5x the Seoul average for that task
# (same 12 months). Keyed by meta$item_map$code; items without a note show nothing.
STEP6_ITEM_TIP <- c(food = "consider fresh / cold handling space",
                    digital = "consider vans for large, fragile parcels",
                    furniture = "consider vans for large parcels",
                    fashion_clothing = "consider capacity for return pickups",
                    fashion_acc = "expect many small parcels (longer sorting)",
                    beauty = "expect many small parcels (longer sorting)")

# Self-contained helpers: the team app sources R/ in its own environment, so the d1_* helpers
# from tab_data1.R are not visible here. Only the d1-* CSS classes (global) are reused.
s6_panel <- function(...) div(class = "d1-panel", ...)
s6_bar   <- function(...) div(class = "d1-bar", ...)
s6_theme <- function() ggplot2::theme_minimal(base_size = 13) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
                 plot.title = ggplot2::element_text(face = "bold"), axis.text = ggplot2::element_text(colour = "#6b7280"))

step6_month_label <- function(ym) format(as.Date(paste0(ym, "-01")), "%b %Y")
step6_pct <- function(x, d = 0) ifelse(is.finite(x), sprintf(paste0("%.", d, "f%%"), x), "–")

step6_css <- "
.s6-kpi{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:10px}
@media(max-width:980px){.s6-kpi{grid-template-columns:repeat(2,minmax(0,1fr))}}"

# ---- UI ---------------------------------------------------------------------------
step6_ui <- function(id) {
  ns <- NS(id)
  months <- c(setNames(STEP6_LIVE_MONTH, "Jan 2024 · forecast"),
              setNames(sprintf("2023-%02d", 1:12),
                       step6_month_label(sprintf("2023-%02d", 1:12))))
  tagList(
    tags$style(HTML(step6_css)),
    div(class = "bp-allocation-root d1-root",
        tags$header(class = "bp-decision-hero",
          div(h1("Staff Allocation"),
              p("Prioritize where temporary staff are needed most next month.")),
          div(class = "s6-period", "2018–2023 parcel data")),
        div(class = "s6-workspace",
            div(class = "s6-planner-heading",
                h2("Deployment planner"),
                span("Temporary staff · Seoul")),
            div(class = "s6-control-bar",
                selectInput(ns("month"), "Forecast month", months,
                            selected = STEP6_LIVE_MONTH, width = "100%"),
                selectInput(ns("model"), "Forecast model", STEP5_MODELS,
                            selected = "M1", width = "100%"),
                div(class = "s6-mode",
                    uiOutput(ns("mode")),
                    conditionalPanel(
                      condition = sprintf("input['%s'] !== '%s'", ns("month"), STEP6_LIVE_MONTH),
                      checkboxInput(ns("reveal"), "Reveal actual results", FALSE)))),
            uiOutput(ns("plan_summary")),
            div(class = "s6-plan",
                div(class = "s6-section-heading",
                    div(h2("Recommended deployment"),
                        p("Up to five district–job pairs with the largest positive expected increases.")),
                    span(class = "s6-unit", "Share of temporary staff")),
                div(class = "s6-table-scroll", uiOutput(ns("table"))),
                uiOutput(ns("table_note")),
                tags$details(class = "s6-details", tags$summary("Decision rules and model selection"),
                    uiOutput(ns("model_line")),
                    p(class = "d1-note", "Expected increase = forecast minus the average actual volume over the previous three months."),
                    p(class = "d1-note", "Staff shares are proportional to positive expected increases among the selected spots. Deploy immediately when the expected percentage rise exceeds recent task-specific WAPE; otherwise retain that share in reserve."),
                    p(class = "d1-note", "The WAPE threshold is computed from forecasts in the previous 12 months only. Item shares describe the preceding 12 months, not forecast item-level increases."))),
            uiOutput(ns("decision"))),
        div(class = "s6-analysis-tabs",
            tabsetPanel(id = ns("analysis_section"), type = "tabs", selected = "monthly",
                tabPanel("Monthly backtest", value = "monthly",
                    div(class = "s6-review",
                        div(class = "s6-section-heading",
                            div(h2("Monthly backtest"),
                                p("How we evaluate staffing priorities using recorded parcel volumes"))),
                        uiOutput(ns("surge_example")),
                        div(class = "s6-monthly-chart",
                            div(class = "s6-section-heading",
                                div(h2("Monthly surge coverage"),
                                    p("Selected forecast model compared with seasonal naive and random selection"))),
                            div(class = "s6-chart", plotOutput(ns("year_plot"), height = "300px")),
                            p(class = "d1-note", "Higher coverage means more actual surge was captured; 100% matches the best-five benchmark. A month marked 'no rise' has no positive actual surge, so its coverage is undefined. Shaded areas are holiday months."),
                            uiOutput(ns("kpi"))),
                        div(class = "s6-analysis-next",
                            actionButton(ns("go_performance"), "View historical performance →", class = "bp-primary")))),
                tabPanel("Historical performance", value = "performance",
                    div(class = "s6-review",
                        div(class = "s6-section-heading",
                            div(h2("Historical performance"),
                                p("2023 backtest · forecast accuracy and staffing-priority performance"))),
                        uiOutput(ns("model_conclusion")),
                        p(class = "s6-performance-note", "Annual surge coverage is the sum of the captured monthly positive increases divided by the sum of the monthly actual top-five benchmarks, not the average of monthly percentages."),
                        uiOutput(ns("direction_comparison")),
                        p(class = "s6-limit", "Scope: retrospective evaluation over 12 months. The default model is selected using its 2023 results, so these scores are descriptive, not an independent post-selection test. Staff costs, workforce capacity and parcels per worker were not observed; recommendations are shares, not headcounts or verified business benefits."))),
                tabPanel("Model comparison", value = "models",
                    div(class = "s6-review",
                        div(class = "s6-section-heading",
                            div(h2("Model comparison"),
                                p("2022 validation and 2023 test results"))),
                        uiOutput(ns("model_comparison")))),
                tabPanel("Interpretation", value = "context",
                    div(class = "s6-review",
                        div(class = "s6-section-heading",
                            div(h2("Interpretation"),
                                p("Model recommendation and operational implications"))),
                        uiOutput(ns("final_conclusion")),
                        div(class = "s6-interpretation-detail",
                            h3("Selected model · operational context"),
                            uiOutput(ns("insight"))),
                        p(class = "s6-limit", "Captured surge measures demand identified, not realized staff productivity or operating-cost savings."))),
                tabPanel("Future research", value = "future",
                    div(class = "bp-reallocation",
                        div(class = "bp-reallocation-intro",
                            h2("Fixed-workforce simulation and model selection"),
                            p("Forecast both increases and decreases across all 50 district–job pairs. Simulate transferring staff from locations with lower expected demand to locations with higher expected demand, keeping total headcount fixed.")),
                        div(class = "bp-reallocation-flow s6-research-flow",
                            div(class = "bp-flow-stage bp-flow-lower", tags$b("Forecast"), span("Estimate demand increases and decreases")),
                            div(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                            div(class = "bp-flow-stage bp-flow-pool", tags$b("Reallocate"), span("Respect job skills, minimum staffing and transfer constraints")),
                            div(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                            div(class = "bp-flow-stage bp-flow-higher", tags$b("Simulate operations"), span("Evaluate unmet demand, overtime and transfer costs")),
                            div(class = "bp-flow-arrow", `aria-hidden` = "true", "→"),
                            div(class = "bp-flow-stage bp-flow-selection", tags$b("Select a model"), span("Choose the forecast model that best supports the operational objective"))),
                        div(class = "s6-research-goal",
                            h3("Select for the decision, not just forecast error"),
                            p("Define the decision metric in advance, such as minimizing unmet demand and overtime under a fixed staffing budget. On validation data, compare M1, M2-1 and other candidate models through the same allocation simulation. Freeze the chosen model and policy before evaluating them on a new held-out period.")),
                        p(class = "bp-reallocation-note", "Required data: baseline staffing by district and job, parcels handled per worker, minimum staffing, transfer feasibility and costs. This proposed simulation is not implemented in the current app, and its benefits have not been measured.")))))))

}

# ---- Server -----------------------------------------------------------------------
step6_server <- function(id, vol_data, rds_path = STEP5_RDS_PATH) {
  moduleServer(id, function(input, output, session) {
    res <- step5_load_results(rds_path)
    num <- step5_fmt_int
    task_of <- function(dir) unname(STEP5_TASK_EN[dir])

    # ---------- 0. Tidy the RDS tables once ----------
    en <- function(x) step5_map(x, STEP5_DISTRICT_EN, "district")
    key_of <- function(d, dir) paste(d, dir)

    pred23 <- res$predictions_2023
    pred23 <- data.frame(ym = pred23[["연월"]], district = pred23[["자치구"]], direction = pred23$direction,
                         model = pred23$model, pred = pred23$pred, recent3 = pred23$roll3_mean,
                         expected_add = pred23$expected_add, actual = pred23$actual,
                         actual_add = pred23$actual_add, festival = pred23$is_festival_month)
    # actual rank of every pair (same for all models; tie-break = meta$definitions$tie_break)
    act <- unique(pred23[, c("ym", "district", "direction", "actual_add")])
    act <- act[order(act$ym, -act$actual_add, act$district, act$direction), ]
    act$actual_rank <- ave(seq_len(nrow(act)), act$ym, FUN = seq_along)
    act$key <- key_of(act$district, act$direction)

    picks_all <- res$top5_monthly
    picks_all <- data.frame(ym = picks_all$ym, model = picks_all$model, rank = picks_all$rank,
                            district = picks_all[["자치구"]], direction = picks_all$direction,
                            expected_add = picks_all$expected_add, pred = picks_all$pred,
                            recent3 = picks_all$recent3_mean)
    nm <- res$next_month_forecast
    nm <- nm[nm$rank <= 5 & nm$expected_add > 0, ]
    picks_all <- rbind(picks_all,
                       data.frame(ym = nm[["연월"]], model = nm$model, rank = nm$rank, district = nm[["자치구"]],
                                  direction = nm$direction, expected_add = nm$expected_add, pred = nm$pred,
                                  recent3 = nm$recent3_mean))
    picks_all$key <- key_of(picks_all$district, picks_all$direction)
    picks_all <- merge(picks_all, act[, c("ym", "key", "actual_add", "actual_rank")],
                       by = c("ym", "key"), all.x = TRUE)
    picks_all$district_en <- en(picks_all$district)
    picks_all$pct <- picks_all$expected_add / picks_all$recent3 * 100
    # threshold = the model's WAPE (%) for that task over the 12 months before the decision month.
    # Uses the out-of-sample forecasts stored in the RDS (2022 validation + 2023 test), so a 2023 decision
    # never sees its own month or later. Jan 2024 (live) uses all of 2023.
    p22 <- res$predictions_2022
    fc <- rbind(data.frame(ym = p22[["연월"]], direction = p22$direction, model = p22$model, a = p22$actual, f = p22$pred),
                data.frame(ym = pred23$ym, direction = pred23$direction, model = pred23$model, a = pred23$actual, f = pred23$pred))
    thr_tab <- unique(picks_all[, c("model", "ym")])
    thr_tab <- do.call(rbind, lapply(seq_len(nrow(thr_tab)), function(i) {
      m0 <- as.Date(paste0(thr_tab$ym[i], "-01"))
      win <- format(seq(m0, by = "-1 month", length.out = 13)[-1], "%Y-%m")
      w <- fc[fc$model == thr_tab$model[i] & fc$ym %in% win, ]
      data.frame(model = thr_tab$model[i], ym = thr_tab$ym[i], direction = c("Outbound", "Inbound"),
                 wape = vapply(c("Outbound", "Inbound"), function(d) { x <- w[w$direction == d, ]; sum(abs(x$a - x$f)) / sum(x$a) * 100 }, 0))
    }))
    thr_of <- function(m, ym, dir) {
      x <- thr_tab$wape[thr_tab$model == m & thr_tab$ym == ym & thr_tab$direction == dir]
      if (length(x)) x[1] else NA_real_
    }
    picks_all$thr <- thr_tab$wape[match(paste(picks_all$model, picks_all$ym, picks_all$direction),
                                        paste(thr_tab$model, thr_tab$ym, thr_tab$direction))]
    picks_all$deploy <- is.finite(picks_all$thr) & !is.na(picks_all$pct) & picks_all$pct > picks_all$thr
    # staff share = this spot's expected increase / total for the selected spots that month
    picks_all$share <- picks_all$expected_add / ave(picks_all$expected_add, picks_all$ym, picks_all$model, FUN = sum) * 100
    picks_all <- picks_all[order(picks_all$ym, picks_all$model, picks_all$rank), ]

    # ---------- 1. Model chosen in Step 5: most top-5 hits, ties -> lower 2023 WAPE ----------
    hs <- res$hit_summary
    es <- res$error_summary[res$error_summary$period == "Overall", ]
    hs$wape <- es$WAPE[match(hs$model, es$model)]
    hs <- hs[order(-hs$total_hits, hs$wape, match(hs$model, STEP5_MODELS)), ]
    best <- hs$model[1]
    tie  <- hs$model[hs$total_hits == hs$total_hits[1]]
    updateSelectInput(session, "model",
                      choices = setNames(STEP5_MODELS, ifelse(STEP5_MODELS == best, paste(best, "(Data 1 pick)"), STEP5_MODELS)),
                      selected = best)

    output$model_line <- renderUI(div(class = "d1-guide", style = "margin-top:8px",
      tags$b(sprintf("Default: %s. ", best)),
      sprintf("The original Data 1 recommendation used 2023 top-five hits (%d of 60), with WAPE as a tie-breaker.", as.integer(hs$total_hits[1])),
      " The default is retained; the additional 2022 validation comparison below also identifies the coverage leader. This is a retrospective analysis, not a newly independent test after model selection. Switch models to compare the plans."))

    # ---------- 2. Item mix from the volume data (12 months before the target month) ----------
    imap <- res$meta$item_map
    item_en <- function(k) {
      v <- imap$var[match(k, imap[["품목"]])]
      out <- sub("^Item mix: ", "", unname(STEP5_VAR_EN[v]))
      ifelse(is.na(out), k, out)
    }
    item_code <- function(k) imap$code[match(k, imap[["품목"]])]
    vd <- vol_data
    vd$key <- key_of(vd$district, vd$direction)

    item_mix <- function(ym, keys) {
      m0 <- as.Date(paste0(ym, "-01"))
      win <- format(seq(m0, by = "-1 month", length.out = 13)[-1], "%Y-%m")
      w <- vd[vd$ym %in% win, ]
      if (nrow(w) == 0) return(NULL)
      seoul <- tapply(w$volume, list(w$direction, w$item), sum)
      seoul <- seoul / rowSums(seoul, na.rm = TRUE)
      lapply(setNames(keys, keys), function(k) {
        x <- w[w$key == k, ]
        if (nrow(x) == 0) return(NULL)
        s <- sort(tapply(x$volume, x$item, sum), decreasing = TRUE)
        s <- s / sum(s)
        dir <- x$direction[1]
        ratio <- s / seoul[dir, names(s)]
        dist <- names(ratio)[which.max(ifelse(s >= 0.05, ratio, 0))]   # ignore tiny items
        list(top = head(s, 3), dist = if (ratio[dist] >= 1.5) dist else NA,
             dist_ratio = unname(ratio[dist]))
      })
    }

    # ---------- 3. Month-level scoring ----------
    score_month <- function(ym, model) {
      p <- picks_all[picks_all$ym == ym & picks_all$model == model, ]
      a <- act[act$ym == ym, ]
      if (nrow(a) == 0) return(NULL)                         # live month: no actual
      best5 <- sum(pmax(a$actual_add[a$actual_rank <= 5], 0))
      got   <- sum(pmax(p$actual_add, 0))
      rnd   <- 5 / nrow(a) * sum(pmax(a$actual_add, 0))
      data.frame(ym = ym, model = model, hits = sum(p$actual_rank <= 5), n_picks = nrow(p),
                 got = got, best5 = best5, rnd = rnd,
                 cover = if (best5 > 0) got / best5 * 100 else NA_real_,
                 cover_rnd = if (best5 > 0) rnd / best5 * 100 else NA_real_)
    }
    months23 <- sprintf("2023-%02d", 1:12)
    score_all <- do.call(rbind, lapply(STEP5_MODELS, function(m) do.call(rbind, lapply(months23, score_month, model = m))))
    year_cover <- function(m) { s <- score_all[score_all$model == m, ]; sum(s$got) / sum(s$best5) * 100 }
    # The same positive-increase rule applied to the saved 2022 validation forecasts.
    # This is a retrospective comparison; it does not change the original default.
    v22 <- data.frame(ym = as.character(p22[["연월"]]),
                      district = as.character(p22[["자치구"]]),
                      direction = as.character(p22$direction),
                      model = as.character(p22$model),
                      expected = p22$pred - p22$roll3_mean,
                      actual_add = p22$actual - p22$roll3_mean)
    actual22 <- unique(v22[, c("ym", "district", "direction", "actual_add")])
    top_volume <- function(x, ranking, positive_only = FALSE) {
      if (positive_only) x <- x[x[[ranking]] > 0, , drop = FALSE]
      i <- head(order(-x[[ranking]], x$district, x$direction, method = "radix"), 5)
      sum(pmax(x$actual_add[i], 0))
    }
    denom22 <- sum(vapply(split(actual22, actual22$ym), top_volume, numeric(1),
                          ranking = "actual_add"))
    validation_cover <- vapply(STEP5_MODELS, function(m) {
      x <- v22[v22$model == m, , drop = FALSE]
      got <- sum(vapply(split(x, x$ym), top_volume, numeric(1),
                        ranking = "expected", positive_only = TRUE))
      if (denom22 > 0) 100 * got / denom22 else NA_real_
    }, numeric(1))
    rnd_year <- with(score_all[score_all$model == best, ], sum(rnd) / sum(best5) * 100)
    fest_months <- unique(pred23$ym[pred23$festival])

    # ---------- 4. Reactive pieces ----------
    is_live <- reactive({ req(input$month); input$month == STEP6_LIVE_MONTH })
    observe({
      if (is_live()) updateCheckboxInput(session, "reveal", value = FALSE)
    })
    picks <- reactive({
      req(input$model, input$month)
      p <- picks_all[picks_all$ym == input$month & picks_all$model == input$model, ]
      mix <- item_mix(input$month, p$key)
      p$mix <- if (is.null(mix)) vector("list", nrow(p)) else unname(mix[p$key])
      p
    })
    show_actual <- reactive(isTRUE(input$reveal) && !is_live())
    observeEvent(input$go_performance, {
      updateTabsetPanel(session, "analysis_section", selected = "performance")
    })

    output$mode <- renderUI({
      if (is_live()) div(class = "s6-mode-label", tags$b("Archived forecast"),
                         span("January 2024 · actuals unavailable"))
      else div(class = "s6-mode-label", tags$b("Historical backtest"),
               span("Compare the plan with recorded actuals."))
    })

    output$plan_summary <- renderUI({
      p <- picks()
      n <- nrow(p)
      dep <- if (n) sum(p$share[p$deploy]) else 0
      reserve <- if (n) sum(p$share[!p$deploy]) else 0
      metric <- function(label, value, note) div(class = "s6-metric",
          span(class = "s6-metric-label", label),
          div(class = "s6-metric-value", value),
          span(class = "s6-metric-note", note))
      div(class = "s6-summary",
          metric("Priority spots", tagList(n, span(class = "s6-denom", " / 50")), "25 districts × 2 jobs"),
          div(class = "s6-metric",
              span(class = "s6-metric-label", "Forecasted additional parcels"),
              div(class = "s6-metric-value", paste0(if (n) "+" else "", num(sum(p$expected_add)))),
              span(class = "s6-metric-note", "Forecast above recent 3-month average"),
              if (show_actual()) {
                net <- sum(p$actual_add)
                captured <- sum(pmax(p$actual_add, 0))
                div(class = "s6-actual-metric",
                    div(span("Actual net change"), tags$b(paste0(if (net < 0) "−" else "+", num(abs(net))))),
                    div(span("Actual surge captured"), tags$b(num(captured))))
              }),
          div(class = "s6-metric s6-split-metric",
              span(class = "s6-metric-label", "Staff deployment"),
              div(class = "s6-split-values",
                  div(tags$b(step6_pct(dep)), span("Deploy now")),
                  div(tags$b(step6_pct(reserve)), span("Hold in reserve"))),
              div(class = "s6-meter s6-meter-wide", role = "img",
                  `aria-label` = sprintf("%s deploy now, %s held in reserve", step6_pct(dep), step6_pct(reserve)),
                  span(class = "s6-meter-deploy", style = sprintf("width:%.4f%%", dep)),
                  span(class = "s6-meter-reserve", style = sprintf("width:%.4f%%", reserve)))))
    })

    output$table <- renderUI({
      p <- picks()
      if (!nrow(p)) return(div(class = "s6-empty",
        h3("No additional staff recommended"),
        p("No district–job pair is forecast to rise above its recent average for this month.")))
      head_cells <- c("Priority", "District & job", "Expected increase", "Staff share", "Recommendation",
                      if (show_actual()) "Actual result")
      rows <- lapply(seq_len(nrow(p)), function(i) {
        r <- p[i, ]; mx <- r$mix[[1]]
        items_ui <- if (is.null(mx)) span(class = "s6-sub", "Item data not found.") else tagList(
          paste(sprintf("%s %s", item_en(names(mx$top)), step6_pct(mx$top * 100)), collapse = " · "),
          if (!is.na(mx$dist)) div(class = "s6-sub", {
            t <- unname(STEP6_ITEM_TIP[item_code(mx$dist)])
            sprintf("%s %.1f× Seoul average%s", item_en(mx$dist), mx$dist_ratio,
                    if (is.na(t)) "" else paste(" →", t))
          }))
        st <- if (isTRUE(r$deploy)) "deploy" else "reserve"
        # Hit is an actual top-five rank, not proof of a positive actual increase.
        actual_ui <- if (show_actual()) tags$td(class = "s6-actual", `data-label` = "Actual result",
          if (is.finite(r$actual_add) && is.finite(r$actual_rank)) {
            hit <- isTRUE(r$actual_rank <= 5)
            tagList(
              span(class = paste("s6-result-badge", if (hit) "s6-result-hit" else "s6-result-miss"),
                   span(`aria-hidden` = "true", if (hit) "✓" else "×"),
                   if (hit) "Top-five hit" else "Miss"),
              div(class = "s6-result-rank", sprintf("Actual rank %d / 50", r$actual_rank)),
              div(class = paste("s6-result-amount", if (r$actual_add < 0) "s6-result-negative" else ""),
                  tags$b(sprintf("%s%s", if (r$actual_add > 0) "+" else if (r$actual_add < 0) "−" else "", num(abs(r$actual_add)))),
                  span(if (r$actual_add > 0) "Actual increase" else if (r$actual_add < 0) "Actual decrease" else "No change")))
          } else span(class = "s6-sub", "Unavailable"))
        rule_ui <- if (is.finite(r$thr) && is.finite(r$pct)) {
          div(class = "s6-rule-compare",
              div(span("Expected rise"), tags$b(step6_pct(r$pct, 2))),
              div(span("Recent WAPE"), tags$b(step6_pct(r$thr, 2))),
              span(class = "s6-rule-reason",
                   if (st == "deploy") "Above error threshold" else "At or below error threshold"))
        } else div(class = "s6-rule-compare", span(class = "s6-rule-reason", "Threshold unavailable"))
        tags$tr(
          tags$td(class = "s6-cell-rank", span(class = "s6-rank", sprintf("%02d", r$rank))),
          tags$td(class = "s6-cell-district", div(class = "s6-district", r$district_en, span(class = "s6-ko", r$district)),
                  div(class = "s6-job",
                      span(class = paste("bp-task-chip", if (r$direction == "Outbound") "bp-outbound" else "bp-inbound"),
                           span(class = "bp-task-dot"), task_of(r$direction),
                           span(class = "bp-task-divider"), r$direction))),
          tags$td(class = "s6-cell-increase", `data-label` = "Expected increase", tags$b(class = "s6-add", paste0("+", num(r$expected_add))),
                  div(class = "s6-sub", sprintf("+%.1f%% vs 3-mo avg", r$pct))),
          tags$td(class = "s6-cell-share", `data-label` = "Staff share", div(class = "s6-share", step6_pct(r$share)),
                  div(class = "s6-meter", `aria-hidden` = "true",
                      span(class = "s6-meter-deploy", style = sprintf("width:%.4f%%", r$share)))),
          tags$td(class = "s6-cell-recommendation", `data-label` = "Recommendation", span(class = paste("s6-status", paste0("s6-", st)),
                       if (st == "deploy") "Deploy now" else "Reserve"),
                  rule_ui,
                  tags$details(class = "s6-row-details",
                    tags$summary("Action & item mix"),
                    p(STEP6_ACTION[[r$direction]][[st]]),
                    div(class = "s6-items", tags$b("Usual top items · past 12 months"), div(items_ui)))),
          actual_ui)
      })
      tags$table(class = "s6-t", tags$thead(tags$tr(lapply(head_cells, function(x) tags$th(scope = "col", x)))),
                 tags$tbody(rows))
    })

    output$table_note <- renderUI({
      p <- picks()
      tagList(
        div(class = "s6-table-foot",
            span(if (nrow(p) < 5) sprintf("%d of 5 possible spots selected; only positive increases qualify.", nrow(p))
                 else "Five selected spots. Staff shares are relative proportions."),
            span("Recent WAPE = task-specific forecast error over the previous 12 months.")),
        p(class = "s6-table-rule-note",
          tags$b("Recommendation: "), "Deploy now if expected percentage rise > recent WAPE; otherwise reserve. The comparison uses unrounded values. This is a planning heuristic, not a statistical confidence interval."),
        if (show_actual()) p(class = "s6-table-rule-note",
          tags$b("Actual result: "), "A hit means the pair ranked in the actual top five, even if actual volume fell. Actual change is shown separately; only positive increases count toward surge coverage."))
    })

    # ---------- 6-2 Decision sentence ----------
    output$decision <- renderUI({
      p <- picks(); mlab <- step6_month_label(input$month)
      prev <- format(seq(as.Date(paste0(input$month, "-01")), by = "-1 month", length.out = 2)[2], "%B %Y")
      if (nrow(p) == 0) return(div(class = "s6-decision-note", h3("Dispatch summary"),
        sprintf("End of %s: %s expects no district-task to rise above normal in %s, so the manager keeps the usual staffing.",
                prev, input$model, mlab)))
      D <- p[p$deploy, ]; R <- p[!p$deploy, ]
      lst <- function(x) paste(sprintf("%s (%s) %s", x$district_en, task_of(x$direction), step6_pct(x$share)), collapse = ", ")
      main <- sprintf("End of %s: the operations manager selects %d spot%s for %s and splits temporary staff by expected increase.",
                      prev, nrow(p), if (nrow(p) == 1) "" else "s", mlab)
      dep <- if (nrow(D) == 1) sprintf(" Deploy now: %s of temporary staff, because its expected rise is larger than the model's recent error.", lst(D))
             else if (nrow(D) > 1) sprintf(" Deploy now: %s, together %s of temporary staff, because their expected rise is larger than the model's recent error.",
                                      lst(D), step6_pct(sum(D$share)))
             else " No spot rises clearly above the model's error, so no staff go out yet."
      rest <- if (nrow(R) == 1) sprintf(" Hold in reserve: %s, released when field data confirm the rise.", lst(R))
              else if (nrow(R) > 1) sprintf(" Hold in reserve: %s, together %s, released when field data confirm the rise.",
                                       lst(R), step6_pct(sum(R$share)))
      tail <- if (is_live()) {
        sprintf(" Based on 2023, spots selected this way covered about %s of the surge that the best possible 5 spots could cover.",
                step6_pct(year_cover(input$model)))
      } else if (show_actual()) {
        s <- score_all[score_all$ym == input$month & score_all$model == input$model, ]
        if (is.na(s$cover)) " In fact, no district-task rose above its 3-month average this month, so there was no surge to cover."
        else sprintf(" Result: %d of the %d selected spots were in the actual top 5 (deployed now: %d of %d, reserve: %d of %d). The selected spots covered %s of the surge that the best possible 5 spots could cover (random: %s).",
                     s$hits, nrow(p), sum(D$actual_rank <= 5), nrow(D), sum(R$actual_rank <= 5), nrow(R),
                     step6_pct(s$cover), step6_pct(s$cover_rnd))
      } else " Select 'Reveal actual results' to check this plan."
      div(class = "s6-decision-note", h3("Dispatch summary"),
          p(main, dep, rest), p(class = "s6-decision-secondary", tail))
    })

    # ---------- 6-3 Twelve-month check ----------
    output$surge_example <- renderUI({
      ym <- "2023-04"
      models <- STEP5_MODELS[STEP5_MODELS != "Baseline"]
      ap <- picks_all[picks_all$ym == ym & picks_all$model %in% models, , drop = FALSE]
      ss <- score_all[score_all$ym == ym & score_all$model %in% models, , drop = FALSE]
      metrics <- lapply(models, function(m) {
        x <- ap[ap$model == m, , drop = FALSE]
        z <- ss[ss$model == m, , drop = FALSE]
        data.frame(model = m, expected = sum(x$expected_add), net = sum(x$actual_add),
                   captured = z$got[1], benchmark = z$best5[1], cover = z$cover[1])
      })
      a <- do.call(rbind, metrics)
      validate(need(nrow(a) > 0 && all(is.finite(a$captured)) &&
                      all(is.finite(a$benchmark)) && a$benchmark[1] > 0,
                    "April 2023 backtest results unavailable."))
      signed <- function(x) paste0(if (x < 0) "−" else "+", num(abs(x)))
      maxrow <- which.max(a$expected)
      same_capture <- max(a$captured) - min(a$captured) < 1e-6
      ex <- a[a$model == "M1", , drop = FALSE][1, ]
      rows <- lapply(seq_len(nrow(a)), function(i) {
        x <- a[i, ]
        tags$tr(
          tags$td(tags$b(x$model)),
          tags$td(class = if (i == maxrow) "s6-april-high", signed(x$expected)),
          tags$td(class = if (x$net < 0) "s6-april-negative", signed(x$net)),
          tags$td(class = "s6-april-captured", num(x$captured)))
      })
      div(class = "s6-surge-explainer",
          div(class = "s6-explainer-title",
              h3("A larger forecast is not necessarily a better plan"),
              p("April 2023 · each model's own selected district–job pairs")),
          div(class = "s6-comparison-scroll s6-april-table",
              tags$table(
                  tags$thead(tags$tr(
                      tags$th(scope = "col", "Model"),
                      tags$th(scope = "col", "Forecasted increase"),
                      tags$th(scope = "col", "Actual net change"),
                      tags$th(scope = "col", "Actual surge captured"))),
                  tags$tbody(rows))),
          div(class = "s6-april-takeaway",
              if (same_capture)
                p(sprintf("%s forecast %s additional parcels, yet the net actual change at those locations was %s. All four models captured the same positive increase (%s parcels). A larger forecast does not mean more real surge was identified.",
                          a$model[maxrow], num(a$expected[maxrow]), signed(a$net[maxrow]), num(ex$captured)))
              else p("Forecasted increase and actual surge captured are different quantities; a large prediction does not guarantee more captured demand.")),
          div(class = "s6-surge-definition",
              h3("What does surge coverage measure?"),
              p("Actual change = actual parcel volume − the previous three months' average. Sum only positive changes at the selected locations; decreases do not cancel out increases. Compare with the positive changes at the five locations that actually rose the most."),
              div(class = "s6-formula",
                  div(class = "s6-formula-fraction",
                      div(class = "s6-formula-numerator", "Positive actual increase at selected locations"),
                      div(class = "s6-formula-denominator", "Positive actual increase at actual top five")),
                  span(class = "s6-formula-multiply", "× 100")),
              div(class = "s6-surge-worked",
                  div(class = "s6-worked-value",
                      span("Captured surge · M1"), tags$b(num(ex$captured))),
                  span(class = "s6-worked-operator", "÷"),
                  div(class = "s6-worked-value",
                      span("Actual top-five benchmark"), tags$b(num(ex$benchmark))),
                  span(class = "s6-worked-operator", "="),
                  div(class = "s6-worked-value s6-worked-result",
                      span("April coverage"), tags$b(step6_pct(ex$cover, 2)))),
              div(class = "s6-worked-track", role = "img",
                  `aria-label` = paste("April coverage", step6_pct(ex$cover, 2)),
                  span(style = sprintf("width:%.5f%%", ex$cover))),
              p(class = "s6-worked-note", "This is the percentage plotted for April in the monthly coverage chart. The figures measure demand captured, not staffing productivity.")))
    })

    output$kpi <- renderUI({
      m <- input$model; req(m)
      s <- score_all[score_all$model == m, ]
      pm <- picks_all[picks_all$model == m & picks_all$ym %in% months23, ]
      div(class = "s6-kpi",
          div(tags$b(step6_pct(year_cover(m))), span(sprintf("%s · surge covered", m))),
          div(tags$b(step6_pct(year_cover("Baseline"))), span("Seasonal naive · surge covered")),
          div(tags$b(step6_pct(rnd_year)), span("Random · surge covered")),
          div(tags$b(sprintf("%d / %d", sum(s$hits), sum(s$n_picks))), span(sprintf("%s · actual top-five hits", m))),
          div(style = "grid-column:1/-1;background:none;border:none;padding:0", span(sprintf(
            "Deployed-now spots: %d of %d were in the actual top 5. Reserve spots: %d of %d.%s",
            sum(pm$deploy & pm$actual_rank <= 5), sum(pm$deploy), sum(!pm$deploy & pm$actual_rank <= 5), sum(!pm$deploy),
            if (isTRUE(mean(pm$actual_rank[!pm$deploy] <= 5) >= mean(pm$actual_rank[pm$deploy] <= 5)))
              " A small % rise in a large district can still be a large rise in parcels, so keeping a reserve for those spots matters."
            else sprintf(" Deployed spots hit more often, as intended, but reserve spots still held %d of the %d hits, so the reserve share matters.",
                         sum(!pm$deploy & pm$actual_rank <= 5), sum(pm$actual_rank <= 5))))),
          if (sum(s$n_picks) < 60) div(style = "grid-column:1/-1;background:none;border:none;padding:0", span(sprintf(
            "Spots are selected only where a rise is expected (%d of 60 slots used). Step 5 counts a full top 5 every month, so its count can differ slightly.",
            sum(s$n_picks)))))
    })
    output$model_conclusion <- renderUI({
      compare <- vapply(STEP5_MODELS, year_cover, numeric(1))
      m_val <- STEP5_MODELS[which.max(validation_cover)]
      model_card <- function(m, caption, highlight = FALSE) {
        mae <- es$MAE[match(m, es$model)]
        div(class = paste("s6-performance-card", if (highlight) "s6-performance-surge" else "s6-performance-forecast"),
            div(class = "s6-performance-model", tags$b(m),
                span(class = "s6-performance-tag", caption)),
            div(class = "s6-performance-value", step6_pct(compare[m], 2)),
            span(class = "s6-performance-foot", "Surge covered · 2023 test"),
            div(class = "s6-performance-secondary",
                span("MAE (parcels)"), tags$b(num(mae))))
      }
      div(class = "s6-performance-overview",
          div(class = "s6-performance-cards",
              model_card("M1", "Lowest forecast error"),
              model_card("M2-1", "Highest surge covered", TRUE)),
          p(class = "s6-performance-note",
              sprintf("%s remains the default. %s also led 2022 validation coverage (%s); the 2023 backtest is a retrospective comparison, not a new model-selection step.",
                      best, m_val, step6_pct(max(validation_cover, na.rm = TRUE), 2))))
    })

    # Fixed retrospective comparison: independent of the currently selected model.
    output$direction_comparison <- renderUI({
      models <- c("M1", "M2-1")
      dirs <- c("Outbound", "Inbound")
      pp <- picks_all[picks_all$ym %in% months23 & picks_all$model %in% models, ]
      sc <- score_all[score_all$model %in% models, ]
      oracle <- sum(sc$best5[sc$model == models[1]])
      validate(need(is.finite(oracle) && oracle > 0, "No positive actual surge to compare."))

      totals <- sapply(models, function(m) {
        vapply(dirs, function(d) sum(pmax(pp$actual_add[pp$model == m & pp$direction == d], 0)), numeric(1))
      })
      rownames(totals) <- dirs
      gap <- totals[, models[2]] - totals[, models[1]]
      delta <- sum(gap)
      million <- function(x) sprintf("%.2fM", x / 1e6)
      signed_num <- function(x) paste0(if (x >= 0) "+" else "−", num(abs(x)))
      annual_rows <- lapply(models, function(m) {
        z <- sc[sc$model == m, ]
        vals <- totals[, m]
        share <- 100 * vals / oracle
        div(class = "s6-compare-row",
            div(class = "s6-compare-label",
                tags$b(m), span(sprintf("%d / %d hits", sum(z$hits), sum(z$n_picks)))),
            div(class = "s6-compare-main",
                div(class = "s6-compare-track",
                    role = "img",
                    `aria-label` = sprintf("%s: outbound %s, inbound %s actual parcels captured out of %s possible",
                                           m, num(vals[1]), num(vals[2]), num(oracle)),
                    span(class = "s6-compare-out", style = sprintf("width:%.5f%%", share[1])),
                    span(class = "s6-compare-in", style = sprintf("width:%.5f%%", share[2]))),
                div(class = "s6-compare-values",
                    span(class = "s6-out-text", paste("Outbound", num(vals[1]))),
                    span(class = "s6-in-text", paste("Inbound", num(vals[2]))))),
            div(class = "s6-compare-total",
                tags$b(step6_pct(sum(share), 2)), span(million(sum(vals)))))
      })

      a <- sc[sc$model == models[1], ]
      b <- sc[sc$model == models[2], ]
      pair <- merge(a, b, by = "ym", suffixes = c("_m1", "_m2"))
      focus <- pair[which.max(pair$got_m2 - pair$got_m1), , drop = FALSE]
      month <- focus$ym[1]
      old <- pp[pp$ym == month & pp$model == models[1], , drop = FALSE]
      new <- pp[pp$ym == month & pp$model == models[2], , drop = FALSE]
      extra <- new[new$direction == "Outbound" & !new$key %in% old$key &
                     new$actual_add > 0 & new$actual_rank <= 5, , drop = FALSE]
      extra <- extra[order(-extra$actual_add), , drop = FALSE]
      pmaxspot <- max(c(extra$actual_add, 1))
      ranks <- pred23[pred23$ym == month & pred23$model %in% models, , drop = FALSE]
      ranks <- ranks[order(ranks$model, -ranks$expected_add, ranks$district,
                           ranks$direction, method = "radix"), , drop = FALSE]
      ranks$forecast_rank <- ave(seq_len(nrow(ranks)), ranks$model, FUN = seq_along)
      ranks$key <- key_of(ranks$district, ranks$direction)
      forecast_cell <- function(m, key, selected) {
        q <- ranks[ranks$model == m & ranks$key == key, , drop = FALSE]
        if (!nrow(q)) return(span("Unavailable"))
        div(class = "s6-example-forecast",
            div(class = "s6-forecast-rank",
                tags$b(sprintf("#%d", q$forecast_rank[1])),
                span(class = if (selected) "s6-example-hit" else "s6-example-miss",
                     if (selected) "Selected" else "Not selected")),
            span(class = "s6-example-expected", paste0(signed_num(q$expected_add[1]), " expected")))
      }
      month_rows <- lapply(seq_len(nrow(extra)), function(i) {
        x <- extra[i, , drop = FALSE]
        div(class = "s6-example-row",
            div(class = "s6-example-district",
                tags$b(x$district_en), span(sprintf("Outbound · actual rank %d", x$actual_rank))),
            div(class = "s6-example-volume",
                tags$b(paste0("+", num(x$actual_add))),
                div(class = "s6-example-track",
                    span(style = sprintf("width:%.2f%%", 100 * x$actual_add / pmaxspot)))),
            forecast_cell("M1", x$key, FALSE),
            forecast_cell("M2-1", x$key, TRUE))
      })
      div(class = "s6-direction-comparison",
          div(class = "s6-compare-heading",
              div(h3("Same hits, different outcomes"),
                  p(sprintf("M1 and M2-1 both achieved %d/60 full top-five hits. Yet M2-1, which adds warehouse floor area, captured more actual surge than the default M1.",
                            hs$total_hits[match("M1", hs$model)]))),
              div(class = "s6-uplift", tags$b(sprintf("%+.2f pp", 100 * delta / oracle)),
                  span("Surge coverage gain"))),
          div(class = "s6-compare-legend",
              span(span(class = "s6-swatch s6-compare-out"), "Pickup · Outbound"),
              span(span(class = "s6-swatch s6-compare-in"), "Sorting & Delivery · Inbound"),
              span(span(class = "s6-swatch s6-compare-uncaptured"), "Gap to benchmark")),
          annual_rows,
          div(class = "s6-compare-scale",
              sprintf("Positive-increase selections only (including reserves). 100%% = %s parcels, the sum of each month's actual top-five positive increases.", num(oracle))),
          div(class = "s6-direction-delta",
              span("Additional actual parcels captured by M2-1"),
              div(span(class = "s6-out-text", "Outbound ", tags$b(signed_num(gap["Outbound"]))),
                  span(class = "s6-in-text", "Inbound ", tags$b(signed_num(gap["Inbound"]))))),
          div(class = "s6-example",
              div(class = "s6-example-heading",
                  div(h4(step6_month_label(month)),
                      p("The month with the largest net gain in captured volume across all 12 test months."),
                      div(class = "s6-case-cover",
                          span("Surge covered"),
                          tags$b(step6_pct(focus$cover_m1, 2)), span("M1"),
                          span(class = "s6-case-arrow", "→"),
                          tags$b(step6_pct(focus$cover_m2, 2)), span("M2-1"))),
                  div(class = "s6-case-gain",
                      tags$b(signed_num(focus$got_m2 - focus$got_m1)),
                      span("Additional parcels captured by M2-1"))),
              if (nrow(extra) > 0) div(class = "s6-example-table",
                  div(class = "s6-example-row s6-example-labels",
                      span("Actual top-five location"), span("Actual increase"), span("M1 forecast"), span("M2-1 forecast")),
                  month_rows),
              div(class = "s6-case-finding",
                  tags$b("Key finding"),
                  p("M2-1 moved these locations into its forecast top five, capturing large actual increases that M1 missed. Equal hit counts do not imply equal captured surge."))),
          p(class = "s6-example-note",
            "Forecast ranks are calculated among all 50 district–job pairs, using expected increases. Captured surge measures demand identified, not employee productivity or savings. The comparison does not establish a causal effect of warehouse floor area."))
    })

    output$model_comparison <- renderUI({
      wapes <- es$WAPE[match(STEP5_MODELS, es$model)]
      maes <- es$MAE[match(STEP5_MODELS, es$model)]
      coverage <- vapply(STEP5_MODELS, year_cover, numeric(1))
      rows <- lapply(seq_along(STEP5_MODELS), function(i) {
        m <- STEP5_MODELS[i]
        ss <- score_all[score_all$model == m, ]
        tags$tr(
          tags$td(tags$b(m)),
          tags$td(class = if (isTRUE(validation_cover[i] == max(validation_cover, na.rm = TRUE))) "s6-metric-best",
                  step6_pct(validation_cover[i], 2)),
          tags$td(class = if (isTRUE(maes[i] == min(maes, na.rm = TRUE))) "s6-metric-best",
                  num(maes[i])),
          tags$td(class = if (isTRUE(wapes[i] == min(wapes, na.rm = TRUE))) "s6-metric-best",
                  step6_pct(wapes[i], 2)),
          tags$td(sprintf("%d / %d", sum(ss$hits), sum(ss$n_picks))),
          tags$td(class = if (isTRUE(coverage[i] == max(coverage, na.rm = TRUE))) "s6-metric-best",
                  step6_pct(coverage[i], 2)))
      })
      div(class = "s6-model-comparison",
          div(class = "s6-comparison-scroll",
              tags$table(
                tags$thead(tags$tr(lapply(c("Model", "2022 validation coverage ↑", "2023 MAE (parcels) ↓", "2023 test WAPE ↓",
                                               "2023 hits / selected", "2023 test coverage ↑"),
                                               function(x) tags$th(scope = "col", x)))),
                tags$tbody(rows))),
          p(class = "d1-note", "Coverage uses the same positive-increase rule and the year-specific actual best-five denominator in both years. Hits count only selected locations. The original default was chosen by 2023 top-five hits, then WAPE. Re-evaluating the 2022 forecasts after the fact also favors M1; in future work, specify the decision metric using validation data before evaluating a held-out test period."))
    })

    output$year_plot <- renderPlot({
      m <- input$model; req(m)
      s <- score_all[score_all$model %in% unique(c(m, "Baseline")), c("ym", "model", "cover")]
      r <- score_all[score_all$model == m, ]
      s <- rbind(s, data.frame(ym = r$ym, model = "Random", cover = r$cover_rnd))
      s$series <- factor(ifelse(s$model == m & m != "Baseline", paste(m, "(selected)"), s$model),
                         levels = unique(c(paste(m, "(selected)"), "Baseline", "Random")))
      s$mon <- factor(month.abb[as.integer(substr(s$ym, 6, 7))], levels = month.abb)
      cols <- setNames(c("#425b73", "#a7afb8", "#d9dde2"), c(paste(m, "(selected)"), "Baseline", "Random"))
      if (m == "Baseline") { cols <- cols[-1]; cols["Baseline"] <- "#425b73" }
      nr <- unique(s$mon[is.na(s$cover)])
      fest <- factor(month.abb[as.integer(substr(fest_months, 6, 7))], levels = month.abb)
      g <- ggplot(s, aes(mon, cover, fill = series)) +
        scale_x_discrete(limits = month.abb) +          # set the discrete axis first so the bands can use 1..12
        annotate("rect", xmin = as.integer(fest) - 0.5, xmax = as.integer(fest) + 0.5, ymin = -Inf, ymax = Inf,
                 fill = "#cfaa62", alpha = 0.12) +
        geom_col(data = s[!is.na(s$cover), ], position = position_dodge(width = 0.8), width = 0.75) +
        scale_fill_manual(values = cols, name = NULL) +
        scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 105), breaks = seq(0, 100, 25)) +
        labs(x = "Month (2023) · orange band = holiday month (Seollal / Chuseok day)", y = "Surge covered",
             title = NULL) +
        s6_theme() + theme(legend.position = "top", legend.justification = "left")
      if (length(nr)) g <- g + annotate("text", x = as.integer(nr), y = 6, label = "no rise", colour = "#9ca3af", size = 3.6)
      g
    })

    # ---------- 6-4 Insight (generated from the selected model's 2023 results) ----------
    # Project-level conclusion: independent of the selected planner model.
    output$final_conclusion <- renderUI({
      m1_val <- validation_cover["M1"]
      m2_val <- validation_cover["M2-1"]
      m1_score <- score_all[score_all$model == "M1", , drop = FALSE]
      m2_score <- score_all[score_all$model == "M2-1", , drop = FALSE]
      m1_hits <- sum(m1_score$hits)
      m2_hits <- sum(m2_score$hits)
      m1_picks <- sum(m1_score$n_picks)
      m2_picks <- sum(m2_score$n_picks)
      div(class = "s6-final-conclusion",
          h3("Final conclusion"),
          div(class = "s6-conclusion-models",
              div(class = "s6-conclusion-model",
                  span(class = "s6-conclusion-label", "Current recommendation"),
                  tags$b("M1"),
                  p(tags$strong("Better forecasting accuracy. "), sprintf("M1 achieved the lowest MAE and WAPE in 2023 and the highest 2022 validation surge coverage (%s). Retain M1 as the default forecast model.", step6_pct(m1_val, 2)))),
              div(class = "s6-conclusion-model",
                  span(class = "s6-conclusion-label", "Candidate for further evaluation"),
                  tags$b("M2-1"),
                  p(tags$strong("Better staffing-priority performance in 2023. "),
                    if (m1_hits == m2_hits && m1_picks == m2_picks)
                      sprintf("Both models achieved %d/%d hits, but M2-1 captured more of the actual parcel surge (%s vs %s for M1), despite higher forecasting error.",
                              m2_hits, m2_picks, step6_pct(year_cover("M2-1"), 2), step6_pct(year_cover("M1"), 2))
                    else sprintf("M2-1 achieved %d/%d hits versus %d/%d for M1, with surge coverage of %s versus %s for M1.",
                                 m2_hits, m2_picks, m1_hits, m1_picks, step6_pct(year_cover("M2-1"), 2), step6_pct(year_cover("M1"), 2)),
                    sprintf("Its 2022 validation coverage was %s.", step6_pct(m2_val, 2))))),
          div(class = "s6-conclusion-finding",
              tags$b("Key finding"),
              p("The model with the lowest forecasting error is not necessarily the best model for an operational decision.")),
          div(class = "s6-conclusion-followup",
              tags$b("Next step"),
              p("Simulate increasing and decreasing staffing under a fixed workforce and select a model using a prespecified operational objective on validation data. Evaluate it on a new held-out period.")),
          p(class = "s6-conclusion-scope",
              "Limitation: the original default was chosen using 2023 top-five hits and WAPE. The 2022 validation comparison was evaluated retrospectively, so the 2023 results are not an independent post-selection test."))
    })

    output$insight <- renderUI({
      m <- input$model; req(m)
      p <- picks_all[picks_all$model == m & picks_all$ym %in% months23, ]
      validate(need(nrow(p) > 0, "No positive-increase selections for this model in 2023."))
      s <- score_all[score_all$model == m, ]
      ul <- function(...) tags$ul(style = "padding-left:18px;margin:0", ...)

      # Where: pair picked most often, and pair most often in the ACTUAL top 5
      freq <- sort(table(paste0(p$district_en, " (", task_of(p$direction), ")")), decreasing = TRUE)
      at <- act[act$actual_rank <= 5, ]
      afreq <- sort(table(paste0(en(at$district), " (", task_of(at$direction), ")")), decreasing = TRUE)
      top_pair <- names(freq)[1]
      tp <- p[paste0(p$district_en, " (", task_of(p$direction), ")") == top_pair, ][1, ]
      mx <- item_mix("2024-01", tp$key)[[1]]      # usual mix over 2023
      mix_txt <- if (is.null(mx)) "" else sprintf(" Over 2023 its volume was led by %s.",
        paste(sprintf("%s (%s)", item_en(names(mx$top)[1:2]), step6_pct(mx$top[1:2] * 100)), collapse = " and "))

      # Which task: share of picks that were in the actual top 5, by direction
      prec <- tapply(p$actual_rank <= 5, p$direction, mean) * 100
      npk  <- table(p$direction)
      better <- names(which.max(prec))
      # When: holiday vs other months
      fc <- with(s[s$ym %in% fest_months, ], sum(got) / sum(best5) * 100)
      # Step 1 link: Seoul volume in holiday months vs the previous 3-month average (2019-2023)
      tot <- tapply(vd$volume, list(vd$ym, vd$direction), sum)
      tot <- tot[order(rownames(tot)), , drop = FALSE]
      prev3 <- apply(tot, 2, function(x) c(NA, as.numeric(stats::filter(x, rep(1 / 3, 3), sides = 1))[-length(x)]))
      r3 <- (tot / prev3 - 1) * 100
      rownames(r3) <- rownames(tot)
      r3 <- r3[rownames(r3) >= "2019-01", , drop = FALSE]
      is_h <- rownames(r3) %in% STEP6_HOLIDAY_YM
      hdrop <- colMeans(r3[is_h, , drop = FALSE], na.rm = TRUE)
      hother <- colMeans(r3[!is_h, , drop = FALSE], na.rm = TRUE)
      fest_best <- s$best5[s$ym %in% fest_months]
      fest_lab <- month.abb[as.integer(substr(s$ym[s$ym %in% fest_months], 6, 7))]
      nc <- with(s[!s$ym %in% fest_months, ], sum(got) / sum(best5) * 100)
      yc <- year_cover(m); bc <- year_cover("Baseline")
      dep_avg <- mean(tapply(p$share * p$deploy, p$ym, sum))

      div(class = "d1-ins",
          div(class = "d1-eb", style = "margin-bottom:8px", "RESULT SUMMARY · ANSWER TO THE MISSION"),
          div(class = "d1-grid2",
              div(class = "d1-cell", tags$b("Where (answer to Step 0)"), ul(
                tags$li(sprintf("%s selected %s most often (%d of 12 months).%s", m, top_pair, as.integer(freq[1]), mix_txt)),
                tags$li(sprintf("In reality, %s was in the top 5 most often (%d of 12 months).", names(afreq)[1], as.integer(afreq[1]))),
                tags$li("The leading items are a hint about what drives the rise (hypothesis from Step 2), not a model result."))),
              div(class = "d1-cell", tags$b("How much it helps"), ul(
                tags$li(sprintf("Selecting only 5 of 50 district-tasks (10%%), %s covered %s of the surge that the best possible 5 spots could cover. Baseline covered %s, random about %s.",
                                m, step6_pct(yc), step6_pct(bc), step6_pct(rnd_year))),
                tags$li(sprintf("It caught %d of 60 actual top-5 spots, about %.1f× random.", sum(s$hits), sum(s$hits) / (12 * res$random_hit_expected))))),
              div(class = "d1-cell", tags$b("When and in which task"), ul(
                tags$li(sprintf("Holiday months: %s covered vs %s in other months. %s", step6_pct(fc), step6_pct(nc),
                                if (is.finite(fc) && is.finite(nc) && fc < nc) "Holiday surges are harder to place: check those months with field information too."
                                else "The plan held up in holiday months.")),
                tags$li(sprintf(paste0("Why (link to Step 1): Seoul parcel volume falls in the Seollal / Chuseok month. ",
                                       "In 2019-2023 it was %+.1f%% (pickup) and %+.1f%% (sorting & delivery) against the previous 3-month average, ",
                                       "while other months averaged %+.1f%% and %+.1f%%. So few spots rise at all and the surge to cover is small (%s), ",
                                       "and missing one spot drops coverage to 0%%."),
                                hdrop["Outbound"], hdrop["Inbound"], hother["Outbound"], hother["Inbound"],
                                paste(sprintf("%s 2023: %s parcels", fest_lab, format(round(fest_best), big.mark = ",")), collapse = "; "))),
                tags$li(sprintf("Of %d selected %s spots, %s were in the actual top 5; of %d selected %s spots, %s. Selection was more accurate for %s staff.",
                                as.integer(npk["Outbound"]), "pickup", step6_pct(prec["Outbound"]),
                                as.integer(npk["Inbound"]), "sorting & delivery", step6_pct(prec["Inbound"]),
                                tolower(task_of(better)))))),
              div(class = "d1-cell", tags$b("What it means for the business (hypotheses)"), ul(
                tags$li(tags$strong("Company: "), sprintf("instead of adding staff to all 50 district-tasks, the plan selects 5 spots and splits temporary staff by expected increase. In 2023 about %s of the staff went out at once on average; the rest waited in reserve for field data, so no one is sent on a rise the model cannot tell from its own error.", step6_pct(dep_avg))),
                tags$li(tags$strong("Sellers (pickup): "), "when outbound rises and pickup staff are already there, parcels leave on the promised day, which protects small online sellers' ratings."),
                tags$li(tags$strong("Customers (sorting & delivery): "), "when inbound rises, extra sorting and delivery staff help keep delivery days from slipping, especially before holidays."))))
      )
    })
  })
}

# ---- Standalone test (uncomment; needs d1_data from tab_data1.R) ----------------------
# source("R/step5_forecast.R", encoding = "UTF-8"); source("R/step6_decision.R", encoding = "UTF-8")
