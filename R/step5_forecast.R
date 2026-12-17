# ============================================================
# R/step5_forecast.R  -  Project 3 · Data 1 tab · Step 5 Forecast module
#
#  - Reads ONLY the pre-computed data/forecast_results.rds (built by prepare_forecast.R).
#    No model is trained or predicted while the app runs (ranger is not needed).
#  - The RDS stores Korean labels (districts, periods, variable labels). All of them are
#    mapped to English ONCE at load time in step5_to_english(); the UI only uses the
#    English columns. Unmapped values stop the app with a clear message.
#  - Usage: UI  -> step5_ui(ns("step5"))     server -> step5_server("step5")
#    Embedded in R/tab_data1.R as step(5, "Forecast", ...), which already renders the
#    "STEP 5 · FORECAST" eyebrow and the h3 title, so this module starts with the content.
#  - Styling: boxes use the .d1-panel class defined in tab_data1.R (d1_css).
#  - Packages: shiny, plotly (everything else is base R)
# ============================================================

# Pre-computed results: data/forecast_results.rds (project root) or forecast_results.rds (working folder)
STEP5_RDS_CANDIDATES <- c(file.path("data", "forecast_results.rds"), "forecast_results.rds")
STEP5_RDS_PATH <- local({
  hit <- STEP5_RDS_CANDIDATES[file.exists(STEP5_RDS_CANDIDATES)][1]
  if (is.na(hit)) STEP5_RDS_CANDIDATES[1] else hit
})
STEP5_MODELS   <- c("Baseline", "M1", "M2-1", "M2-2", "M3")
STEP5_PERIODS  <- c("Overall", "Holiday months", "Non-holiday months")
STEP5_MONTHS   <- sprintf("2023-%02d", 1:12)

# ---- Korean -> English display mappings ------------------------------------------
# Seoul district names: official Revised Romanization used by the Seoul Metropolitan Government
STEP5_DISTRICT_EN <- c(
  "강남구" = "Gangnam-gu",   "강동구" = "Gangdong-gu",  "강북구" = "Gangbuk-gu",
  "강서구" = "Gangseo-gu",   "관악구" = "Gwanak-gu",    "광진구" = "Gwangjin-gu",
  "구로구" = "Guro-gu",      "금천구" = "Geumcheon-gu", "노원구" = "Nowon-gu",
  "도봉구" = "Dobong-gu",    "동대문구" = "Dongdaemun-gu", "동작구" = "Dongjak-gu",
  "마포구" = "Mapo-gu",      "서대문구" = "Seodaemun-gu", "서초구" = "Seocho-gu",
  "성동구" = "Seongdong-gu", "성북구" = "Seongbuk-gu",  "송파구" = "Songpa-gu",
  "양천구" = "Yangcheon-gu", "영등포구" = "Yeongdeungpo-gu", "용산구" = "Yongsan-gu",
  "은평구" = "Eunpyeong-gu", "종로구" = "Jongno-gu",    "중구" = "Jung-gu",
  "중랑구" = "Jungnang-gu"
)
STEP5_PERIOD_EN <- c("전체" = "Overall", "명절 달" = "Holiday months", "비명절 달" = "Non-holiday months")
STEP5_TASK_EN   <- c("Outbound" = "Pickup", "Inbound" = "Sorting & Delivery")
STEP5_GROUP_EN  <- c("과거 물량" = "Past volume", "달력" = "Calendar",
                     "창고 연면적" = "Warehouse area", "과거 품목 구성비" = "Past item mix")
# Variable labels keyed by the ASCII variable name stored in the RDS
STEP5_VAR_EN <- c(
  lag1 = "Previous-month volume", roll3_mean = "3-month average volume",
  lag12 = "Same month last year", n_weekdays = "Weekdays in month",
  n_holidays = "Public holidays in month", n_pre_festival_days = "Pre-Seollal/Chuseok days (14-day window)",
  warehouse_area_m2 = "Warehouse floor area",
  share_furniture = "Item mix: Furniture & Interior", share_etc = "Item mix: Other",
  share_book_music = "Item mix: Books & Music", share_digital = "Item mix: Digital & Appliances",
  share_living_health = "Item mix: Living & Health", share_sports = "Item mix: Sports & Leisure",
  share_food = "Item mix: Food", share_baby = "Item mix: Baby & Kids",
  share_fashion_clothing = "Item mix: Apparel", share_fashion_acc = "Item mix: Fashion Accessories",
  share_beauty = "Item mix: Beauty"
)

STEP5_MODEL_COLORS  <- c("Baseline" = "#9E9E9E", "M1" = "#1F77B4", "M2-1" = "#17BECF",
                         "M2-2" = "#FF7F0E", "M3" = "#9467BD")
STEP5_PERIOD_COLORS <- setNames(c("#4C72B0", "#DD8452", "#55A868"), STEP5_PERIODS)
STEP5_GROUP_COLORS  <- c("Past volume" = "#1F77B4", "Calendar" = "#2CA02C",
                         "Warehouse area" = "#8C564B", "Past item mix" = "#FF7F0E")

# Strict lookup: every value must have an English label (no silent Korean leftovers)
step5_map <- function(x, dict, what) {
  out <- unname(dict[as.character(x)])
  if (anyNA(out)) stop("Step 5: no English label for ", what, ": ",
                       paste(unique(x[is.na(out)]), collapse = ", "))
  out
}
step5_district_task <- function(district_en, direction) {
  sprintf("%s (%s)", district_en, step5_map(direction, STEP5_TASK_EN, "direction"))
}
# hit_counts stores Top-5 lists as "송파구 Inbound, 강남구 Outbound, ..."
step5_translate_keys <- function(s) {
  vapply(strsplit(s, ", ", fixed = TRUE), function(keys) {
    if (length(keys) == 0 || all(keys == "")) return("none")
    parts <- strsplit(keys, " ", fixed = TRUE)
    paste(step5_district_task(step5_map(vapply(parts, `[`, "", 1), STEP5_DISTRICT_EN, "district"),
                              vapply(parts, `[`, "", 2)), collapse = ", ")
  }, character(1))
}

# Add English display columns once (RDS itself is never modified)
step5_to_english <- function(res) {
  res$error_summary$period      <- step5_map(res$error_summary$period, STEP5_PERIOD_EN, "period")
  res$error_by_direction$period <- step5_map(res$error_by_direction$period, STEP5_PERIOD_EN, "period")
  vi <- res$var_importance
  vi$variable_en <- step5_map(vi$variable, STEP5_VAR_EN, "variable")
  vi$group_en    <- step5_map(vi$variable_group, STEP5_GROUP_EN, "variable group")
  res$var_importance <- vi
  t5 <- res$top5_monthly
  t5$ym          <- t5[["연월"]]
  t5$district_en <- step5_map(t5[["자치구"]], STEP5_DISTRICT_EN, "district")
  t5$task_en     <- step5_map(t5$direction, STEP5_TASK_EN, "direction")
  res$top5_monthly <- t5
  hc <- res$hit_counts
  hc$ym             <- hc[["연월"]]
  hc$actual_top5_en <- step5_translate_keys(hc$actual_top5)
  hc$hit_names_en   <- step5_translate_keys(hc$hit_names)
  res$hit_counts <- hc
  res
}

# Read the RDS once and reuse it across sessions
step5_load_results <- local({
  cache <- list()
  function(path = STEP5_RDS_PATH) {
    if (is.null(cache[[path]])) {
      if (!file.exists(path)) {
        stop("Step 5: '", path, "' not found. Run prepare_forecast.R first.")
      }
      res <- readRDS(path)
      need <- c("error_summary", "error_by_direction", "var_importance",
                "top5_monthly", "hit_counts", "hit_summary", "meta")
      miss <- setdiff(need, names(res))
      if (length(miss) > 0) stop("Step 5: objects missing from the RDS: ", paste(miss, collapse = ", "))
      cache[[path]] <<- step5_to_english(res)
    }
    cache[[path]]
  }
})

step5_fmt_int <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
step5_fmt_pct <- function(x, d = 2) sprintf(paste0("%.", d, "f%%"), x)

# ---- UI ---------------------------------------------------------------------------
step5_ui <- function(id) {
  ns <- NS(id)
  # same card style as Steps 0–4 (.d1-panel in tab_data1.R)
  panel <- function(...) div(class = "d1-panel", ...)

  tagList(
    # light-green highlight for the best (lowest) value in the error table
    tags$style(HTML(paste0(
      ".s5-err td.s5-best{background:#eef3ef !important;font-weight:600}",
      # table on the left, chart on the right; wraps to stacked on narrow screens
      ".s5-row{display:flex;flex-wrap:wrap;gap:16px;align-items:flex-start}",
      ".s5-left{flex:0 0 auto;max-width:100%;overflow-x:auto}",
      ".s5-right{flex:1 1 420px;min-width:0}",
      # smaller table for 5-3
      ".s5-small .table{font-size:12px;margin-bottom:0}",
      ".s5-small .table>thead>tr>th,.s5-small .table>tbody>tr>td{padding:3px 7px}",
      # 5-1 and 5-3: table and chart side by side at the same height, table centred vertically
      ".s5-mid{align-items:center}",
      ".s5-mid .s5-left{flex:0 0 440px}",
      ".s5-mid .table>thead>tr>th{white-space:nowrap}",
      ".s5-mid .table{font-size:14px;margin-bottom:6px;width:100% !important}",
      ".s5-mid .table>thead>tr>th,.s5-mid .table>tbody>tr>td{padding:9px 12px}",
      # rows 2-3 = M1 and M2-1, the two models with the most hits (Staff Allocation candidates)
      ".s5-hits .table>tbody>tr:nth-child(2)>td,.s5-hits .table>tbody>tr:nth-child(3)>td{background:#eef3ef !important;font-weight:600}"))),
    # eyebrow + title come from step(5, ...) in tab_data1.R; one-line lead like Steps 2–4
    div(class = "d1-en", "Put the three items together: five forecast tools"),
    # 1. Model line-up
    panel(
        p("Five models forecast next month's total parcel volume for each of Seoul's 25 districts",
          "× 2 tasks (Inbound / Outbound). They are compared on month-by-month forecasts for",
          "January–December 2023 (trained on 2018–2022; all results pre-computed)."),
        div(style = "overflow-x:auto;", tableOutput(ns("model_table"))),
        helpText("Past volume = previous month, 3-month average, same month last year.",
                 "Calendar = weekdays, public holidays, days in the 14-day window before Seollal/Chuseok.",
                 "Item mix = share of each of 11 item categories over the previous 12 months.")
    ),

    # 2. Error comparison (5-1): table on the left, bar chart on the right
    panel(
        h4("Forecast error by model · 2023"),
        fluidRow(
          column(6, radioButtons(ns("err_scope"), "Scope",
                                 choices = c("All (combined)" = "all", "Inbound", "Outbound"), inline = TRUE)),
          column(6, radioButtons(ns("err_metric"), "Chart metric",
                                 choices = c("WAPE (%)" = "WAPE", "MAE (parcels)" = "MAE"), inline = TRUE))
        ),
        uiOutput(ns("err_winner")),
        div(class = "s5-row s5-mid",
            div(class = "s5-left", uiOutput(ns("err_table"))),
            div(class = "s5-right", plotly::plotlyOutput(ns("err_plot"), height = "330px"))),
        helpText("Table = whole of 2023. WAPE = Σ|actual − forecast| / Σ actual × 100. Shading indicates the lowest error in the column.",
                 "The chart also splits holiday months (months containing Seollal or Chuseok day: 2023-01, 2023-09) from the other months.",
                 "The WAPE axis is fixed across All / Inbound / Outbound so the bars can be compared.")
    ),

    # 3. Variable importance
    panel(
        h4("Permutation variable importance"),
        # controls on top, chart full width: long variable labels need ~270px on the left
        fluidRow(
          column(3, selectInput(ns("vi_model"), "Model", choices = STEP5_MODELS[-1], selected = "M1")),
          column(3, radioButtons(ns("vi_dir"), "Direction", choices = c("Inbound", "Outbound"), inline = TRUE)),
          column(6, helpText("Importance is rescaled to sum to 100% within each model and direction.",
                             "Baseline has no input variables, so it is not shown."))
        ),
        plotly::plotlyOutput(ns("vi_plot"), height = "460px")
    ),

    # 4. Hit counts (5-3): table on the left, chart on the right, both about the same height
    #    (the monthly top-5 list itself is shown in Staff Allocation's placement table)
    panel(
        h4("Monthly top-five hits"),
        div(class = "s5-row s5-mid s5-hits",
            div(class = "s5-left", tableOutput(ns("hit_table")),
                p(class = "d1-note", style = "margin:0",
                  "Highlighted rows: models with the most hits in 2023.")),
            div(class = "s5-right", plotly::plotlyOutput(ns("hit_plot"), height = "330px"))),
        helpText("A model's top 5 = the 5 district × direction pairs with the largest expected increase",
                 "(forecast − average actual volume of the previous 3 months); Staff Allocation turns this list into a staffing plan.",
                 "Hits = overlap between a model's top 5 and the actual top 5 among all 50 pairs.",
                 "Picking 5 at random gives 5 × 5 / 50 = 0.5 hits on average.")
    ),

    # 6. How to read + summary (light grey like the .d1-ins insight area)
    div(class = "d1-panel", style = "background:#f9fafb;",
        uiOutput(ns("summary_box")))
  )
}

# ---- Server -----------------------------------------------------------------------
step5_server <- function(id, rds_path = STEP5_RDS_PATH) {
  moduleServer(id, function(input, output, session) {
    res <- step5_load_results(rds_path)          # pre-computed results only (no retraining)
    plotly_cfg <- function(p) plotly::config(p, displayModeBar = FALSE)

    # 1. Model line-up table -----------------------------------------------------
    output$model_table <- renderTable({
      fs <- res$meta$feature_sets
      has <- function(m, vars) if (m == "Baseline") "" else if (all(vars %in% fs[[m]])) "✓" else ""
      item_vars <- res$meta$item_map$var
      data.frame(
        Model = STEP5_MODELS,
        # short headers keep the table compact; details are in the note under the table
        `Past volume` = vapply(STEP5_MODELS, has, "", vars = c("lag1", "roll3_mean", "lag12")),
        Calendar = vapply(STEP5_MODELS, has, "", vars = c("n_weekdays", "n_holidays", "n_pre_festival_days")),
        `Warehouse area` = vapply(STEP5_MODELS, has, "", vars = "warehouse_area_m2"),
        `Item mix` = vapply(STEP5_MODELS, has, "", vars = item_vars),
        `# Inputs` = vapply(STEP5_MODELS, function(m) if (m == "Baseline") "–" else as.character(length(fs[[m]])), ""),
        Description = c("Same month last year (benchmark)",
                        "Random Forest, core inputs", "M1 + warehouse area", "M1 + item mix",
                        "M1 + warehouse area + item mix"),
        check.names = FALSE
      )
    }, striped = TRUE, bordered = TRUE, align = "lcccccl")

    # 2. Error comparison --------------------------------------------------------
    err_data <- reactive({
      d <- if (input$err_scope == "all") res$error_summary
           else res$error_by_direction[res$error_by_direction$direction == input$err_scope, ]
      d$model  <- factor(d$model, levels = STEP5_MODELS)
      d$period <- factor(d$period, levels = STEP5_PERIODS)
      d[order(d$model, d$period), ]
    })

    # Highlight both forecast-error metrics for the currently selected scope.
    output$err_winner <- renderUI({
      d <- err_data()
      dp <- d[d$period == "Overall", , drop = FALSE]
      req(nrow(dp) > 0)
      i_mae <- which.min(dp$MAE)
      i_wape <- which.min(dp$WAPE)
      req(length(i_mae) == 1L, length(i_wape) == 1L)
      same <- i_mae == i_wape
      scope_label <- if (input$err_scope == "all") "All districts and jobs" else input$err_scope
      div(class = "s5-winner",
          div(class = "s5-winner-model",
              span(paste("2023 ·", scope_label)),
              tags$b(if (same) paste(as.character(dp$model[i_mae]), "· lowest MAE and WAPE") else "Lowest forecast error")),
          div(class = "s5-winner-metric",
              span(if (same) "MAE (parcels)" else paste(dp$model[i_mae], "· MAE (parcels)")),
              tags$b(step5_fmt_int(dp$MAE[i_mae]))),
          div(class = "s5-winner-metric",
              span(if (same) "WAPE" else paste(dp$model[i_wape], "· WAPE")),
              tags$b(step5_fmt_pct(dp$WAPE[i_wape]))))
    })

    # Overall (whole 2023) only; emphasize the model that wins both metrics.
    output$err_table <- renderUI({
      d <- err_data()
      dp <- d[d$period == "Overall", ]
      dp <- dp[match(STEP5_MODELS, as.character(dp$model)), ]
      cell <- function(txt, best) tags$td(class = if (best) "s5-best", style = "text-align:right", txt)
      tags$table(class = "table table-striped table-bordered shiny-table s5-err", style = "width:auto",
        tags$thead(tags$tr(tags$th("Model"), tags$th(style = "text-align:right", "MAE (parcels)"),
                           tags$th(style = "text-align:right", "WAPE"))),
        tags$tbody(lapply(seq_len(nrow(dp)), function(i) tags$tr(
          class = if (isTRUE(dp$MAE[i] == min(dp$MAE) && dp$WAPE[i] == min(dp$WAPE))) "s5-winning-row",
          tags$td(as.character(dp$model[i])),
          cell(step5_fmt_int(dp$MAE[i]), dp$MAE[i] == min(dp$MAE)),
          cell(step5_fmt_pct(dp$WAPE[i]), dp$WAPE[i] == min(dp$WAPE))))))
    })

    # one WAPE axis for All / Inbound / Outbound (max over every scope, model and period)
    wape_ymax <- max(res$error_summary$WAPE, res$error_by_direction$WAPE) * 1.15

    output$err_plot <- plotly::renderPlotly({
      d <- err_data()
      metric <- input$err_metric
      d$value <- d[[metric]]
      d$label <- if (metric == "WAPE") step5_fmt_pct(d$value, 1) else step5_fmt_int(d$value)
      plotly::plot_ly(d, x = ~model, y = ~value, color = ~period, colors = STEP5_PERIOD_COLORS,
                      type = "bar", text = ~label, textposition = "outside", cliponaxis = FALSE,
                      hovertemplate = paste0("%{x} · %{fullData.name}<br>", metric, ": %{text}<extra></extra>")) |>
        plotly::layout(barmode = "group",
                       xaxis = list(title = ""),
                       yaxis = list(title = if (metric == "WAPE") "WAPE (%)" else "MAE (parcels)",
                                    range = c(0, if (metric == "WAPE") wape_ymax else max(d$value) * 1.15)),
                       # legend in one row just above the bars, so the chart stays as short as the table
                       legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom"),
                       margin = list(t = 36)) |>
        plotly_cfg()
    })

    # 3. Variable importance -----------------------------------------------------
    output$vi_plot <- plotly::renderPlotly({
      vi <- res$var_importance
      d <- vi[vi$model == input$vi_model & vi$direction == input$vi_dir, ]
      validate(need(nrow(d) > 0, "No variable importance for this model and direction."))
      d <- d[order(d$importance_pct), ]
      d$variable_en <- factor(d$variable_en, levels = d$variable_en)
      d$group_en    <- factor(d$group_en, levels = names(STEP5_GROUP_COLORS))
      plotly::plot_ly(d, x = ~importance_pct, y = ~variable_en, color = ~group_en,
                      colors = STEP5_GROUP_COLORS, type = "bar", orientation = "h",
                      hovertemplate = "%{y}<br>Share of importance: %{x:.1f}%<extra></extra>") |>
        # fixed left margin so long labels never sit under the bars
        plotly::layout(xaxis = list(title = "Share of importance (%)"),
                       yaxis = list(title = "", automargin = FALSE, ticksuffix = "  "),
                       margin = list(l = 270, b = 90),
                       # legend below the x-axis title (it may wrap on narrow screens)
                       legend = list(orientation = "h", x = 0, y = -0.18, yanchor = "top")) |>
        plotly_cfg()
    })

    # 4. Hit counts --------------------------------------------------------------
    # (the monthly top-5 table was removed: Staff Allocation's placement table shows the same list)
    output$hit_plot <- plotly::renderPlotly({
      hc <- res$hit_counts
      hc$model <- factor(hc$model, levels = STEP5_MODELS)
      # short month labels (Jan…Dec) keep the axis readable on narrow screens; year is in the axis title
      hc$mon <- factor(month.abb[as.integer(substr(hc$ym, 6, 7))], levels = month.abb)
      rnd <- if (!is.null(res$random_hit_expected)) res$random_hit_expected else 0.5
      plotly::plot_ly(hc, x = ~mon, y = ~hits, color = ~model, colors = STEP5_MODEL_COLORS, type = "bar",
                      hovertemplate = "%{x} 2023 · %{fullData.name}<br>Hits: %{y} / 5<extra></extra>") |>
        plotly::layout(
          barmode = "group",
          # explicit category order: plotly otherwise sorts the month labels alphabetically
          xaxis = list(title = "Month (2023)", type = "category",
                       categoryorder = "array", categoryarray = month.abb),
          yaxis = list(title = "Hits (0–5)", range = c(0, 5.2), dtick = 1),
          # legend in one row above the chart, so the chart stays as short as the table
          legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom"),
          margin = list(t = 36, b = 40),
          # random-pick reference line; its label lives in the legend so it never covers the bars
          shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = rnd, y1 = rnd,
                             line = list(dash = "dash", color = "#d62728", width = 2)))
        ) |>
        plotly::add_trace(x = month.abb[1], y = rnd, type = "scatter", mode = "lines",
                          line = list(dash = "dash", color = "#d62728", width = 2),
                          name = sprintf("Random pick (%.1f)", rnd), color = NULL,
                          hoverinfo = "skip", inherit = FALSE) |>
        plotly_cfg()
    })

    output$hit_table <- renderTable({
      hs <- res$hit_summary
      hs <- hs[match(STEP5_MODELS, hs$model), ]
      data.frame(Model = hs$model,
                 `Total hits (12 mo)` = sprintf("%d / %d", as.integer(hs$total_hits), as.integer(hs$months) * 5L),
                 `Avg / month` = sprintf("%.2f", hs$mean_hits),
                 `vs. random` = sprintf("%.1f×", hs$lift_vs_random),
                 check.names = FALSE)
    }, striped = TRUE, bordered = TRUE, spacing = "xs", align = "lrrr")

    # 6. How to read + summary (generated from the RDS values) ---------------------
    output$summary_box <- renderUI({
      es <- res$error_summary
      w  <- function(m, p = "Overall") es$WAPE[es$model == m & es$period == p]
      rf_models <- STEP5_MODELS[-1]
      wape_rf   <- vapply(rf_models, w, numeric(1))
      best      <- rf_models[which.min(wape_rf)]
      base_w    <- w("Baseline"); best_w <- w(best)
      ratio     <- best_w / base_w
      ratio_txt <- if (abs(ratio - 0.5) < 0.05) "about half" else sprintf("about %.0f%%", ratio * 100)

      # Effect of extra inputs: WAPE difference vs. M1 (percentage points)
      extra <- c("M2-1", "M2-2", "M3")
      diff_pp <- vapply(extra, w, numeric(1)) - w("M1")
      extra_txt <- if (all(diff_pp >= 0)) {
        sprintf("Adding warehouse area and/or past item mix (M2-1, M2-2, M3) raised WAPE by %.2f–%.2f pp versus M1, so the extra inputs did not improve accuracy.",
                min(diff_pp), max(diff_pp))
      } else {
        better <- extra[diff_pp < 0]
        sprintf("Among the extended models, %s beat M1 (%s).", paste(better, collapse = ", "),
                paste(sprintf("%s %+.2f pp", better, diff_pp[diff_pp < 0]), collapse = ", "))
      }

      fest_txt <- sprintf("%s's WAPE is %s in holiday months and %s in non-holiday months.",
                          best, step5_fmt_pct(w(best, "Holiday months")), step5_fmt_pct(w(best, "Non-holiday months")))

      # Share of importance held by past-volume inputs (best model, average of both directions)
      vi <- res$var_importance[res$var_importance$model == best, ]
      past_share <- mean(tapply(vi$importance_pct * (vi$group_en == "Past volume"), vi$direction, sum))

      # Hit counts
      hs <- res$hit_summary
      rnd <- if (!is.null(res$random_hit_expected)) res$random_hit_expected else 0.5
      lift_rng  <- range(hs$lift_vs_random)
      base_hits <- hs$total_hits[hs$model == "Baseline"]
      best_hits <- hs$total_hits[hs$model == best]
      top_hit   <- paste(hs$model[hs$total_hits == max(hs$total_hits)], collapse = " and ")

      tagList(
        h4("How to Read the Charts", style = "margin-top:0;"),
        tags$ul(
          tags$li(strong("5-1 Error: "), "Lower bars are better. WAPE is a relative error (%) that lets large and small districts be compared together; MAE is the average error in parcels per district-task pair."),
          tags$li(strong("5-2 Variable importance: "), "A longer bar means the forecast gets much worse when that input is shuffled, so the model relies on it more."),
          tags$li(strong("5-3 Hits: "),sprintf("Bars above the red dashed line (random pick, %.1f hits) mean the model found growing districts better than chance.", rnd))
        ),
        h4("Summary of Results"),
        tags$ul(
          tags$li(strong("Volume accuracy: "),
                  sprintf("%s has the lowest 2023 forecast error (MAE: %s parcels; WAPE: %s). Its WAPE is %s of the Baseline's %s (same month last year, used as-is). ",
                          best, step5_fmt_int(es$MAE[es$model == best & es$period == "Overall"]),
                          step5_fmt_pct(best_w), ratio_txt, step5_fmt_pct(base_w)), fest_txt),
          tags$li(strong("Extra inputs: "), extra_txt,
                  sprintf(" In %s, past-volume inputs (previous month, 3-month average, same month last year) account for about %.0f%% of total importance.",
                          best, past_share)),
          tags$li(strong("Catching the top 5: "),
                  sprintf("All models catch %.2f–%.2f of the actual top 5 per month, about %.1f–%.1f× the random pick (%.1f). ",
                          min(hs$mean_hits), max(hs$mean_hits), lift_rng[1], lift_rng[2], rnd),
                  sprintf("However, over 12 months %s caught %d versus %d for the Baseline (most hits: %s). ",
                          best, best_hits, base_hits, top_hit),
                  "Predicting how large volume will be is far easier than ranking where it will grow the most."),
          tags$li(strong("How to use it: "),
                  sprintf("Use %s forecasts to size the workforce, and, given the limited hit rate, treat its monthly top 5 as a shortlist to check against field information (Staff Allocation).", best))
        )
      )
    })
  })
}

# ---- Standalone test (uncomment and run from the project folder) ---------------------
# (module only, without tab_data1.R's d1_css: content works, card styling is plain)
# library(shiny); library(plotly)
# source("R/step5_forecast.R", encoding = "UTF-8")
# ui <- fluidPage(step5_ui("step5"))
# server <- function(input, output, session) step5_server("step5")
# shinyApp(ui, server)
