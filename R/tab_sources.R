# Dataset provenance and preprocessing, organized by analysis tab.
sources_ui <- function(id) {
  ns <- shiny::NS(id)

  source_block <- function(title, source, coverage, preparation,
                           files = NULL, url = NULL, note = NULL) {
    tags$article(
      class = "bp-source-card bp-source-spread",
      tags$h3(title),
      div(class = "bp-provenance-grid",
          div(class = "bp-provenance-facts",
              div(class = "bp-source-field",
                  tags$h4("Source"), tags$p(source),
                  if (!is.null(url)) div(class = "bp-source-links",
                    lapply(seq_along(url), function(i) {
                      label <- if (!is.null(names(url)) && nzchar(names(url)[i])) names(url)[i] else "View source"
                      tags$a(href = unname(url[i]), target = "_blank",
                             rel = "noopener noreferrer", class = "bp-source-link", label)
                    }))),
              div(class = "bp-source-field",
                  tags$h4("Coverage"), tags$p(coverage)),
              if (!is.null(files)) div(class = "bp-source-field",
                   tags$h4("Files"), div(class = "bp-files", lapply(files, tags$code)))),
          div(class = "bp-provenance-prep",
              tags$h4("Preparation"),
              tags$ol(class = "bp-method-steps", lapply(preparation, tags$li)),
              if (!is.null(note)) div(class = "bp-provenance-note",
                                     tags$h4("Note"), tags$p(note))))
    )
  }
  file_block <- function(title, description, files) {
    tags$div(class = "bp-method-box bp-cache-row",
      div(tags$h3(title), tags$p(description)),
      tags$div(class = "bp-files", lapply(files, tags$code)))
  }

  tags$div(
    class = "bp-sources-root",
    tags$header(class = "bp-sources-hero",
      tags$h1("Data & Methods"),
      tags$p("Sources, preprocessing and model evaluation by analysis.")),
    div(class = "bp-methods-tabs",
      tabsetPanel(id = ns("method_section"), type = "tabs",
        tabPanel("PCA", value = "pca",
          div(class = "bp-method-content",
          source_block(
            "Shoe image catalogue",
            "Course-provided shoe image dataset.",
            "2,000 catalogue images · 4 categories · grayscale · 64 × 64 pixels",
            c("Represented each image as a 4,096-dimensional pixel vector.",
              "Centered and projected images onto principal components.",
              "Compared distance metrics and numbers of PCs for nearest-neighbour search."),
            "shoes/"
          ),
          file_block("Precomputation",
            "PCA parameters and evaluation results were saved before running the dashboard. Interactive search projects the selected image onto the stored components.",
            c("pca_model.rds", "pca_eval_cache.rds"))
        )),
        tabPanel("Data 1", value = "data1",
          div(class = "bp-method-content",
          source_block(
            "Household logistics data",
            "Seoul Metropolitan Government and CJ OliveNetworks — household parcel logistics statistics based on CJ Logistics waybill records.",
            "Seoul · 25 districts · January 2018–December 2023 · 11 item categories · inbound and outbound",
            c("Processed the large raw data using data.table, converted numeric delivery dates to dates, standardized names and produced monthly summaries.",
              "Aggregated parcel volume by month, district, item and direction; calculated district and item shares and monthly change.",
              "Inbound forecasting: read 72 monthly raw files containing daily records, excluded Seoul-origin parcels (sender province code 11), and aggregated by month, destination district and item category.",
              "Outbound forecasting: used outbound_monthly.csv directly for parcels originating in Seoul, with no additional destination filter.",
              "Created lagged volume and trailing item-share features; checked completeness, duplicate keys, missing values and non-negative volumes."),
            c("inbound_monthly.csv", "outbound_monthly.csv",
              "data/forecast/raw_inbound/DWC_KXLCLS_OD_DAY_SIDO_SEOULGU_YYYYMM.csv"),
            url = c("Inbound · Seoul Open Data" = "https://data.seoul.go.kr/dataList/OA-21865/A/1/datasetView.do",
                    "Outbound · Seoul Open Data" = "https://data.seoul.go.kr/dataList/OA-21866/S/1/datasetView.do"),
            note = "The inbound CSV used for descriptive EDA includes Seoul-origin parcels. For forecasting, the inbound panel was rebuilt inside prepare_forecast.R rather than exported as a separate CSV. The forecasts and actual monthly totals by district and direction (summed across 11 item categories) are stored in forecast_results.rds."
          ),
          source_block(
            "Warehouse and logistics facility floor area",
            "Customized statistics (blcm.go.kr; 맞춤형 통계).",
            "2021 · 25 Seoul districts · square metres (m²)",
            c("Standardized column names and used SIG_CD as the district identifier (25 unique codes).",
              "Computed warehouse_area_m2 by summing the eight recorded facility-area categories.",
              "Matched each district to its 2021 floor area, held fixed across forecast years."),
            "warehouse_area_2021.csv",
            "https://blcm.go.kr/stat/customizedStatic/CustomizedStaticSttst.do#",
            "The total includes loading and other logistics facility categories as well as storage area. It is not a direct measure of operational capacity."
          ),
          source_block(
            "Calendar features",
            "Official Korean calendar information and public-holiday regulations.",
            "Monthly calendar features: January 2018–January 2024",
            c("Built an explicit holiday-date table in R, including substitute holidays, temporary holidays and election days.",
              "Counted Monday–Friday dates (including any holidays on those weekdays) and all registered public-holiday dates.",
              "Generated the 14 days immediately preceding the first day of the Seollal and Chuseok holidays, and counted their overlap with each forecast month.",
              "Joined the monthly calendar features to the volume panel by month."),
            note = "The EDA calendar display uses the 14 days before the main festival day; the forecasting model uses the 14 days before the holiday period begins."
          ),
          file_block("Model fitting and evaluation",
            "Compared seasonal naive and Random Forest models. Candidate features included historical volume, calendar features, trailing item shares and warehouse area. Used 2022 for validation and compared model forecasts for 2023. Saved predictions, error summaries and top-five results for the dashboard.",
            c("forecast_results.rds"))
        )),
        tabPanel("Data 2", value = "data2",
          div(class = "bp-method-content",
          source_block(
            "District boundaries and night light imagery",
            "National Spatial Information Portal (국가공간정보포털) boundaries; NOAA VIIRS monthly night-time light imagery accessed through Google Earth Engine.",
            "25 Seoul districts × 6 years (2018–2023) · 150 district-year images · 25 × 25 pixels",
            c("Selected Seoul district polygons using administrative code prefix 11; transformed the boundaries to WGS84 (EPSG:4326).",
              "Averaged the available monthly VIIRS brightness imagery for each year in Google Earth Engine.",
              "Computed brightness summaries over entire district polygons and prepared 625-pixel district-year image vectors.",
              "Used PCA fitted on 2018–2020 images to compare 1, 3, 9 and 14 principal components."),
            c("night_light_meta.csv", "night_light_X.csv", "night_light_features.csv"),
            note = "Night light is treated as a proxy for urban activity rather than a direct measurement of logistics infrastructure. The parcel-volume target comes from Data 1."
          ),
          file_block("Precomputation and prediction test",
            "Stored image features, clustering results and PCA scores in advance. Compared M1 with random forests augmented by the previous year’s night-light PC scores, using 2022 for validation and 2023 for test.",
            c("night_light_precomputed.rds", "night_light_pca.rds",
              "night_light_rf_validation.rds"))
        )),
        tabPanel("Staff Allocation", value = "allocation",
          div(class = "bp-method-content",
            source_block(
              "Inputs and decision rules",
              "Precomputed Data 1 forecasts and monthly parcel data.",
              "25 districts × 2 jobs · monthly historical plans for 2023 · archived forecast for January 2024",
              c("Calculated expected increase as forecast minus the actual mean of the preceding three months.",
                "Selected up to five pairs with positive expected increases, ranked from largest to smallest.",
                "Allocated shares of temporary staff proportional to expected increases across the selected pairs.",
                "Compared each expected percentage increase with the preceding 12 months of task-specific WAPE. Deploy immediately above that threshold; otherwise hold in reserve.",
                "Displayed the previous 12 months’ item mix to inform operational planning; it is not an item-level forecast."),
              c("forecast_results.rds", "inbound_monthly.csv", "outbound_monthly.csv")),
            file_block("Evaluation and model choice",
              "Compared the positive actual increase covered by selected pairs with the true top five, seasonal naive and expected random-five selection. The 2022 validation and 2023 test forecasts are compared using the same positive-increase rule. The original default, M1, was chosen by 2023 top-five hits with WAPE as a tie-breaker. It also leads the retrospective 2022 validation coverage comparison. M2-1 has the highest 2023 test coverage, but the default remains M1. Choosing a different model after examining test results would weaken the independence of the evaluation.",
              "forecast_results.rds"),
            div(class = "bp-method-box bp-verification-note",
                h3("Independent verification"),
                p("The supplied forecast_results.rds was independently checked against its saved individual predictions and monthly actual totals."),
                tags$ul(
                  tags$li("Recalculated MAE and WAPE for all 6,000 saved predictions (2022–2023; five models × 12 months × 50 district–job pairs × two years)."),
                  tags$li("Verified unique prediction keys and compared the 2023 monthly top-five rankings and hit counts with the cached results."),
                  tags$li("Matched actual volumes and preceding three-month averages against monthly_totals."),
                  tags$li("Recomputed surge coverage using only positive actual increases and the actual top-five denominator.")),
                p(class = "d1-note", "The comparisons agreed; no duplicate prediction keys or trailing-average errors were found. This check validates the saved predictions and evaluation arithmetic. It does not retrain models or certify the entire preprocessing and training pipeline.")),
            div(class = "bp-method-box",
                h3("Scope"),
                p("Staffing costs and staff capacity are not available, so the app recommends shares of a temporary workforce rather than the number of workers. A fixed-workforce simulation using both projected increases and decreases is a proposed extension, not part of the current model. January 2024 actuals are not in the dataset. Night-light scores are evaluated in Data 2, not used in the allocation models."))))
      )
    )
  )
}
