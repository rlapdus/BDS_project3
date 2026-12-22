# Project 3 — Shiny dashboard
# Shiny modules live in R/; precomputed results live in data/.
library(shiny)

# Overview: a compact portfolio index with direct navigation to each analysis.
overview_ui <- function() {
  go <- function(target, content, class = "") {
    actionButton(
      inputId = paste0("overview_", target),
      label = content,
      class = paste("bp-overview-card", class)
    )
  }
  arrow <- function() span(class = "bp-overview-arrow", `aria-hidden` = "true", "→")
  metric <- function(value, label) {
    span(class = "bp-overview-metric", tags$b(value), span(label))
  }

  div(class = "bp-overview-root",
      tags$header(class = "bp-overview-intro",
        tags$h1("Parcel forecasting & image analysis"),
        tags$p("Explore image retrieval with PCA and a data-driven approach to forecasting parcel demand and planning temporary staff in Seoul.")),
      div(class = "bp-overview-projects",
        # Image retrieval is an independent project, not an input to parcel forecasts.
        tags$section(class = "bp-overview-project bp-overview-image",
          div(class = "bp-overview-project-heading",
              tags$h2("Image retrieval"),
              p("2,000 grayscale shoe images · 4 categories")),
          go("pca", tagList(
            span(class = "bp-overview-card-label", "PCA"),
            span(class = "bp-overview-card-title", "Shoe image search"),
            span(class = "bp-overview-card-description",
                 "Reduce image dimensionality, retrieve similar shoes, and evaluate search accuracy and robustness."),
            span(class = "bp-overview-pca-flow",
                 metric("4,096", "Pixels"),
                 span(class = "bp-overview-flow-arrow", `aria-hidden` = "true", "→"),
                 metric("K", "Components"),
                 span(class = "bp-overview-flow-arrow", `aria-hidden` = "true", "→"),
                 metric("5", "Matches")),
            span(class = "bp-overview-cta", "Explore PCA", arrow())
          ), "bp-overview-pca-card")),
        # Night-light features are an optional predictive experiment.
        tags$section(class = "bp-overview-project bp-overview-parcel",
          div(class = "bp-overview-project-heading",
              tags$h2("Seoul parcel demand"),
              p("25 districts · 2018–2023 · 2 directions")),
          div(class = "bp-overview-parcel-grid",
            go("data1", tagList(
              span(class = "bp-overview-card-label", "Data 1"),
              span(class = "bp-overview-card-title", "Demand forecasting"),
              span(class = "bp-overview-card-description",
                   "Compare forecast models using parcel history, calendar features, item mix and warehouse area."),
              arrow()
            ), "bp-overview-analysis-card"),
            go("data2", tagList(
              span(class = "bp-overview-card-label", "Data 2"),
              span(class = "bp-overview-card-title", "Night-light imagery"),
              span(class = "bp-overview-card-description",
                   "Test whether PCA features from satellite images improve parcel forecasts in a separate experiment."),
              arrow()
            ), "bp-overview-analysis-card")),
          go("allocation", span(class = "bp-overview-staff-layout",
            span(class = "bp-overview-staff-copy",
                 span(class = "bp-overview-card-label", "Staff Allocation"),
                 span(class = "bp-overview-card-title", "Staffing priorities"),
                 span(class = "bp-overview-card-description",
                      "Turn Data 1 forecasts into temporary staffing plans and compare them with actual parcel increases.")),
            span(class = "bp-overview-staff-metric",
                 tags$b("5 / 50"),
                 span("Maximum spots")),
            arrow()
          ), "bp-overview-staff-card"))),
      go("sources", span(class = "bp-overview-doc-layout",
        span(class = "bp-overview-doc-copy",
             span(class = "bp-overview-card-title", "Data & Methods"),
             span(class = "bp-overview-card-description",
                  "Datasets, preprocessing, model evaluation and decision rules.")),
        arrow()
      ), "bp-overview-doc-card")
  )
}

ui <- navbarPage(
  title = "",
  windowTitle = "Parcel Forecasting and Image Analysis",
  id = "main_nav",
  position = "fixed-top",
  collapsible = TRUE,
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
      tags$script(src = "navigation.js", defer = NA)
    ),
    tags$button(
      id = "bp-back-top", class = "bp-back-top", type = "button",
      "Back to top", span(class = "bp-up", "↑"), hidden = NA
    )
  ),
  selected = "overview",
  tabPanel("Overview", value = "overview", overview_ui()),
  tabPanel("PCA", value = "pca", pca_ui("pca")),
  tabPanel("Data 1", value = "data1", data1_ui("data1")),
  tabPanel("Data 2", value = "data2", data2_ui("data2")),
  tabPanel("Staff Allocation", value = "allocation", allocation_ui("allocation")),
  tabPanel("Data & Methods", value = "sources", sources_ui("sources"))
)

server <- function(input, output, session) {
  pca_server("pca")
  data1_server("data1")
  data2_server("data2")
  allocation_server("allocation")
  # Each card opens its corresponding top-level tab.
  invisible(lapply(c("pca", "data1", "data2", "allocation", "sources"), function(target) {
    input_id <- paste0("overview_", target)
    observeEvent(input[[input_id]], {
      updateNavbarPage(session, "main_nav", selected = target)
    }, ignoreInit = TRUE)
  }))
  observeEvent(input[["data1-open_data2"]], {
    updateNavbarPage(session, "main_nav", selected = "data2")
  })
  observeEvent(input[["data1-open_allocation"]], {
    updateNavbarPage(session, "main_nav", selected = "allocation")
  })
}

shinyApp(ui, server)
