# Big Picture — Project 3
# Shiny modules live in R/; precomputed results live in data/.
library(shiny)

APP_TITLE <- "Big Picture"

ui <- navbarPage(
  title = div(class = "bp-brand", APP_TITLE),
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
  observeEvent(input[["data1-open_data2"]], {
    updateNavbarPage(session, "main_nav", selected = "data2")
  })
  observeEvent(input[["data1-open_allocation"]], {
    updateNavbarPage(session, "main_nav", selected = "allocation")
  })
}

shinyApp(ui, server)
