library(shiny)
library(shinydashboard)

dashboardPage(
  skin = "blue",
  dashboardHeader(title = "MCARPTIF Checker", titleWidth = 280),
  dashboardSidebar(width = 280,
    div(style = "padding: 16px 14px;",
      h4("Choose an instance"),
      radioButtons("instanceSource", NULL,
        choices = c("Benchmark library" = "library", "Upload a custom instance" = "upload"), selected = "library"),
      conditionalPanel("input.instanceSource == 'library'",
        uiOutput("libraryNotice"), uiOutput("benchmarkSetControl"), uiOutput("instanceChoiceControl")),
      conditionalPanel("input.instanceSource == 'upload'",
        fileInput("inputInstance", "Instance file", accept = c(".txt", ".dat"))),
      p("Original public instances are transformed automatically when needed. The graph appears as soon as an instance is selected.", class = "help-block"),
      uiOutput("fileDownloads"),
      hr(), h4("Solution"),
      uiOutput("solutionSourceControl"), uiOutput("solutionAvailability"),
      conditionalPanel("input.solutionSource == 'upload'",
        fileInput("inputSolution", "Upload a solution JSON", accept = ".json")),
      uiOutput("checkControl"),
      conditionalPanel("$('html').hasClass('shiny-busy')", p("Working…", role = "status")),
      hr(), p("Every route must return empty after its final IF visit.", class = "help-block")
    )),
  dashboardBody(
    tags$head(tags$style(HTML("
      .main-header .logo { font-size: 19px; }
      .sidebar .help-block { color: #b8c7ce; line-height: 1.5; }
      .sidebar hr { border-color: #42525a; }
      .box-body { line-height: 1.5; }
      .route-text pre { white-space: pre-wrap; overflow-wrap: anywhere; word-break: normal; }
      .content { padding-top: 20px; }
      .file-downloads .btn { display: block; margin: 8px 0; text-align: left; }
      details > summary {
        display: flex; align-items: center; gap: 10px; list-style: none;
        padding: 10px 14px; margin: 10px 0; border: 1px solid #367fa9;
        border-radius: 4px; background: #edf6fc; color: #205a7d;
        font-weight: 600; cursor: pointer; user-select: none;
      }
      details > summary::-webkit-details-marker { display: none; }
      details > summary::before { content: '+'; font-size: 20px; line-height: 1; }
      details[open] > summary::before { content: '−'; }
      details > summary:hover { background: #dceefa; border-color: #205a7d; }
      details > summary:focus-visible { outline: 3px solid #367fa9; outline-offset: 3px; }

    "))),
    uiOutput("welcome"), uiOutput("instanceError"),
    fluidRow(uiOutput("graphBox"), uiOutput("infoBox")),
    uiOutput("verdict"), uiOutput("solutionBox")
  )
)
