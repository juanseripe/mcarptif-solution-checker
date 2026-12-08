library(shiny)
library(shinydashboard)
library(plotly)
source("sol_checker.R", local = TRUE)
source("graph_routes.R", local = TRUE)
source("benchmark_library.R", local = TRUE)
benchmark_library <- read_benchmark_library()

function(input, output, session) {
  instance_cache <- new_checker_cache(12L)
  solution_cache <- new_checker_cache(20L)
  source_mode <- reactive({ if (is.null(input$instanceSource)) "library" else input$instanceSource })
  output$libraryNotice <- renderUI({
    if (!is.null(benchmark_library$error)) return(p(class = "help-block", benchmark_library$error))
    p(class = "help-block", paste(length(benchmark_library$instances), "instances ·",
                                  length(benchmark_library$solutions), "saved solutions"))
  })
  output$benchmarkSetControl <- renderUI({
    sets <- unique(vapply(benchmark_library$instances, function(x) x$benchmark, character(1)))
    if (!length(sets)) return(NULL)
    selectInput("benchmarkSet", "Benchmark set", choices = c("Choose a benchmark set" = "", setNames(sets, ifelse(sets == "Toy", "Illustrative example", sets))),
                selected = "", selectize = FALSE)
  })
  output$instanceChoiceControl <- renderUI({
    set <- input$benchmarkSet
    entries <- Filter(function(x) identical(x$benchmark, set), benchmark_library$instances)
    if (!length(entries)) return(NULL)
    choices <- setNames(vapply(entries, function(x) x$id, character(1)), vapply(entries, function(x) if (x$benchmark == "Toy") "Illustrative example" else x$name, character(1)))
    selectInput("instanceChoice", "Instance", choices = choices, selected = unname(choices[1]), selectize = FALSE)
  })
  active_instance_file <- reactive({
    if (source_mode() == "upload") {
      f <- input$inputInstance
      if (is.null(f)) return(NULL)
      return(list(path = f$datapath, name = f$name, kind = "upload", benchmark = "Custom upload"))
    }
    id <- input$instanceChoice
    if (is.null(id) || !id %in% names(benchmark_library$instances)) return(NULL)
    entry <- benchmark_library$instances[[id]]
    # Reject a previous instance selection while the benchmark selector updates.
    if (!identical(entry$benchmark, input$benchmarkSet)) return(NULL)
    list(path = benchmark_file(benchmark_library, entry), name = basename(entry$file),
         kind = "library", id = entry$id, benchmark = entry$benchmark)
  })
  saved_solution <- reactive({
    f <- active_instance_file()
    if (is.null(f) || f$kind != "library") return(NULL)
    benchmark_library$solutions[[f$id]]
  })
  output$solutionSourceControl <- renderUI({
    f <- active_instance_file(); if (is.null(f)) return(NULL)
    choices <- c("Upload a solution" = "upload", "Instance only" = "none")
    default <- if (f$kind == "upload") "upload" else "none"
    if (!is.null(saved_solution())) { choices <- c("Saved solution" = "saved", choices); default <- "saved" }
    radioButtons("solutionSource", NULL, choices = choices, selected = default)
  })
  output$solutionAvailability <- renderUI({
    f <- active_instance_file(); if (is.null(f)) return(NULL)
    if (f$kind == "library" && is.null(saved_solution()))
      return(p(class = "help-block", "No saved solution for this instance. You can upload one or explore the graph."))
    if (identical(input$solutionSource, "saved")) return(p(class = "help-block", "The saved solution is checked automatically."))
    NULL
  })
  active_solution_file <- reactive({
    f <- active_instance_file(); if (is.null(f)) return(NULL)
    if (identical(input$solutionSource, "upload")) {
      s <- input$inputSolution; if (is.null(s)) return(NULL)
      return(list(path = s$datapath, name = s$name, kind = "upload", label = s$name))
    }
    if (!identical(input$solutionSource, "saved")) return(NULL)
    entry <- saved_solution(); if (is.null(entry)) return(NULL)
    list(path = benchmark_file(benchmark_library, entry), name = basename(entry$file), kind = "saved",
         label = paste("Saved ·", if (identical(f$benchmark, "Toy")) "Illustrative example" else tools::file_path_sans_ext(f$name)))
  })
  instance_state <- reactive({
    tryCatch({
      f <- active_instance_file(); if (is.null(f)) return(NULL)
      instance_cache$get(checker_file_key(f), function() list(instance = read_instance(f$path)))
    }, error = function(e) list(error = conditionMessage(e)))
  })
  current_instance <- reactive({
    state <- instance_state()
    if (is.null(state) || !is.null(state$error)) return(NULL)
    state$instance
  })
  validation_key <- reactive({
    list(instance = checker_file_key(active_instance_file()), solution = checker_file_key(active_solution_file()),
         instance_source = source_mode(), solution_source = input$solutionSource)
  })
  checked_record <- reactiveVal(NULL)
  checked <- reactive({
    record <- checked_record()
    if (is.null(record) || !identical(record$key, validation_key())) return(NULL)
    result <- record$result
    # Solver identifiers are internal. Use consistent sequential display names.
    if (identical(result$status, "Feasible")) {
      names(result$Routes) <- as.character(seq_along(result$Routes))
      if (nrow(result$summary)) result$summary$Route <- as.character(seq_len(nrow(result$summary)))
    }
    result
  })
  check_selected <- function() {
    inst <- current_instance(); sol <- active_solution_file(); key <- validation_key()
    if (is.null(inst) || is.null(sol)) return(invisible(NULL))
    withProgress(message = "Checking solution", value = 0.2, {
      compute <- function() evaluate_solution(sol$path, instance = inst)
      # Cache saved-file checks, but leave unsuccessful search-limit results retryable.
      if (sol$kind == "saved") {
        result <- solution_cache$get(paste(key$instance, key$solution, sep = "||"), compute,
          cache_if = function(value) !identical(value$status, "Not verified"))
      } else result <- compute()
      checked_record(list(key = key, result = result))
    })
  }
  observeEvent(validation_key(), {
    checked_record(NULL)
    sol <- active_solution_file()
    if (!is.null(sol) && sol$kind == "saved") check_selected()
  }, ignoreNULL = FALSE, priority = 100)
  output$checkControl <- renderUI({
    sol <- active_solution_file()
    if (is.null(current_instance()) || is.null(sol) || sol$kind != "upload") return(NULL)
    actionButton("check", "Check solution", icon = icon("check"), class = "btn-primary")
  })
  observeEvent(input$check, { check_selected() })
  output$fileDownloads <- renderUI({
    f <- active_instance_file()
    if (is.null(f) || identical(f$benchmark, "Toy")) {
      return(div(class="file-downloads",
        h4("Upload file formats"),
        p("Download these examples to see how to format your own instance and solution for upload.", class="help-block"),
        downloadButton("downloadExample", "Download example instance"),
        downloadButton("downloadExampleSolution", "Download example solution"),
        if (!is.null(f) && identical(input$solutionSource, "upload") && !is.null(active_solution_file()))
          downloadButton("downloadSolution", "Download uploaded solution")))
    }
    div(class = "file-downloads",
      if (identical(f$benchmark, "mval_IF_minL"))
        downloadButton("downloadInstance", "Download instance"),
      if (isTRUE(current_instance()$transformation$applied))
        downloadButton("downloadTransformed", "Download transformed instance"),
      if (!is.null(active_solution_file())) downloadButton("downloadSolution", "Download solution"))
  })
  output$downloadExample <- downloadHandler(
    filename = function() "Toy_Instance_Format.txt",
    content = function(file) {
      if (!file.copy("example_inputs/Toy_Instance_Format.txt", file, overwrite=TRUE)) stop("Could not download example.")
    })
  output$downloadExampleSolution <- downloadHandler(
    filename = function() "Toy_Solution_Format.json",
    content = function(file) {
      if (!file.copy("example_inputs/Toy_Solution_Format.json", file, overwrite=TRUE)) stop("Could not download example solution.")
    })
  output$downloadInstance <- downloadHandler(
    filename = function() { f <- active_instance_file(); req(f); basename(f$name) },
    content = function(file) { f <- active_instance_file(); req(f); if (!file.copy(f$path, file, overwrite = TRUE)) stop("Could not download instance.") })
  output$downloadTransformed <- downloadHandler(
    filename = function() paste0(tools::file_path_sans_ext(active_instance_file()$name), "_transformed.txt"),
    content = function(file) { inst <- current_instance(); req(inst); write_checker_instance(inst, file) })
  output$downloadSolution <- downloadHandler(
    filename = function() { f <- active_solution_file(); req(f); basename(f$name) },
    content = function(file) { f <- active_solution_file(); req(f); if (!file.copy(f$path, file, overwrite = TRUE)) stop("Could not download solution.") })
  output$routeControl <- renderUI({
    result <- checked()
    if (is.null(result) || result$status != "Feasible" || !length(result$Routes)) return(NULL)
    selectInput("highlightRoute", "Highlight a route",
      choices = c("Instance only" = "0", setNames(as.character(seq_along(result$Routes)), paste("Route", names(result$Routes)))),
      selected = "0", selectize = FALSE)
  })
  selected_route <- reactive({
    result <- checked()
    if (is.null(result) || result$status != "Feasible") return(NULL)
    index <- suppressWarnings(as.integer(input$highlightRoute))
    if (length(index) != 1L || is.na(index) || index < 1L || index > length(result$Routes)) return(NULL)
    list(name = names(result$Routes)[index], steps = result$Routes[[index]], summary = result$summary[index, , drop = FALSE])
  })
  output$routeFocus <- renderUI({
    route <- selected_route(); if (is.null(route)) return(NULL)
    stats <- route$summary
    tagList(
      p(strong(paste("Route", route$name)), " · Duration ", stats$Duration, "/", stats$Duration_limit,
        " · Maximum load ", stats$Maximum_load, "/", stats$Capacity),
      div(class = "route-text", tags$pre(
        generate_route_text(setNames(list(route$steps), route$name), current_instance()$IFs))),
      p(class = "text-muted", "Green solid = service; orange dashed = deadheading. Arrows show travel direction. Hover for traversal order and counts."))
  })
  output$welcome <- renderUI({
    if (!is.null(active_instance_file())) return(NULL)
    box(width = 12, title = "Choose an instance", status = "primary", solidHeader = TRUE,
      p("Choose a benchmark set and instance to explore its graph. Its saved solution is checked automatically when available."),
      p("You can also upload a new solution for a benchmark instance, or upload a custom instance and its solution."),
      p("The gdb_IF and bccm_IF instances are available from ",
        tags$a(href="https://data.mendeley.com/datasets/9x4vd92rcj/3", target="_blank", rel="noopener", "Willemse and Joubert"),
        ". This repository includes their saved solutions; upload the corresponding instance to check one. Bundled instances have no fleet-size bound."),
      p(strong("mval_IF_minL"), " contains modified instances generated for the Upcoming Riveros et al. paper (not yet published). These instances are available to download here; the original public benchmarks are available from the source above."),
      p(strong("Illustrative example"), " is a made-up instance created solely to explain the problem and demonstrate the checker."),
      tags$details(tags$summary("How the instance transformation works"),
        p("The depot and each intermediate facility (IF) are placed on separate nodes, connected to their original locations by zero-cost links. This distinguishes passing through a location from visiting a facility to unload."),
        p("Already transformed instances are left unchanged. Otherwise, the checker adds new depot and IF nodes. Your solution must use these new node numbers for depot and IF visits; all road-node numbers stay the same.")))

  })
  output$instanceError <- renderUI({
    state <- instance_state()
    if (is.null(state$error)) return(NULL)
    div(class = "alert alert-danger", role = "alert", strong("Invalid instance. "), state$error)
  })
  output$graphBox <- renderUI({
    req(current_instance())
    box(width = 8, title = "Instance graph", status = "primary", solidHeader = TRUE,
        uiOutput("routeControl"), uiOutput("routeFocus"),
        plotlyOutput("graphInstance", height = "520px"),
        p(class = "text-muted", textOutput("graphHelp", inline = TRUE)))
  })
  output$graphHelp <- renderText({
    if (is.null(selected_route())) "Arrows indicate directed arcs. Hover over links for costs and demand; drag to zoom."
    else "Other links are dimmed. Hover over a highlighted link for traversal numbers and repetition counts; drag to zoom."
  })
  output$infoBox <- renderUI({
    inst <- current_instance(); req(inst)
    box(width = 4, title = "Instance details", status = "primary", solidHeader = TRUE,
      if (identical(active_instance_file()$benchmark, "Toy") || identical(inst$name, "Toy_Instance_Format"))
        p(class="text-info", "This illustrative instance is made up for demonstration; it is not a published benchmark."),
      if (isTRUE(inst$ambiguous_links)) p(class="text-warning",
        "Parallel roads are preserved in the graph. Solutions using only (from, to) pairs cannot distinguish them and will return Not verified."),
      if (isTRUE(inst$transformation$applied)) {
        map <- inst$transformation$mapping; map <- map[map$Added, , drop=FALSE]
        p(class="text-info", strong("Transformed internally. "),
          paste(paste0(map$Role, ": ",map$Original," → ",map$Facility),collapse="; "),
          ". Use the transformed node labels for solutions. The transformed instance is available to download.")
      } else p(class="text-muted", "Depot and IFs are already detached; graph unchanged."),
      tags$dl(
        tags$dt("File"), tags$dd(active_instance_file()$name),
        tags$dt("Benchmark set"), tags$dd(if (identical(active_instance_file()$benchmark, "Toy")) "Illustrative example" else active_instance_file()$benchmark),
        tags$dt("Nodes / links"), tags$dd(paste(igraph::vcount(inst$G), "/", nrow(inst$links))),
        tags$dt("Required edges / arcs"), tags$dd(paste(sum(inst$links$required & inst$links$type == "edge"), "/", sum(inst$links$required & inst$links$type == "arc"))),
        tags$dt("Fleet limit"), tags$dd(fleet_label(inst$vehicles)), tags$dt("Vehicle capacity Q"), tags$dd(inst$Q),
        tags$dt("Route duration limit L"), tags$dd(inst$L),
        tags$dt("Depot"), tags$dd(inst$depot), tags$dt("Intermediate facilities"), tags$dd(paste(inst$IFs, collapse = ", "))),
      tags$details(tags$summary("Inspect all links"), DT::dataTableOutput("edgeTable")))
  })
  output$edgeTable <- DT::renderDataTable({
    inst <- current_instance(); req(inst)
    df <- inst$links[, c("id", "from", "to", "type", "required", "cost", "serv_cost", "demand")]
    names(df) <- c("Link ID", "From", "To", "Type", "Required", "Travel cost", "Service cost", "Demand")
    DT::datatable(df, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  coordinates <- reactive({
    inst <- current_instance(); req(inst)
    coords <- if (igraph::vcount(inst$G) > 500)
      igraph::layout_with_fr(inst$G, coords=igraph::layout_in_circle(inst$G), niter=200, weights=NA)
    else igraph::layout_with_kk(inst$G, coords = igraph::layout_in_circle(inst$G))
    rownames(coords) <- igraph::V(inst$G)$name
    coords
  })
  output$graphInstance <- renderPlotly({
    inst <- current_instance(); req(inst); coords <- coordinates(); links <- inst$links
    route <- selected_route(); focused <- !is.null(route)
    pair_groups <- split(seq_len(nrow(links)), paste(pmin(links$from,links$to),pmax(links$from,links$to),sep=":"))
    fig <- plot_ly(); arrows <- list()
    extent <- max(diff(range(coords[, 1])), diff(range(coords[, 2])), 1)
    for (required in c(TRUE, FALSE)) {
      for (kind in c("edge", "arc")) {
        subset <- links[links$required == required & links$type == kind, , drop = FALSE]
        if (!nrow(subset)) next
        xs <- ys <- numeric(); hover <- character(); color <- if (focused) "#dce1e5" else if (required) "#2765a3" else "#a4afb9"
        for (i in seq_len(nrow(subset))) {
          e <- subset[i, ]; a <- coords[as.character(e$from), ]; b <- coords[as.character(e$to), ]
          mid <- (a + b) / 2
          group <- pair_groups[[paste(min(e$from,e$to),max(e$from,e$to),sep=":")]]
          lane <- match(e$id,links$id[group]) - (length(group)+1)/2
          if (length(group)>1 && e$from != e$to) {
            delta <- if(e$from<e$to) b-a else a-b; norm <- sqrt(sum(delta^2))
            if(norm>0) mid <- mid+c(-delta[2],delta[1])/norm*extent*.035*lane
          }
          curve_x <- c(a[1],mid[1],b[1]); curve_y <- c(a[2],mid[2],b[2])
          if (e$from == e$to) {
            radius <- extent*.015*(1+match(e$id,links$id[group])*.3)
            theta <- seq(-pi/2,3*pi/2,length.out=25)
            curve_x <- a[1]+radius*cos(theta); curve_y <- a[2]+radius+radius*sin(theta)
            mid <- c(curve_x[8],curve_y[8]); b <- c(curve_x[10],curve_y[10])
          }
          text <- paste0(if (required) "Required " else "Nonrequired ", kind, " (", e$from, ", ", e$to,
            ")<br>Link ID: ",e$id,"<br>Travel: ", e$cost, if (required) paste0("<br>Service: ", e$serv_cost, "<br>Demand: ", e$demand) else "")
          xs <- c(xs, curve_x, NA); ys <- c(ys, curve_y, NA); hover <- c(hover, rep(text, length(curve_x)), NA)
          if (kind == "arc" && !focused) arrows[[length(arrows) + 1L]] <- list(x = (mid[1] + b[1]) / 2, y = (mid[2] + b[2]) / 2,
            ax = mid[1], ay = mid[2], xref = "x", yref = "y", axref = "x", ayref = "y", text = "",
            showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 1.5, arrowcolor = color)
        }
        fig <- add_trace(fig, x = xs, y = ys, type = "scatter", mode = "lines", text = hover,
          hoverinfo = "text", name = paste(if (required) "Required" else "Nonrequired", paste0(kind, "s")),
          showlegend = !focused,
          line = list(color = color, width = if (focused) 1 else if (required) 2.5 else 1.3, dash = if (kind == "arc") "dot" else "solid"))
      }
    }
    if (focused) {
      highlights <- route_highlights(route$steps, coords)
      for (type in c("S", "D")) {
        parts <- Filter(function(p) p$type == type, highlights)
        if (!length(parts)) next
        xs <- unlist(lapply(parts, function(p) c(p$x, NA)), use.names = FALSE)
        ys <- unlist(lapply(parts, function(p) c(p$y, NA)), use.names = FALSE)
        hover <- unlist(lapply(parts, function(p) c(rep(p$text, length(p$x)), NA)), use.names = FALSE)
        style <- parts[[1]]
        fig <- add_trace(fig, x = xs, y = ys, type = "scatter", mode = "lines", text = hover,
          hoverinfo = "text", name = style$name, showlegend = TRUE,
          line = list(color = style$color, width = 4, dash = style$dash))
      }
      arrows <- lapply(highlights, function(p) p$arrow)
    }
    for (kind in c("Network node", "Depot", "IF")) {
      nodes <- as.numeric(igraph::V(inst$G)$name)
      category <- ifelse(nodes == inst$depot, "Depot", ifelse(nodes %in% inst$IFs, "IF", "Network node"))
      selected <- nodes[category == kind]
      if (!length(selected)) next
      pos <- coords[as.character(selected), , drop = FALSE]
      color <- switch(kind, Depot = "#c64545", IF = "#d89715", "#5b7081")
      fig <- add_trace(fig, x = pos[, 1], y = pos[, 2], type = "scatter", mode = "markers+text",
        text = as.character(selected), textposition = "top center", name = kind,
        hovertext = paste(kind, selected), hoverinfo = "text",
        marker = list(size = if (kind == "Network node") 9 else 15, color = color,
          symbol = switch(kind, Depot = "square", IF = "diamond", "circle")))
    }
    fig <- layout(fig, annotations = arrows, showlegend = TRUE, hovermode = "closest",
      margin = list(l = 15, r = 15, t = 15, b = 80), legend = list(orientation = "h", y = -.08, itemclick = FALSE, itemdoubleclick = FALSE),
      xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE,
                   range = range(coords[, 1]) + c(-.12, .12) * extent),
      yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE, scaleanchor = "x",
                   range = range(coords[, 2]) + c(-.12, .12) * extent))
    config(fig, displaylogo = FALSE)
  })
  output$verdict <- renderUI({
    result <- checked(); if (is.null(result)) return(NULL)
    feasible <- identical(result$status, "Feasible")
    color <- switch(result$status, Feasible = "green", Infeasible = "red", "Invalid input" = "yellow", "aqua")
    width <- if (feasible) 4 else 6
    tagList(
      fluidRow(
        valueBox(result$status, "Validation", icon("check-circle"), color = color, width = width),
        valueBox(if (feasible) format(result$finalCost, big.mark = ",", scientific = FALSE) else "Unavailable",
          "Solution Cost", icon("calculator"), color = if (feasible) "green" else "blue", width = width),
        if (feasible) valueBox(if (is.finite(result$vehicles)) paste(length(result$Routes), "/", result$vehicles) else length(result$Routes),
          if (is.finite(result$vehicles)) "Routes used / fleet limit" else "Routes used (unbounded fleet)",
          icon("truck"), color = "blue", width = 4)),
      div(role = "status", p(result$message),
          p(class = "text-muted", tags$small(paste("Solution:", active_solution_file()$label)))))
  })
  output$solutionBox <- renderUI({
    result <- checked(); if (is.null(result) || result$status != "Feasible") return(NULL)
    tagList(
      fluidRow(box(width = 12, title = "Route checks", status = "success", solidHeader = TRUE,
        DT::dataTableOutput("routeTable"), lapply(result$notes, function(note) p(class = "text-muted", note)))),
      fluidRow(box(width = 12, title = "Reconstructed routes", status = "primary", collapsible = TRUE,
        p(tags$code("-"), " deadhead · ", tags$code("="), " service · ", tags$code("|13|"), " visit to IF 13"),
        tags$div(class = "route-text", verbatimTextOutput("routesSummary")))))
  })
  output$routeTable <- DT::renderDataTable({
    r <- checked(); req(r$status == "Feasible")
    table <- r$summary[, setdiff(names(r$summary), c("Duration_limit", "Capacity")), drop = FALSE]
    table$Route <- paste("Route", table$Route)
    names(table) <- gsub("_", " ", names(table))
    DT::datatable(table, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  output$routesSummary <- renderText({r <- checked(); req(r$status == "Feasible"); generate_route_text(r$Routes, current_instance()$IFs)})
}
