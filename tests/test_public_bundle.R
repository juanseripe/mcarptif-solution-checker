# Run from the repository root.
source('sol_checker.R')
source('benchmark_library.R')
lib <- read_benchmark_library()
stopifnot(is.null(lib$error),length(lib$instances)==35L,length(lib$solutions)==35L)
index <- jsonlite::read_json('library/index.json')
stopifnot(length(index$solutions)==92L)
for (entry in index$solutions) stopifnot(file.exists(file.path('library',entry$file)))
for (id in names(lib$instances)) {
  inst <- read_instance(benchmark_file(lib,lib$instances[[id]]))
  result <- evaluate_solution(benchmark_file(lib,lib$solutions[[id]]),instance=inst)
  stopifnot(is.infinite(inst$vehicles),result$status=='Feasible')
}
example <- evaluate_solution('example_inputs/Toy_Solution_Format.json',instancePath='example_inputs/Toy_Instance_Format.txt')
stopifnot(example$status=='Feasible',example$finalCost==537,length(example$Routes)==2)
server <- suppressPackageStartupMessages(source('server.R'))$value
shiny::testServer(server, {
  stopifnot(grepl('downloadExample',output$fileDownloads$html,fixed=TRUE))
  session$setInputs(instanceSource='library',benchmarkSet='Toy',instanceChoice='Toy/Toy_Instance_1',solutionSource='saved')
  stopifnot(checked()$status=='Feasible',checked()$finalCost==537)
  session$setInputs(highlightRoute='1')
  stopifnot(grepl('Route 1',output$routeFocus$html,fixed=TRUE))
})
cat('35 bundled instance/solution pairs, 92 solution files, examples, and Shiny selection passed.\n')
