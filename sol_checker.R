# Independent MCARPTIF validation. All resources come from the instance.
source("instance_transform.R", local = TRUE)
CHECK_TOL <- 1e-6
checker_error <- function(message, status = "Invalid input") {
  stop(structure(list(message = message, call = NULL, status = status),
                 class = c("checker_error", "error", "condition")))
}
infeasible <- function(message) checker_error(message, "Infeasible")
number <- function(x, label, integer = FALSE, minimum = 0) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      x < minimum - CHECK_TOL || (integer && abs(x - round(x)) > CHECK_TOL))
    checker_error(paste0(label, " must be a finite ", if (integer) "integer " else "number ", "at least ", minimum, "."))
  if (integer) round(x) else x
}
empty_steps <- function() data.frame(From = numeric(), To = numeric(), Type = character())
pair_key <- function(from, to) paste(from, to, sep = ":")

read_instance <- function(instancePath) {
  lines <- tryCatch(readLines(instancePath, warn = FALSE),
                    error = function(e) checker_error("The instance file could not be read."))
  headers <- list(); rows <- list(); section <- NULL
  sections <- c(LIST_REQ_EDGES = "edge", LIST_NOREQ_EDGES = "edge", LIST_REQ_ARCS = "arc", LIST_NOREQ_ARCS = "arc")
  for (i in seq_along(lines)) {
    line <- trimws(sub("^\ufeff", "", lines[i]))
    if (!nzchar(line) || startsWith(line, "#")) next
    if (grepl("^[A-Z_]+\\s*:", line)) {
      key <- sub("\\s*:.*$", "", line); value <- trimws(sub("^[^:]+:", "", line))
      if (key %in% names(sections)) { section <- key; next }
      if (!is.null(headers[[key]])) checker_error(paste("Duplicate instance field:", key))
      headers[[key]] <- value; next
    }
    if (is.null(section)) checker_error(paste("Unexpected instance text on line", i))
    match <- regmatches(line, regexec("^\\(([0-9]+)\\s*,\\s*([0-9]+)\\)\\s+(.+)$", line))[[1]]
    if (!length(match)) checker_error(paste("Invalid link on instance line", i))
    tokens <- strsplit(match[4], "\\s+")[[1]]
    tokens[tokens == "trave_cost"] <- "trav_cost"
    required <- section %in% c("LIST_REQ_EDGES", "LIST_REQ_ARCS")
    if (!required) tokens[tokens == "cost"] <- "trav_cost"
    expected <- if (required) c("serv_cost", "trav_cost", "demand") else "trav_cost"
    if (length(tokens) != 2L * length(expected) || !identical(tokens[seq(1, length(tokens), 2)], expected))
      checker_error(paste("Invalid link attributes on instance line", i))
    values <- suppressWarnings(as.numeric(tokens[seq(2, length(tokens), 2)]))
    for (j in seq_along(values)) number(values[j], paste("Line", i, expected[j]))
    names(values) <- expected
    cost <- unname(values["trav_cost"]); scost <- if (required) unname(values["serv_cost"]) else 0
    demand <- if (required) unname(values["demand"]) else 0
    if (required && (demand <= 0 || scost + CHECK_TOL < cost))
      checker_error(paste("Required links need positive demand and service cost >= travel cost (line", i, ")."))
    rows[[length(rows) + 1L]] <- data.frame(from = as.numeric(match[2]), to = as.numeric(match[3]),
      cost = cost, serv_cost = scost, demand = demand, required = required, type = unname(sections[section]), section = section)
  }
  needed <- c("NODES", "CAPACITY", "MAX_TRIP", "DEPOT", "DUMPING_SITES")
  missing <- setdiff(needed, names(headers))
  if (length(missing)) checker_error(paste("Missing instance fields:", paste(missing, collapse = ", ")))
  scalar <- function(key, integer = FALSE, minimum = 0) number(suppressWarnings(as.numeric(headers[[key]])), key, integer, minimum)
  n <- scalar("NODES", TRUE, 1); depot <- scalar("DEPOT", TRUE)
  Q <- scalar("CAPACITY"); L <- scalar("MAX_TRIP")
  # Missing or explicit UNBOUNDED means no fleet cap. Zero remains a real cap.
  fleet_text <- headers$VEHICLES
  vehicles <- if (is.null(fleet_text) || toupper(fleet_text) == "UNBOUNDED") Inf else scalar("VEHICLES", TRUE)
  if (Q <= 0 || L <= 0) checker_error("CAPACITY and MAX_TRIP must be positive.")
  IFs <- suppressWarnings(as.numeric(strsplit(headers$DUMPING_SITES, "\\s*,\\s*")[[1]]))
  for (v in IFs) number(v, "DUMPING_SITES node", TRUE)
  if (!length(IFs) || anyDuplicated(IFs)) checker_error("DUMPING_SITES must contain distinct valid nodes.")
  if (!length(rows)) checker_error("The instance contains no links.")
  links <- do.call(rbind, rows)
  labels <- unique(c(links$from,links$to,depot,IFs))
  # Accept public 1-based numbering and existing 0-based instances without relabelling roads.
  if (all(labels >= 0 & labels < n)) nodes <- seq_len(n)-1L
  else if (all(labels >= 1 & labels <= n)) nodes <- seq_len(n)
  else checker_error("Node labels must fit 0,...,NODES-1 or 1,...,NODES.")
  for (s in names(sections)) {
    key <- sub("LIST_", "", s)
    if (!is.null(headers[[key]]) && scalar(key, TRUE) != sum(links$section == s)) checker_error(paste("The declared", key, "count does not match the link list."))
  }
  transformed <- detach_facilities(links,nodes,depot,IFs)
  links <- transformed$links; nodes <- transformed$nodes
  depot <- transformed$depot; IFs <- transformed$IFs
  links$id <- seq_len(nrow(links))
  reverse <- links[links$type == "edge" & links$from != links$to, , drop = FALSE]
  tmp <- reverse$from; reverse$from <- reverse$to; reverse$to <- tmp; reverse$type <- rep("edge_rev", nrow(reverse))
  arcs <- rbind(links, reverse); arcs$key <- pair_key(arcs$from, arcs$to)
  ambiguous_links <- anyDuplicated(arcs$key) > 0L
  G <- igraph::graph_from_data_frame(arcs, directed = TRUE, vertices = data.frame(name = as.character(nodes)))
  list(G = G, links = links, arcs = arcs, depot = depot, IFs = IFs, Q = Q, L = L, vehicles = vehicles,
       fleet_bounded = is.finite(vehicles), transformation = transformed$transformation, ambiguous_links = ambiguous_links,
       dumping_cost = if (is.null(headers$DUMPING_COST)) 0 else scalar("DUMPING_COST"),
       name = if (is.null(headers$NAME)) basename(instancePath) else headers$NAME)
}

read_solution <- function(solPath) {
  raw <- tryCatch(jsonlite::fromJSON(solPath, simplifyVector = FALSE),
                  error = function(e) checker_error(paste("Cannot parse solution JSON:", conditionMessage(e))))
  if (!is.list(raw) || is.null(names(raw)) || anyDuplicated(names(raw))) checker_error("The solution must be a JSON object with unique field names.")
  if (all(c("x", "y") %in% names(raw)) && "routes" %in% names(raw)) checker_error("Ambiguous solution: provide x/y or routes, not both.")
  if (all(c("x", "y") %in% names(raw))) {
    parse_vars <- function(vars, type) {
      out <- data.frame(Route = character(), Path = numeric(), From = numeric(), To = numeric(), Type = character(), value = numeric())
      if (!is.list(vars) || (length(vars) && (is.null(names(vars)) || anyDuplicated(names(vars))))) checker_error(paste(type, "variables must be an object with unique tuple keys."))
      for (key in names(vars)) {
        m <- regmatches(key, regexec("^\\(\\s*([0-9]+)\\s*,\\s*([0-9]+)\\s*,\\s*\\(\\s*([0-9]+)\\s*,\\s*([0-9]+)\\s*\\)\\s*\\)$", key))[[1]]
        if (!length(m)) checker_error(paste("Invalid variable key:", key))
        val <- number(vars[[key]], paste("Value of", key), TRUE)
        if (type == "S" && val > 1) checker_error(paste("Service variables must be binary:", key))
        if (val == 0) next
        out[nrow(out) + 1L, ] <- list(m[2], as.numeric(m[3]), as.numeric(m[4]), as.numeric(m[5]), type, val)
      }
      out
    }
    return(list(format = "x/y", steps = rbind(parse_vars(raw$x, "S"), parse_vars(raw$y, "D")), reportedCost = raw$objective))
  }
  if ("routes" %in% names(raw)) {
    if (!is.list(raw$routes) || !is.null(names(raw$routes))) checker_error("routes must be a JSON array.")
    return(list(format = "BnP", routes = raw$routes, reportedCost = raw$objective, instanceName = raw$instance))
  }
  checker_error("Unsupported solution format. Expected x/y variables or a BnP routes array.")
}

decorate_steps <- function(steps, instance, allow_if_services = FALSE) {
  idx <- match(pair_key(steps$From, steps$To), instance$arcs$key)
  if (anyNA(idx)) {
    i <- which(is.na(idx))[1]; infeasible(paste0("Traversal (", steps$From[i], ", ", steps$To[i], ") does not exist in this direction."))
  }
  arcs <- instance$arcs[idx, , drop = FALSE]
  pseudo <- steps$Type == "S" & !arcs$required & steps$To %in% instance$IFs
  if (allow_if_services) steps$Type[pseudo] <- "D"
  if (any(steps$Type == "S" & !arcs$required)) infeasible("A nonrequired link is marked as a service.")
  steps$Link <- arcs$id
  steps$Cost <- ifelse(steps$Type == "S", arcs$serv_cost, arcs$cost) + ifelse(steps$To %in% instance$IFs, instance$dumping_cost, 0)
  steps$Demand <- ifelse(steps$Type == "S", arcs$demand, 0)
  steps
}

# Hierholzer uses every traversal, including repeated deadheads.
euler_order <- function(steps, start, finish, label) {
  n <- nrow(steps)
  if (!n) infeasible(paste(label, "is empty."))
  nodes <- unique(c(steps$From, steps$To, start, finish))
  balance <- tabulate(match(steps$From, nodes), length(nodes)) - tabulate(match(steps$To, nodes), length(nodes))
  if (any(balance != as.integer(nodes == start) - as.integer(nodes == finish))) infeasible(paste(label, "has unbalanced traversals or incorrect endpoints."))
  outgoing <- split(seq_len(n), as.character(steps$From)); position <- setNames(rep(1L, length(outgoing)), names(outgoing))
  vertex_stack <- start; edge_stack <- integer(); reversed <- integer()
  while (length(vertex_stack)) {
    node <- as.character(tail(vertex_stack, 1)); edges <- outgoing[[node]]; pos <- position[node]
    if (!is.null(edges) && pos <= length(edges)) {
      edge <- edges[pos]; position[node] <- pos + 1L
      vertex_stack <- c(vertex_stack, steps$To[edge]); edge_stack <- c(edge_stack, edge)
    } else {
      vertex_stack <- head(vertex_stack, -1L)
      if (length(edge_stack)) { reversed <- c(reversed, tail(edge_stack, 1)); edge_stack <- head(edge_stack, -1L) }
    }
  }
  if (length(reversed) != n) infeasible(paste(label, "contains disconnected traversals."))
  rev(reversed)
}

reconstruct_xy <- function(steps, instance) {
  routes <- list()
  if (sum(steps$value) > 50000) checker_error("Too many traversals to reconstruct interactively.", "Not verified")
  for (route in unique(steps$Route)) {
    df <- steps[steps$Route == route, , drop = FALSE]; df <- df[rep(seq_len(nrow(df)), df$value), , drop = FALSE]
    df <- decorate_steps(df, instance); paths <- sort(unique(df$Path))
    current <- instance$depot; result <- list()
    if (length(paths) < 2) infeasible(paste("Route", route, "needs an IF visit and a final empty return segment."))
    for (p in seq_along(paths)) {
      segment <- df[df$Path == paths[p], , drop = FALSE]; label <- paste("Route", route, "segment", paths[p])
      if (p == length(paths)) finish <- instance$depot else {
        targets <- unique(segment$To[segment$To %in% instance$IFs])
        if (length(targets) != 1L) infeasible(paste(label, "must terminate at exactly one IF."))
        finish <- targets[1]
      }
      for (v in c(instance$depot, instance$IFs)) {
        if (sum(segment$From == v) != as.integer(v == current) || sum(segment$To == v) != as.integer(v == finish))
          infeasible(paste(label, "has an invalid depot/IF boundary or an internal facility visit."))
      }
      ord <- euler_order(segment, current, finish, label)
      result[[p]] <- segment[ord, , drop = FALSE]; current <- finish
    }
    routes[[route]] <- do.call(rbind, result)
  }
  routes
}

parse_pairs <- function(pairs, type, label) {
  if (!is.list(pairs) || !is.null(names(pairs))) checker_error(paste(label, "must be an array of [from, to] pairs."))
  result <- empty_steps()
  for (i in seq_along(pairs)) {
    pair <- pairs[[i]]
    if (!is.list(pair) || length(pair) != 2L || !is.null(names(pair))) checker_error(paste(label, "has an invalid pair."))
    result[i, ] <- list(number(pair[[1]], label, TRUE), number(pair[[2]], label, TRUE), type)
  }
  result
}

# BnP exports services/IF entries in reverse route order, but deadheading
# order mixes prefix, main phase and tail. Find a witness preserving the service
# order and the entire directed deadhead multiset; never certify a search timeout.
reconstruct_bnp_route <- function(events, dead, instance, label, max_states = 200000L, seconds = 5) {
  n <- nrow(events); m <- nrow(dead)
  if (n + m > 5000L) checker_error(paste(label, "is too large for interactive reconstruction."), "Not verified")
  all_steps <- rbind(events, dead)
  euler_order(all_steps, instance$depot, instance$depot, label)
  if (sum(all_steps$From == instance$depot) != 1L || sum(all_steps$To == instance$depot) != 1L)
    infeasible(paste(label, "must leave and return to the depot exactly once."))
  if (sum(all_steps$Cost) > instance$L + CHECK_TOL) infeasible(paste(label, "exceeds the route duration limit."))
  if (!any(all_steps$To %in% instance$IFs)) infeasible(paste(label, "never visits an IF."))
  keys <- pair_key(dead$From, dead$To); uniq <- unique(keys)
  counts <- tabulate(match(keys, uniq), length(uniq)); dead <- dead[match(uniq, keys), , drop = FALSE]; m <- nrow(dead)
  outgoing <- split(seq_len(m), as.character(dead$From)); seen <- new.env(hash = TRUE, parent = emptyenv())
  started <- proc.time()[[3]]; states <- 0L
  stack <- list(list(node = instance$depot, event = 1L, left = counts, load = 0, seenIF = FALSE, parent = 0L, choice = 0L))
  records <- list(); found <- 0L
  while (length(stack)) {
    state <- stack[[length(stack)]]; stack[[length(stack)]] <- NULL; states <- states + 1L
    if (states > max_states || (states %% 128L == 0L && proc.time()[[3]] - started > seconds))
      checker_error(paste(label, "reconstruction reached its search limit; feasibility has not been established."), "Not verified")
    if (state$event > n && !any(state$left)) {
      if (state$node == instance$depot && state$load <= CHECK_TOL && state$seenIF) {
        records[[length(records) + 1L]] <- state; found <- length(records); break
      }
      next
    }
    key <- paste(state$node, state$event, paste(state$left, collapse = ","), sprintf("%.17g", state$load), state$seenIF, sep = "|")
    if (exists(key, envir = seen, inherits = FALSE)) next
    assign(key, TRUE, envir = seen); records[[length(records) + 1L]] <- state; parent <- length(records)
    candidates <- outgoing[[as.character(state$node)]]; candidates <- candidates[state$left[candidates] > 0]
    choices <- if (length(candidates)) -rev(candidates) else integer()
    if (state$event <= n && events$From[state$event] == state$node) choices <- c(choices, state$event)
    for (choice in choices) {
      row <- if (choice > 0) events[choice, ] else dead[-choice, ]
      load <- state$load + row$Demand
      if (load > instance$Q + CHECK_TOL) next
      left <- state$left; next_event <- state$event
      if (choice > 0) next_event <- next_event + 1L else left[-choice] <- left[-choice] - 1L
      atIF <- row$To %in% instance$IFs
      if (atIF) load <- 0
      if (row$To == instance$depot && (next_event <= n || any(left) || load > CHECK_TOL)) next
      stack[[length(stack) + 1L]] <- list(node = row$To, event = next_event, left = left, load = load,
        seenIF = state$seenIF || atIF, parent = parent, choice = choice)
    }
  }
  if (!found) infeasible(paste(label, "has no continuous, capacity-feasible empty-return route preserving its service order and all traversals."))
  choices <- integer()
  while (records[[found]]$parent != 0L) {
    choices <- c(records[[found]]$choice, choices); found <- records[[found]]$parent
  }
  result <- do.call(rbind, lapply(choices, function(i) if (i > 0) events[i, , drop = FALSE] else dead[-i, , drop = FALSE]))
  result$Path <- cumsum(c(1L, head(as.integer(result$To %in% instance$IFs), -1L)))
  result
}

check_route <- function(df, instance, route) {
  label <- paste("Route", route)
  if (!nrow(df) || df$From[1] != instance$depot || tail(df$To, 1) != instance$depot ||
      (nrow(df) > 1 && any(head(df$To, -1) != tail(df$From, -1)))) infeasible(paste(label, "is not a continuous depot-to-depot route."))
  if (sum(df$From == instance$depot) != 1 || sum(df$To == instance$depot) != 1) infeasible(paste(label, "contains an internal depot visit."))
  if (!any(df$Type == "S")) infeasible(paste(label, "contains no required service."))
  cost <- sum(df$Cost)
  if (cost > instance$L + CHECK_TOL) infeasible(paste0(label, " duration ", cost, " exceeds L = ", instance$L, "."))
  load <- 0; peak <- 0; visits <- 0L
  for (i in seq_len(nrow(df))) {
    load <- load + df$Demand[i]; peak <- max(peak, load)
    if (load > instance$Q + CHECK_TOL) infeasible(paste0(label, " load ", load, " exceeds Q = ", instance$Q, " at traversal ", i, "."))
    if (df$To[i] %in% instance$IFs) { load <- 0; visits <- visits + 1L }
  }
  if (!visits || load > CHECK_TOL) infeasible(paste(label, "must visit an IF after its final service and return empty."))
  data.frame(Route = route, Duration = cost, Duration_limit = instance$L, Maximum_load = peak,
             Capacity = instance$Q, IF_visits = visits, Services = sum(df$Type == "S"))
}
check_coverage <- function(services, instance) {
  required <- instance$links$id[instance$links$required]
  counts <- vapply(required, function(id) sum(services == id), integer(1)); bad <- required[counts != 1L]
  if (length(bad)) {
    labels <- vapply(bad, function(id) {
      link <- instance$links[instance$links$id == id, ]
      paste0("(", link$from, ", ", link$to, "): ", sum(services == id), " services")
    }, character(1))
    infeasible(paste("Required links must be serviced exactly once:", paste(labels, collapse = "; ")))
  }
}

evaluate_solution <- function(solPath, instancePath = NULL, instance = NULL, max_states = 200000L, seconds = 5) {
  tryCatch({
    if (is.null(instance)) instance <- read_instance(instancePath)
    if (isTRUE(instance$ambiguous_links)) checker_error(
      "This graph has parallel links. The current solution format identifies traversals only by (from, to), so it cannot identify which parallel link was used. The graph is available, but validation requires a solution format with link identifiers.", "Not verified")
    sol <- read_solution(solPath); routes <- list(); notes <- character()
    if (sol$format == "x/y") {
      if (length(unique(sol$steps$Route)) > instance$vehicles) infeasible("The number of used routes exceeds VEHICLES.")
      routes <- reconstruct_xy(sol$steps, instance)
    } else {
      prepared <- list(); names_used <- character(); fleet <- 0
      for (i in seq_along(sol$routes)) {
        r <- sol$routes[[i]]
        if (!is.list(r) || anyDuplicated(names(r)) || !all(c("serviced", "deadhead", "lambda") %in% names(r)))
          checker_error(paste("BnP route", i, "needs serviced, deadhead, and lambda fields."))
        mult <- number(r$lambda, paste("Route", i, "lambda"), TRUE)
        if (mult == 0) next
        if (mult > 1) infeasible("A selected route has lambda > 1, which repeats its services (or repeats a route with no service).")
        name <- r$name
        if (is.null(name)) name <- as.character(i)
        if (!is.character(name) || length(name) != 1L || !nzchar(name) || name %in% names_used) checker_error("Selected BnP routes need unique nonempty names.")
        names_used <- c(names_used, name); fleet <- fleet + mult
        if (fleet > instance$vehicles) infeasible("The number of used routes (including lambda multiplicities) exceeds VEHICLES.")
        events <- decorate_steps(parse_pairs(r$serviced, "S", paste(name, "serviced")), instance, TRUE)
        events <- events[rev(seq_len(nrow(events))), , drop = FALSE]
        dead <- decorate_steps(parse_pairs(r$deadhead, "D", paste(name, "deadhead")), instance)
        if (!is.null(r$cost)) {
          declared <- number(r$cost, paste(name, "cost")); actual <- sum(events$Cost) + sum(dead$Cost)
          if (abs(actual - declared) > 1e-4 + CHECK_TOL) checker_error(paste0("Route ", name, " reports cost ", declared, " but its traversals cost ", actual, "."))
        }
        for (copy in seq_len(mult)) prepared[[paste0(name, if (mult > 1) paste0(" #", copy) else "")]] <- list(events = events, dead = dead)
      }
      services <- unlist(lapply(prepared, function(r) r$events$Link[r$events$Type == "S"]), use.names = FALSE)
      check_coverage(services, instance)
      for (name in names(prepared)) {
        r <- prepared[[name]]; routes[[name]] <- reconstruct_bnp_route(r$events, r$dead, instance, paste("Route", name), max_states, seconds)
      }
      notes <- c(notes, "BnP: displayed routes preserve service order and every supplied traversal. The export does not record the original full traversal order.")
    }
    services <- unlist(lapply(routes, function(df) df$Link[df$Type == "S"]), use.names = FALSE); check_coverage(services, instance)
    summary <- lapply(names(routes), function(k) check_route(routes[[k]], instance, k))
    summary <- if (length(summary)) do.call(rbind, summary) else data.frame()
    cost <- sum(vapply(routes, function(df) sum(df$Cost), numeric(1)))
    if (!is.null(sol$reportedCost)) {
      reported <- number(sol$reportedCost, "Reported objective")
      if (abs(cost - reported) > 1e-4 + CHECK_TOL) checker_error(paste0("Reported objective ", reported, " differs from recomputed cost ", cost, "."))
    }
    if (!is.finite(instance$vehicles)) notes <- c(notes, "No fleet-size constraint: the instance specifies an unbounded fleet.")
    list(status = "Feasible", message = "Exactly-once service, fleet, connectivity, capacity, duration, and empty-return checks passed.",
         Routes = routes, summary = summary, finalCost = cost, reportedCost = sol$reportedCost,
         format = sol$format, notes = notes, vehicles = instance$vehicles)
  }, checker_error = function(e) list(status = e$status, message = conditionMessage(e)),
     error = function(e) list(status = "Invalid input", message = paste("Unable to validate this input:", conditionMessage(e))))
}
generate_route_text <- function(Routes, IFs) {
  node_text <- function(nodes) ifelse(nodes %in% IFs, paste0("|", nodes, "|"), as.character(nodes))
  paste(vapply(names(Routes), function(name) {
    df <- Routes[[name]]
    walk <- paste0(node_text(df$From[1]), paste0(ifelse(df$Type == "S", "=", "-"), node_text(df$To), collapse = ""))
    paste0("Route ", name, ":\n  ", walk)
  }, character(1)), collapse = "\n\n")
}
