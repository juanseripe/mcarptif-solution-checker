# Facility detachment is structural, so re-reading an exported instance is idempotent.
# Keep original road-node labels; allocate IF leaves first, then the depot, matching
# the existing benchmark convention (depot 0 when that label is unused).
detach_facilities <- function(links, nodes, depot, IFs) {
  facilities <- c(depot, IFs)
  detached <- function(v) {
    incident <- links[links$from == v | links$to == v, , drop = FALSE]
    neighbours <- unique(ifelse(incident$from == v, incident$to, incident$from))
    if (length(neighbours) != 1L || neighbours %in% facilities ||
        any(incident$required) || any(incident$cost != 0)) return(FALSE)
    (nrow(incident) == 1L && incident$type == 'edge') ||
      (nrow(incident) == 2L && all(incident$type == 'arc') &&
       sum(incident$from == v) == 1L && sum(incident$to == v) == 1L)
  }
  already <- vapply(facilities, detached, logical(1))
  # A shared depot/IF needs separate leaves even if the shared location is a leaf.
  already[duplicated(facilities) | duplicated(facilities, fromLast = TRUE)] <- FALSE
  mapped <- facilities
  add_leaf <- function(location, use_zero = FALSE) {
    leaf <- if (use_zero && !0 %in% nodes) 0 else max(nodes) + 1
    nodes <<- c(nodes, leaf)
    links <<- rbind(links, data.frame(from=location, to=leaf, cost=0,
      serv_cost=0, demand=0, required=FALSE, type='edge', section='LIST_NOREQ_EDGES'))
    leaf
  }
  for (i in seq_along(IFs)) if (!already[i+1L]) mapped[i+1L] <- add_leaf(IFs[i])
  if (!already[1]) mapped[1] <- add_leaf(depot, TRUE)
  list(links=links, nodes=sort(nodes), depot=mapped[1], IFs=mapped[-1],
       transformation=list(applied=any(!already),
         mapping=data.frame(Role=c('Depot',paste('IF',seq_along(IFs))),
                            Original=facilities, Facility=mapped, Added=!already)))
}

write_checker_instance <- function(instance, path) {
  fmt <- function(x) format(x, scientific=FALSE, trim=TRUE, digits=15)
  links <- instance$links
  sections <- c('LIST_REQ_EDGES','LIST_NOREQ_EDGES','LIST_REQ_ARCS','LIST_NOREQ_ARCS')
  header <- c(paste('NAME :',instance$name), paste('NODES :',igraph::vcount(instance$G)),
    vapply(sections,function(s)paste(sub('LIST_','',s),' : ',sum(links$section==s),sep=''),character(1)),
    if (is.finite(instance$vehicles)) paste('VEHICLES :',fmt(instance$vehicles)),
    paste('CAPACITY :',fmt(instance$Q)),paste('DUMPING_COST :',fmt(instance$dumping_cost)),
    paste('MAX_TRIP :',fmt(instance$L)))
  lines <- header
  for (section in sections) {
    lines <- c(lines,paste(section,':'))
    for (i in which(links$section==section)) {
      e <- links[i,]
      lines <- c(lines,paste0('(',fmt(e$from),',',fmt(e$to),') ',
        if(e$required) paste0('serv_cost ',fmt(e$serv_cost),' ') else '',
        'trav_cost ',fmt(e$cost),if(e$required)paste0(' demand ',fmt(e$demand))else ''))
    }
  }
  writeLines(c(lines,paste('DEPOT :',instance$depot),
               paste('DUMPING_SITES :',paste(instance$IFs,collapse=','))),path,useBytes=TRUE)
}

fleet_label <- function(vehicles) if (is.finite(vehicles)) as.character(vehicles) else 'Unbounded'
