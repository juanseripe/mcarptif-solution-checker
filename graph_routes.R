# Keep service/deadhead and opposite-direction traversals visible on a shared
# physical link. Repeated identical traversals share a lane with step numbers.
route_highlights <- function(steps, coords) {
  extent <- max(diff(range(coords[, 1])), diff(range(coords[, 2])), 1)
  key <- paste(steps$Type, steps$From, steps$To, sep = ":")
  groups <- split(seq_len(nrow(steps)), factor(key, levels = unique(key)))
  physical <- vapply(groups, function(idx) paste(sort(c(steps$From[idx[1]], steps$To[idx[1]])), collapse = ":"), character(1))
  lanes <- numeric(length(groups))
  for (link in unique(physical)) {
    ids <- which(physical == link)
    lanes[ids] <- (seq_along(ids) - (length(ids) + 1) / 2) * extent * .04
  }
  lapply(seq_along(groups), function(g) {
    idx <- groups[[g]]; row <- steps[idx[1], ]
    a <- coords[as.character(row$From), ]; b <- coords[as.character(row$To), ]
    delta <- if (row$From < row$To) b - a else a - b
    norm <- sqrt(sum(delta^2)); normal <- if (norm > 0) c(-delta[2], delta[1]) / norm else c(0, 0)
    control <- (a + b) / 2 + 2 * lanes[g] * normal
    t <- seq(0, 1, length.out = 21)
    curve <- outer((1 - t)^2, a) + outer(2 * t * (1 - t), control) + outer(t^2, b)
    if (row$From == row$To) {
      radius <- extent*.02 + abs(lanes[g])
      theta <- seq(-pi/2,3*pi/2,length.out=21)
      curve <- cbind(a[1]+radius*cos(theta),a[2]+radius+radius*sin(theta))
    }
    service <- row$Type == "S"
    label <- if (service) "Service (=)" else "Deadheading (-)"
    text <- paste0(label, ": ", row$From, " → ", row$To,
      "<br>Traversal", if (length(idx) > 1) "s" else "", ": ", paste(idx, collapse = ", "),
      "<br>Segment", if (length(unique(steps$Path[idx])) > 1) "s" else "", ": ", paste(unique(steps$Path[idx]), collapse = ", "),
      "<br>Times traversed: ", length(idx), "<br>Cost per traversal: ", row$Cost,
      if (service) paste0("<br>Demand: ", row$Demand) else "")
    color <- if (service) "#00876c" else "#b44b12"
    list(type = row$Type, from = row$From, to = row$To, steps = idx,
      x = curve[, 1], y = curve[, 2], text = text, name = label, color = color,
      dash = if (service) "solid" else "dash",
      arrow = list(x = curve[14, 1], y = curve[14, 2], ax = curve[11, 1], ay = curve[11, 2],
        xref = "x", yref = "y", axref = "x", ayref = "y", text = "", showarrow = TRUE,
        arrowhead = 2, arrowsize = 1.2, arrowwidth = 2, arrowcolor = color))
  })
}
