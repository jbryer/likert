library(likert)

groups <- c("First group with a long label", "Second group with a long label")
responses <- c("Disagree", "Neutral", "Agree")
items <- data.frame(Item = factor(responses, levels = responses))
items <- rbind(items, items)

check_group_positions <- function(p, expected_groups) {
  built <- ggplot_build(p)
  group_scale <- built$layout$panel_scales_x[[1]]
  stopifnot(setequal(group_scale$get_limits(), expected_groups))
  stopifnot(all(grepl("\n", group_scale$get_labels(), fixed = TRUE)))

  text <- vapply(p$layers, function(layer) inherits(layer$geom, "GeomText"), FALSE)
  bars <- vapply(p$layers, function(layer) inherits(layer$geom, "GeomBar"), FALSE)
  stopifnot(any(text))
  bar_positions <- unique(as.numeric(unlist(lapply(built$data[bars], `[[`, "x"))))
  stopifnot(setequal(bar_positions, seq_along(expected_groups)))
  for (layer_data in built$data[text]) {
    stopifnot(setequal(as.numeric(layer_data$x), bar_positions))
  }
  invisible(group_scale)
}

model <- likert(items, grouping = rep(groups, each = 3))
check_group_positions(plot(model, wrap.grouping = 12), groups)

p <- likert.bar.plot(model, group.order = groups, wrap.grouping = 12)
group_scale <- check_group_positions(p, groups)
stopifnot(identical(group_scale$get_limits(), rev(groups)))

# Different data values can have the same wrapped display label.
groups <- c("First group with a long label", "First  group with a long label")
model <- likert(items, grouping = rep(groups, each = 3))
group_scale <- check_group_positions(plot(model, wrap.grouping = 12), groups)
stopifnot(length(unique(group_scale$get_labels())) == 1L)
