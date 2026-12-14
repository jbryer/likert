library(likert)
grDevices::pdf(NULL)

response_levels <- c("Low", "Neutral", "High")
items <- data.frame(
  First = factor(rep(response_levels, 2L), levels = response_levels),
  Second = factor(c("Low", "Low", "High", "Low", "Neutral", "High"),
                  levels = response_levels)
)

summary_colors <- function(p) {
  text_layers <- vapply(p$layers, function(layer) inherits(layer$geom, "GeomText"), logical(1))
  unlist(lapply(ggplot_build(p)$data[text_layers], function(layer) unique(layer$colour)))
}

fits <- list(likert(items), likert(items, grouping = factor(rep(c("A", "B"), each = 3L))))
for (fit in fits) {
  stopifnot(
    identical(summary_colors(plot(fit)), rep("black", 3L)),
    identical(summary_colors(plot(fit, text.color = "purple")), rep("purple", 3L)),
    identical(summary_colors(plot(fit, text.color = "purple",
                                 plot.percent.low.color = "blue",
                                 plot.percent.high.color = "red")),
              c("blue", "red", "purple"))
  )
}
invisible(grDevices::dev.off())
