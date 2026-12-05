library(likert)

responses <- factor(c("Low", "High", "High"), levels = c("Low", "High"))
items <- data.frame(Gamma = responses, Alpha = responses, Beta = responses)
l <- likert(items)
item_order <- c("Beta", "Gamma", "Alpha")

item_limits <- function(p) {
    ggplot2::ggplot_build(p)$layout$panel_scales_x[[1L]]$get_limits()
}

stopifnot(
    identical(item_limits(plot(l, type = "heat", group.order = item_order)), rev(item_order)),
    identical(item_limits(likert.heat.plot(l, group.order = item_order)), rev(item_order)),
    identical(item_limits(plot(l, type = "heat")), c("Alpha", "Beta", "Gamma")),
    identical(item_limits(plot(l, type = "heat", group.order = NULL)), c("Alpha", "Beta", "Gamma"))
)
