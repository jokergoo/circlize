library(circlize)

sizes = c(1, 2, 4, 3)
groups = rep(c("A", "B"), each = 2)
colors = colorRamp2(c(1, 4), c("white", "steelblue"))

pdf(file = NULL)
circos.initialize(c("A", "B"), xlim = c(0, 2))
error = tryCatch(
    circos.heatmap(sizes, split = groups, col = colors, cluster = FALSE),
    error = identity
)
stopifnot(inherits(error, "error"),
          grepl("circos.heatmap.initialize", conditionMessage(error), fixed = TRUE))
circos.clear()

circos.heatmap.initialize(sizes, split = groups, cluster = FALSE)
circos.heatmap(sizes, col = colors)
circos.heatmap(rev(sizes), col = colors)
stopifnot(identical(get.all.sector.index(), c("A", "B")),
          identical(get.all.track.index(), 1:2))
circos.clear()
invisible(dev.off())
