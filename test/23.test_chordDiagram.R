 
##################################################
## test chordDiagram

par(mar = c(1, 1, 1, 1))
mat = matrix(rnorm(100), 10)
rownames(mat) = letters[1:10]
colnames(mat) = letters[1:10]
chordDiagram(mat)
chordDiagram(mat, symmetric = TRUE)
chordDiagram(cor(mat), symmetric = TRUE)
chordDiagram(cor(mat), symmetric = TRUE, col = colorRamp2(c(-1, 0, 1), c("green", "white", "red")))
chordDiagram(cor(mat), symmetric = TRUE, col = colorRamp2(c(-1, 0, 1), c("green", "white", "red")), transparency = 0.5)
chordDiagram(cor(mat), symmetric = TRUE, col = colorRamp2(c(-1, 0, 1), c("green", "white", "red"), alpha = 0.1), transparency = 0.9)


mat = matrix(sample(1:100, 18, replace = TRUE), 3, 6)
rownames(mat) = LETTERS[1:3]
colnames(mat) = letters[1:6]

par(mfrow = c(3, 3))
chordDiagram(mat)
circos.par(gap.degree = c(rep(2, nrow(mat)-1), 10, rep(2, ncol(mat)-1), 10))
chordDiagram(mat)
circos.clear()

chordDiagram(mat, annotationTrack = "grid")
chordDiagram(mat, directional = TRUE)

chordDiagram(mat, order = c("a", "b", "A", "c", "d", "B", "e", "f", "C"))

chordDiagram(mat, row.col = 1:3)
chordDiagram(mat, column.col = 1:6)

chordDiagram(mat, annotationTrack = "grid", transparency = 0,
	preAllocateTracks = list(track.height = 0.05))
circos.trackPlotRegion(track.index = 1, panel.fun = function(x, y) {
	xlim = get.cell.meta.data("xlim")
	ylim = get.cell.meta.data("ylim")
	sector.name = get.cell.meta.data("sector.index")
	sector.name = paste0(rep(sector.name, 8), collapse = "")
	circos.text(mean(xlim), mean(ylim), sector.name, facing = "bending")
}, bg.border = NA)
	
chordDiagram(mat, annotationTrack = "grid", transparency = 0,
	preAllocateTracks = list(ylim = c(0, 2),
	                         track.height = 0.1))

chordDiagram(mat, annotationTrack = "grid", transparency = 0,
	preAllocateTracks = list(list(ylim = c(0, 2),
	                              track.height = 0.1),
							 list(ylim = c(0, 4),
	                              track.height = 0.05)))		

pdf("test.pdf")
par(mar = c(1, 1, 1, 1))
chordDiagram(mat, directional = TRUE)
dev.off()


## test if some category is reduced
mat = matrix(rnorm(25), 5, 5)
mat2 = mat
mat2[, 2] = 0
chordDiagram(mat2)

## test groups without sectors in the plotted data
circos.clear()
links = data.frame(from = c("A", "B", "C"), to = c("B", "C", "A"), value = 1:3)
group = factor(c(A = "second", B = "first", C = "second", D = "unused"),
               levels = c("first", "unused", "second"))
chordDiagram(links, group = group, big.gap = 10, small.gap = 2)
sectors = get.all.sector.index()
stopifnot(identical(sectors, c("B", "A", "C")))
starts = sapply(sectors, function(sector) {
	get.cell.meta.data("cell.start.degree", sector.index = sector)
})
ends = sapply(sectors, function(sector) {
	get.cell.meta.data("cell.end.degree", sector.index = sector)
})
gaps = (ends - starts[c(2, 3, 1)]) %% 360
stopifnot(isTRUE(all.equal(unname(gaps), c(10, 2, 10))))
circos.clear()
