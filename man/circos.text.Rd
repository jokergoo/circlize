\name{circos.text}
\alias{circos.text}
\title{
Draw text in a cell
}
\description{
Draw text in a cell
}
\usage{
circos.text(
    x, y,
    labels,
    sector.index = get.current.sector.index(),
    track.index = get.current.track.index(),
    direction = NULL,
    facing = c("inside", "outside", "reverse.clockwise", "clockwise",
    "downward", "bending", "bending.inside", "bending.outside"),
    niceFacing = FALSE,
    adj = par("adj"),
    cex = 1,
    col = par("col"),
    font = par("font"),
    ...)
}
\arguments{

  \item{x}{Data points on x-axis}
  \item{y}{Data points on y-axis}
  \item{labels}{Labels for each points}
  \item{sector.index}{Index for the sector}
  \item{track.index}{Index for the track}
  \item{direction}{deprecated, use \code{facing} instead.}
  \item{facing}{Facing of text. Please refer to vignette for different settings}
  \item{niceFacing}{Should the facing of text be adjusted to fit human eyes?}
  \item{adj}{offset for text. By default the text position adjustment is either horizontal or vertical in the canvas coordinate system. The "circular horizontal" offset can be set as a value in degree unit and the value should be wrapped by \code{\link{degree}}.}
  \item{...}{Pass to \code{\link[graphics]{text}}}
  \item{cex}{Font size}
  \item{col}{Font color}
  \item{font}{Font style}

}
\details{
The function is similar to \code{\link[graphics]{text}}. All you need to note is the \code{facing} settings.

For radial labels that extend outward, use \code{facing = "clockwise"} and
\code{adj = c(0, 0.5)} to anchor each label at its edge nearest the circle.
\code{niceFacing = TRUE} keeps the labels readable on both sides of the circle.
A negative first component of \code{adj} adds a gap proportional to the label width.
Use a fixed offset in \code{y}, such as \code{\link{mm_y}}, to give labels of
different widths the same gap.
}
\seealso{
\url{https://jokergoo.github.io/circlize_book/book/graphics.html#text}
}
\examples{
sectors = letters[1:4]
circos.par(points.overflow.warning = FALSE)
circos.initialize(sectors, xlim = c(0, 10))
circos.trackPlotRegion(sectors, ylim = c(0, 10),
  track.height = 0.5, panel.fun = function(x, y) {
    circos.text(3, 1, "inside", facing = "inside", cex = 0.8)
    circos.text(7, 1, "outside", facing = "outside", cex = 0.8)
    circos.text(0, 5, "reverse.clockwise", facing = "reverse.clockwise",
        adj = c(0.5, 0), cex = 0.8)
    circos.text(10, 5, "clockwise", facing = "clockwise", adj = c(0.5, 0),
        cex = 0.8)
    circos.text(5, 5, "downward", facing = "downward", cex = 0.8)
    circos.text(3, 9, "====bending.inside====", facing = "bending.inside",
        cex = 0.8)
    circos.text(7, 9, "====bending.outside====", facing = "bending.outside",
        cex = 0.8)
})
circos.clear()

# Place labels 2 mm outside the chord diagram's grid track.
labels = c("A", "Long label")
links = matrix(c(1, 2, 2, 1), nrow = 2, dimnames = list(labels, labels))
circos.par(track.margin = c(0, 0))
chordDiagram(links, annotationTrack = "grid",
    preAllocateTracks = list(track.height = mm_h(25)))
circos.track(track.index = 1, panel.fun = function(x, y) {
    circos.text(CELL_META$xcenter, CELL_META$cell.ylim[1] + mm_y(2),
        CELL_META$sector.index, facing = "clockwise", niceFacing = TRUE,
        adj = c(0, 0.5))
}, bg.border = NA)
circos.clear()
}
