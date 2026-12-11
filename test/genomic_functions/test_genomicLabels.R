
set.seed(123)
bed = generateRandomBed(nr = 50, fun = function(k) sample(letters, k, replace = TRUE))
bed[1, 4] = "aaaaa"

circos.par$xaxis.clock.wise = FALSE

circos.initializeWithIdeogram(plotType = "axis")
circos.genomicLabels(bed, labels.column = 4, side = "inside")
circos.clear()

local({
    output = tempfile(fileext = ".pdf")
    pdf(output, family = "Helvetica", compress = FALSE)
    device = dev.cur()
    on.exit({
        if(device %in% dev.list()) dev.off(device)
        unlink(output)
        circos.clear()
    })
    par(family = "Helvetica")
    bed = data.frame(chr = c("chr1", "chr2"), start = c(20, 40),
        end = c(30, 50), label = c("WWWW", "gjpq"))

    for(side in c("inside", "outside")) {
        circos.initialize(factors = bed$chr, xlim = c(0, 100))
        circos.genomicLabels(bed, labels.column = 4, side = side, family = "Courier")
        stopifnot(identical(par("family"), "Helvetica"))
        circos.clear()
    }

    circos.initialize(factors = bed$chr, xlim = c(0, 100))
    error = try(circos.genomicLabels(bed, labels.column = 4,
        facing = "bending", family = "Courier"), silent = TRUE)
    stopifnot(inherits(error, "try-error"), identical(par("family"), "Helvetica"))
    dev.off()
    stopifnot(any(grepl("/BaseFont /Courier", readLines(output, warn = FALSE, skipNul = TRUE), fixed = TRUE)))
})
