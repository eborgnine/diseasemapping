#+ setup
options(warn=1)
library('mapmisc')

# Perspective projection used by the perspective vignette. Many isohedron
# points cannot be projected; geom() keeps those as NA coordinates.
x = vect(cbind(130, 15), crs=crsLL)
hk = vect(cbind(114.1849161, 22.350627), crs=crsLL)
myProj = suppressWarnings(
  tpers(x=vect(c(x, hk)), hKm=2*1000, tilt=-15, axis='seu')
)

isoT = suppressWarnings(project(vect(mapmisc::isohedron, crs=crsLL), myProj))
isoGeom = geom(isoT)
stopifnot(any(is.na(isoGeom[, 'x']) | is.na(isoGeom[, 'y'])))

ellipse = suppressWarnings(mapmisc:::crsRegionEllipse(myProj))
stopifnot(is.matrix(ellipse), nrow(ellipse) > 2, ncol(ellipse) == 2)
stopifnot(all(is.finite(ellipse)))

stopifnot(!is.null(attributes(myProj)$ellipse))
stopifnot(all(is.finite(crds(attributes(myProj)$ellipse))))

# wrapPoly() and moll() also consume projected coordinates.
worldMapLL = project(unwrap(worldMap), crsLL)
wp = suppressWarnings(wrapPoly(worldMapLL, myProj))
stopifnot(length(wp) > 0)

ice = worldMapLL[grep('Iceland', worldMapLL$NAME)]
mollIce = moll(ice, angle=10)
stopifnot(!is.null(mollIce))

# Sample points for openmap() zoom: failed Mercator projections must not
# add an extra tile to unique(cellFromXY()).
e = ext(attributes(myProj)$ellipse)
testRast = rast(e, res=(xmax(e) - xmin(e))/20, crs=myProj)
testPointsMerc = suppressWarnings(project(as.points(testRast), crsMerc))
mercCrds = mapmisc:::.finiteCrds(testPointsMerc)
stopifnot(nrow(mercCrds) > 0, nrow(mercCrds) < nrow(testPointsMerc))
mercGrid = rast(ext(-20037508.34, 20037508.34, -20037508.34, 20037508.34),
  nrows=8, ncols=8, crs=crsMerc)
cellsFinite = cellFromXY(mercGrid, mercCrds)
cellsAll = cellFromXY(mercGrid, geom(testPointsMerc)[, c('x', 'y')])
stopifnot(length(unique(cellsFinite)) == length(unique(stats::na.omit(cellsAll))))
stopifnot(any(is.na(cellsAll)))

# scaleBar() should skip a north arrow when the legend point does not invert.
pdf(NULL)
map.new(myProj)
sb = scaleBar(myProj, 'bottomleft')
stopifnot(is.list(sb))
dev.off()
