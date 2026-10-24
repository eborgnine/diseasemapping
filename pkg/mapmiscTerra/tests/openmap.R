#+ setup
options(warn=1)
library('mapmisc')

# Offline: south pole does not project to a Lambert conformal conic, and
# crds() then returns fewer rows than the point vector. Cell indexes must
# still line up, with those points left NA, and must match the old
# crds() result when every point does project.
pole_xy = as.matrix(expand.grid(
  seq(-170, 180, len=100),
  as.vector(outer(c(-1, 1), seq(83, 90, len=201)))
))
pole_pts = vect(
  pole_xy, crs=crsLL,
  atts=data.frame(pole=c('south', 'north')[1 + (pole_xy[, 2] > 0)])
)
refuse_row_warning = function(expr) {
  withCallingHandlers(
    expr,
    warning=function(w) {
      if(grepl("not a multiple of the number of rows", conditionMessage(w))) {
        stop(conditionMessage(w), call.=FALSE)
      }
    }
  )
}
lcc_rast = rast(ext(-5e5, 5e5, -6e5, 7e5), resolution=1e5, crs="EPSG:4839")
pole_lcc = suppressWarnings(project(pole_pts, "EPSG:4839"))
pole_lcc$cell = refuse_row_warning(
  mapmisc:::.openmapCellIndex(lcc_rast, pole_lcc)
)
pole_geom = geom(pole_lcc)
pole_ok = which(!is.na(pole_geom[, 'x']) & !is.na(pole_geom[, 'y']))
stopifnot(length(pole_lcc$cell) == nrow(pole_lcc))
stopifnot(all(is.na(pole_lcc$cell[crds(pole_pts)[, 2] == -90])))
stopifnot(identical(
  pole_lcc$cell[pole_geom[pole_ok, 'geom']],
  cellFromXY(lcc_rast, pole_geom[pole_ok, c('x', 'y'), drop=FALSE])
))
ll_rast = rast(ext(-180, 180, -90, 90), resolution=5, crs=crsLL)
pole_ll = suppressWarnings(project(pole_pts, crsLL))
pole_ll_cells = refuse_row_warning(
  mapmisc:::.openmapCellIndex(ll_rast, pole_ll)
)
stopifnot(identical(pole_ll_cells, cellFromXY(ll_rast, crds(pole_ll))))

#if(!exists('mapmiscCachePath'))
#  mapmiscCachePath = system.file('extdata', package='mapmisc')

#if(!exists('mapmiscCacheReadOnly'))
#  mapmiscCacheReadOnly = TRUE


options(
#  mapmiscCachePath = mapmiscCachePath,
#  mapmiscCacheReadOnly = mapmiscCacheReadOnly,
  mapmiscVerbose=TRUE)

#getOption("mapmiscCachePath")
#getOption("mapmiscCacheReadOnly")
#'

if(!interactive()) pdf("openmap.pdf")

#+ simplePlot
myraster = rast(ext(8,18,0,10), crs=crsLL)
values(myraster) = seq(0,1,len=ncell(myraster))

myPoints = as.points(myraster)[
  seq(1,ncell(myraster),len=5)]

plot(myraster)
points(myPoints)
#'
#' 
#+ africaPlots 
  
  # utm zone 32
  utmproj = crs("epsg:3064") 
  myrasterUTM = project(myraster, utmproj)
  myPointsUTM = project(myPoints, utmproj)
  plot(myrasterUTM)
  points(myPointsUTM)
  
  myPointsMercator = project(myPoints, crsMerc)
  
  
  myplot = function(first,second=first) {
    par(mar=c(0,0,0,0))
    plot(first)
    plot(mytiles, add=TRUE)
    plot(second,add=TRUE,col='blue')
#	points(mycities,col='red')
#	text(mycities, labels=mycities$name, col='red',pos=4)
    scaleBar(first)
  }
  
  thezoom=6
  
  print(1)

# and if the OpenStreetMap.org web site can be accessed
  
  # raster, result will be in project of the raster (long-lat)
  mytiles = openmap(
    x=extend(myraster,1),
    zoom=thezoom)
  terra::is.int(mytiles)

  if(!is.null(attributes(mytiles)$source)) {
    mytiles2 = rast(attributes(mytiles)$source)
    has.RGB(mytiles2)
    plot(mytiles2)
    terra::is.int(mytiles2)
  }

  theFile = tempfile(fileext='.tif')
  writeRaster(mytiles, theFile)
  mytiles3 = rast(theFile)
  has.RGB(mytiles3)
  plot(mytiles3)
  terra::is.int(mytiles3)


  myplot(myraster, myPoints)

print(2)


  # slash at the end
  mytiles = openmap(extend(myraster,1),zoom=thezoom, 
    path="http://tile.openstreetmap.org/")
#		mycities = GNcities(extend(myraster,1),max=5)
  myplot(myraster, myPoints)
print(3)

  
  # no http at beginning
  mytiles = openmap(extend(myraster,1),path="tile.openstreetmap.org")
#		mycities = GNcities(extend(myraster,1),max=5)
  myplot(myraster, myPoints)
  

print(4)

  
  # extent, tiles will be long-lat
  mytiles = openmap(ext(myraster),zoom=thezoom)
  # cities will be long=lat
#		mycities = GNcities(extent(myraster),max=5,lang="fr")
#		myplot(mycities,myPoints)

print(5)

  
  # give the bbox, long lat
  mytiles = openmap(ext(myraster),zoom=thezoom)
#		mycities = GNcities(bbox(myraster),max=5)
#		myplot(mycities,myPoints)
  

print(6)

  
  # give points, result is CRS of points (long-lat)
  mytiles = openmap(myPoints,zoom=thezoom)
#		mycities = GNcities(myPoints,max=5,lang="es")
  myplot(myPoints)

print(7)

  
  # UTM raster
  mytiles = openmap(myrasterUTM,zoom=thezoom)
#		mycities = GNcities(myrasterUTM,max=5)
  myplot(myrasterUTM, myPointsUTM)

print(8)

  
  # supply a crs
  mytiles = openmap(x=ext(myrasterUTM),zoom=thezoom, 
    crs=crs(myrasterUTM))
#		mycities = GNcities(myrasterUTM,max=5)
  myplot(myrasterUTM, myPointsUTM)

print(9)

  
  # utm points
  mytiles = openmap(myPointsUTM,zoom=thezoom)
#		mycities = GNcities(myPointsUTM,max=5)
  myplot(myPointsUTM)

print(10)

  
  # specify different output crs
  mytiles = openmap(myPointsUTM, crs=crsLL)
#  x = myPointsUTM;crs=crsLL;path='osm';maxTiles=9;buffer=0;fact=1;verbose=TRUE;cachePath=tempdir();suffix=NULL
#	mycities = GNcities(myPoints,max=5)
  myplot(myPoints)

print(11)

  
  # one point only
  mytiles = openmap(x=crds(myPoints)[1,], zoom=4, crs=crs(myPoints), buffer=10, fact=2)
  myplot(myPoints)

print(12)  
#'
#'   
#' ams city hall
#+ ams
  cityHall = vect(cbind(4.891111, 52.373056),
    crs=crsLL)
#  cityHall = project(cityHall,crs("epsg:28992"))
  cityHall = project(cityHall,crs("epsg:32631"))
  mytiles = openmap(cityHall, buffer=50)

  map.new(mytiles)
  plot(mytiles, add=TRUE)
  points(cityHall, pch=3, col='blue',cex=4)
  scaleBar(mytiles, 'topright', bty='n', col='red')
#'  

# transparency

  secondMap = openmap(
    c(-11, 9),
    buffer=2, maxTiles = 5,
    fact=2
  )
  transMap2 = tonerToTrans(secondMap, mostCommon=1:2, threshold = 200,
    col = 'red')
  map.new(transMap2, bg='green')
  plot(transMap2, add=TRUE)

  transMap3 = rast(attributes(transMap2)$source)
  map.new(transMap2, bg='green')
  plot(transMap2, add=TRUE)
  

  
  # Projected, non-Mercator output. Same arguments as the Germany knot map:
  # EPSG:4839, zoom 5, fact 2, 200 km buffer. Pole filling must not warn.
  germany_ll = vect(
    cbind(c(5.9, 15, 15, 5.9), c(47.3, 47.3, 55.1, 55.1)),
    type='polygons', crs=crsLL
  )
  germany_lcc = project(germany_ll, 'EPSG:4839')
  coarse = rast(
    extend(ext(germany_lcc), 150 * 1000),
    resolution=100 * 1000, crs='EPSG:4839'
  )
  germany_tiles = refuse_row_warning(openmap(
    coarse, zoom=5, fact=2, buffer=200 * 1000, verbose=TRUE
  ))
  stopifnot(same.crs(germany_tiles, coarse))
  stopifnot(!all(is.na(values(germany_tiles))))
  map.new(coarse, buffer=0)
  plot(germany_tiles, add=TRUE)

  if(!interactive()) dev.off()
