### Relevant Tutorials
#https://rspatial.org/pkg/5-methods.html
lapply(c("dplyr", "sf", "terra", "tidyterra", "gstat", "ggplot2"), require, character.only = T)
##sf: points, lines, polygon # terra: raster
### dplyr
# A general understanding of dplyr data manipulation is a good R skill to develop
# dplyr functions work on sf objects
# As well as join/binding/merging functions
#https://dplyr.tidyverse.org/
#CheatSheet: https://github.com/rstudio/cheatsheets/blob/main/data-transformation.pdf

### Setup Parameters
#Study Area Size
xrow <- 200 # X extent of study area
ycol <- 200 # Y extent of study area
field <- expand.grid(x = 1:(xrow), y = 1:(ycol)) 

### sf object structure
#Cheat Sheet: https://rstudio.github.io/cheatsheets/sf.pdf
#st vs sf objects
#sf = table with feature attributes and feature geometry
#sfc = the list-column with the geometries, composed of sfg
#sfg = geometry of individual simple feature

### Points
#Create a single point object, most basic object type
p1 <- st_point(c(0, 0))
p1a <- st_point(c(10, 10))
#Convert to sf/sfc to allow data frame structure 
p2 <- st_point(c(xrow, ycol)) %>% st_sfc() %>% st_as_sf()

#Combine individual objects into a single sf dataframe
st_sfc(p1, p1a)

#Create a series of point from a dataframe of coordinates
hold.points <- expand.grid(x = seq(1, xrow, 10), y = seq(1, ycol, 10)) %>%
  st_as_sf(coords = c("x", "y")) %>% mutate(id = row_number())

### Lines
# To create a line from points, first create a multipoint object
hold.multipoint <- st_sfc(c(p1, p1a))
# Then cast the multipoint to a line
hold.line <- st_cast(hold.multipoint, "MULTILINESTRING")
plot(hold.line)

# You can also manipulate points into a line object
hold.lines <- hold.points %>% cbind(., st_coordinates(.)) %>%
  #When working with a dataframe of sf objects, 
  #need to use group_by/summarize to combine geometries
  group_by(Y) %>% summarize(geometry = st_union(geometry)) %>%
  st_cast(., "MULTILINESTRING")
plot(hold.lines)


### Polygons
hold.polygon <- list(matrix(c(0,0,xrow,0,xrow, ycol, 0,ycol,0,0), byrow = T, ncol = 2)) %>%
  st_polygon() %>% st_sfc()
#note: make sure the polygon closes, ALSO order matters
hold.polygon2 <- list(matrix(c(0,0,xrow, ycol,xrow,0, 0,ycol,0,0), byrow = T, ncol = 2)) %>%
  st_polygon() %>% st_sfc()

# You can also manipulate points into a polygon object, but ordering makes things hard
hold.polygons <- hold.points %>% mutate(Group = sample(letters[1:10], size = nrow(.), replace = T)) %>%
  #When working with a dataframe of sf objects, 
  #need to use group_by/summarize to combine geometries
  group_by(Group) %>% summarize(geometry = st_union(geometry)) %>%
  st_cast(., "POLYGON")
#This should look weird
plot(hold.polygons)

### Additional sf Functions
# Create a "bounding box" (extent)
hold.bbox <- st_bbox(c(xmin = 0, xmax = xrow, ymax = ycol, ymin = 0))

# Buffer an object by a set distance
hold.circle <- st_buffer(p2, 10)

# Get coordinates of object
st_coordinates(hold.points)

# Sample points within the bounds of an object
st_sample(hold.circle, 10, exact = T)

# Make a grid of points or polygons
st_make_grid(hold.bbox, cellsize = 10, what = "centers")
st_make_grid(hold.bbox, n = c(20,20), what = "polygons", square = F)

# Extract column values by one object's location relative to another. 
hold.grid.vals <- st_make_grid(hold.bbox, cellsize = 10, what = "polygons") %>% 
  st_as_sf() %>% mutate(X = runif(nrow(.)))
st_join(hold.points, hold.grid.vals) 

ggplot() +
  geom_sf(data = hold.grid.vals) + 
  geom_sf(data = hold.points)

# Note: Default is "intersect" but can specify any number of spatial join types
# sf has a long list of "join" options, depending on the type of interaction between objects
# Need to review function specific criteria
st_contains(hold.grid.vals, hold.points)
#Specify sparse = F to get a full matrix of all interactions
st_contains(hold.grid.vals, hold.points, sparse = F)

#The type of join will depend on what type of object both inputs are (point, line, or polygon)
#see cheat sheet for more details

#Return the values at overlapping features
st_intersection(hold.points, hold.grid.vals)
#Return the index of overlapping features
st_intersects(hold.points, hold.grid.vals)

# Combine objects into a single boundary/object
st_union(hold.points)

# Convex Hull Boundary around objects
st_convex_hull(hold.points)

# Find distance between objects
# If you provide one object, returns matrix for distance among all in object
st_distance(hold.points)
# If two objects, can specify by element to get paired distances by row number
st_distance(hold.points, hold.grid.vals)
st_distance(hold.points, hold.grid.vals %>%
              dplyr::arrange(-dplyr::row_number()), by_element = T)

# Find area of polygon
st_area(hold.polygons)

# Find length of line
st_length(hold.lines)

### Assign the Coordinate Reference System
st_crs(hold.points) <- 4326

# Change the CRS of a sf object
st_transform(hold.circle, 4326)

# Save object to file
st_write(hold.circle, "Polygon.shp", append = F)
# Specify append = F to overwrite, otherwise will combine to existing file

# Read object from file
st_read("Polygon.shp")

# In some cases, to interact with a terra raster,
# need to convert sf object to a terra object (SpatVector)
vect(p2)


### Terra and Tidyterra
#Cheat Sheet: https://rdrr.io/github/rspatial/terra/man/terra-package.html

#Create a raster from scratch
hold.rast <- rast(ncol=10, nrow=10, xmin=0, xmax=xrow, ymin=0, ymax=ycol)
hold.rast2 <- rast(resolution = 1, xmin=0, xmax=xrow, ymin=0, ymax=ycol)

#Manipulate values of raster
values(hold.rast) <- runif(ncell(hold.rast))

#Combine rasters into a single stack of objects
hold.stack <- c(hold.rast, hold.rast)
names(hold.stack) <- c("a", "b")

#must be same extent/resolution
c(hold.rast, hold.rast2)

#For single layer, use tidyterra/dplyr functions to adjust cells
hold.mutate <- hold.rast %>%
  mutate(lyr.2 = lyr.1*2)

#apply function to overlapping cells in a raster stack
sum.stack <- app(hold.stack, fun = sum)

#Extract values at points for each date available
pull.points <- extract(hold.mutate, vect(hold.points))

#Apply function across values at points
mean.points <- extract(hold.mutate, vect(hold.points), fun = mean, raw = T)

# Extract also be applied to polygons, but extra summarization is needed
# Returns a column for each layer, a row for each unique interaction (polygon to cell)
pull.points <- extract(hold.mutate, vect(st_buffer(hold.points,5))) %>%
  group_by(ID) %>%
  summarize(lyr.1 = mean(lyr.1),
            lyr.2 = mean(lyr.2))

#Change CRS of a terra object
project(hold.mutate, "EPSG:3269")
#note: You specify the CRS differently for terra than in sf

#Save Raster to file
writeRaster(hold.rast, "NAME.tif", overwrite = T)

#Read Raster from File
rast("NAME.tif")

### Plotting SF and Terra Objects
# Beyond knowing the specific functions for each object type,
# ggplot functions are broadly applicable
# https://ggplot2.tidyverse.org/articles/ggplot2.html
# Cheat Sheet: https://rstudio.github.io/cheatsheets/data-visualization.pdf
ggplot() +
  geom_spatraster(data = hold.rast) +
  geom_sf(data = hold.points)


### Generating a Gaussian Random Field
env1.model <- gstat(formula = z~1, ## We assume that there is a constant trend in the data
                    locations = ~x+y,
                    dummy = T,    ## Logical value to set to True for unconditional simulation
                    beta = 0,  ## Necessity to set the average value over the field
                    model = vgm(psill=.1,## Partial sill = Magnitude of variation, value that variogram levels out at 
                                range= 10 ,## Maximal distance of autocorrelation, where variogram levels out
                                nugget=.1,## Small-scale variations
                                model='Gau'), ## Spherical semi-variogram model
                    nmax=40) ## number of nearest observations used for each new prediction
field$z <- predict(env1.model, field, nsim = 1)[,"sim1"]
env1 <- rast(field[c("x", "y", "z")])
ggplot() + geom_spatraster(data = env1)


####to make similar a resolution and extend we use the function resample
?resample
