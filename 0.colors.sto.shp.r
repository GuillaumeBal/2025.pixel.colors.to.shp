rm(list = ls())

require(magrittr)
require(ggplot2)
require(ggmap)
require(raster)
require(dplyr)
require(data.table)
require(loon)
require(openxlsx)

wd <- 'C:/Users/gbal/Desktop/maeva' %T>% setwd

dir()

my.map <- 
  #raster('geoetel.tif') %>% rectify()
  #raster::brick(x="geoetel.tif")
  terra::rast('geoetel.tif') %>% 
  terra::rectify()
#stack('geoetel.tif') %>% terra::rectify()
#plotRGB(my.map)

# make as df for use with ggplot 
my.map.df <- 
  my.map %>% as.data.frame(., xy = TRUE)

# some work on colors
my.map.df %<>% 
  rename(red = geoetel_1, # Rename bands
         green = geoetel_2,
         blue = geoetel_3) %>% 
  filter(red != 0)

my.map.df %<>% 
  mutate(red = red %>% round,
         blue = blue %>% round,
         green = green %>% round)

# my.map.df$rgb.comb <- 
#   my.map.df %>% {paste(.$red, .$green, .$blue, sep ='@')}

# 17 base colours
base.colors <- read.xlsx('base_colors.xlsx')
prismatic::color(base.colors$hex)

# decompose RGB
base.colors[ , c('red', 'green', 'blue')] <-
  base.colors$rgb %>%
  sapply(., FUN = function(x){
    x.split <- x %>% strsplit(.,split = ',') %>% unlist %>% 
      gsub(.,  pattern = "[^0-9.-]", replacement = '')
    return(x.split)
  }, simplify = FALSE
  ) %>% do.call(., what = rbind) %>% `names<-`(NULL) %>% as.numeric

base.colors %>% summary

# quick check if rough color type classif ======================================

col.pos.sample <- sample.int(size = 1, n = dim(my.map.df)[1])

pos.closest.base.color <-
  sqrt((my.map.df$red[col.pos.sample] - base.colors$red) ^ 2 +
         (my.map.df$green[col.pos.sample] - base.colors$green) ^ 2 +
         (my.map.df$blue[col.pos.sample] - base.colors$blue) ^ 2) %>% which.min() # %>% `%in%`(c(11:14))

prismatic::color(prismatic::color(rgb(r = my.map.df$red[col.pos.sample],              #Specify Bands
                                      g = my.map.df$green[col.pos.sample],
                                      b = my.map.df$blue[col.pos.sample],
                                      maxColorValue = 255)))

prismatic::color(base.colors$hex[pos.closest.base.color])



# make loop 1 ====================================================================

kinda.blue <- rep(NA, dim(my.map.df)[1])
for(i in 1:dim(my.map.df)[1]){
  kinda.blue[i] <- sqrt((my.map.df$red[i] - all.shades$red) ^ 2 +
                          (my.map.df$green[i] - all.shades$green) ^ 2 +
                          (my.map.df$blue[i] - all.shades$blue) ^ 2) %>% which.min() %>% `%in%`(c(11:14))
  #print(i)
}

kinda.blue %>% table

# make loop 2 m more colors  ====================================================

all.shades <- read.xlsx('blue.shades.xlsx')
prismatic::color(all.shades$hex)

# decompose RGB
all.shades[ , c('red', 'green', 'blue')] <-
  all.shades$rgb %>%
  sapply(., FUN = function(x){
    x.split <- x %>% strsplit(.,split = ',') %>% unlist %>% 
      gsub(.,  pattern = "[^0-9.-]", replacement = '')
    return(x.split)
  }, simplify = FALSE
  ) %>% do.call(., what = rbind) %>% `names<-`(NULL) %>% as.numeric
blues.shades <- all.shades$shade.type %>% grepl(., pattern = 'blue') %>% which

kinda.blue <- rep(NA, dim(my.map.df)[1])
for(i in 1:dim(my.map.df)[1]){
  kinda.blue[i] <- sqrt((my.map.df$red[i] - all.shades$red) ^ 2 +
                          (my.map.df$green[i] - all.shades$green) ^ 2 +
                          (my.map.df$blue[i] - all.shades$blue) ^ 2) %>% which.min() %>% `%in%`(blues.shades)
  #print(i)
}

kinda.blue %>% table

ggplot(data = my.map.df[kinda.blue, ], aes(x = x, y = y)) + # plot partial map
  geom_raster(
    fill = rgb(r = my.map.df$Red[kinda.blue],
               g = my.map.df$Green[kinda.blue],
               b = my.map.df$Blue[kinda.blue],
               maxColorValue = 255),
    show.legend = FALSE) +
  scale_fill_identity() + 
  ggtitle("Maeva") +
  theme_minimal()


# bed.raster <- rasterFromXYZ(my.map.df[kinda.blue, ])
# plotRGB(my.map[kinda.blue %>% which, ])
# 
# beds.shp <- 
#   rasterToPolygons(my.map %>% raster)

beds.spdf <-
  SpatialPointsDataFrame(coords = cbind(lat = my.map.df$x[kinda.blue], long = my.map.df$y[kinda.blue]), 
                         data = my.map.df[kinda.blue, ],
                         proj4string = CRS("+proj=longlat +datum=WGS84"))

beds.spdf$cluster.lev1 <- NA
n.breaks <- beds.spdf %>% dim %>% `[`(1) %>% `/`(10000) %>% ceiling

clustering.dist <- 100
for(b in 1:n.breaks){
  
  delta.cluster <- ifelse(b == 1, 0, delta.cluster + max(chc.d))
  
  xy <- beds.spdf[(1 + 10000 * (b - 1)) : min(c(10000 * b, beds.spdf %>% dim %>% `[`(1))), ]
  
  chc <- hclust(dist(data.frame(rownames = rownames(xy@data), x = coordinates(xy)[ ,1],
                                y = coordinates(xy)[,2])), method = "complete")
  
  # Distance with a 40m threshold  
  chc.d <- cutree(chc, h = clustering.dist) 
  
  # Join results to meuse sp points
  beds.spdf$cluster.lev1[(1 + 10000 * (b - 1)) : min(c(10000 * b, beds.spdf %>% dim %>% `[`(1)))] <- chc.d + delta.cluster
  
}

poly.ids <- 
beds.spdf$cluster.lev1 %>% table %>% {names(.[. >= 3])}

beds.poly.1 <-
  beds.spdf[beds.spdf$cluster.lev1 %in% poly.ids, ] %>% sf::st_as_sf(., coords = c(x,y)) %>% 
  dplyr::group_by(beds.spdf@data$cluster.lev1[beds.spdf$cluster.lev1 %in% poly.ids]) %>% 
  dplyr::summarise() %>%
  sf::st_cast("POLYGON")

beds.poly.1 %>% dim

ggplot() +
  geom_sf(data = beds.poly.1, fill = 'blue')
