rm(list = ls())

require(magrittr)
require(ggplot2)
require(ggmap)
require(raster)
require(dplyr)
require(data.table)
require(loon)

wd <- 'C:/Users/gbal/Desktop/maeva' %T>% setwd

dir()

my.map <- 
  #raster('geoetel.tif') %>% rectify()
  #raster::brick(x="geoetel.tif")
  terra::rast('geoetel.tif') %>% 
  terra::rectify()
#stack('geoetel.tif') %>% terra::rectify()
#plotRGB(my.map)


# make as df fro use with ggplot 
my.map.df <- 
  my.map %>% as.data.frame(., xy = TRUE)

# some work on colours
my.map.df %<>% 
  mutate(color.code = rgb(red = round(my.map.df$geoetel_1) %>% as.integer(), 
                          green = round(my.map.df$geoetel_2 %>% as.integer()), 
                          blue = round(my.map.df$geoetel_3) %>% as.integer(), maxColorValue = 255)) %>% 
  rename(Red = geoetel_1,   #Rename bands
         Green = geoetel_2,
         Blue = geoetel_3) %>% 
  filter(Red != 0)
my.map.df$color.code %>% table() %>% table()

#check a few colors
col.pos.sample <- sample.int(size = 200, n = dim(my.map.df)[1])
prismatic::color(rgb(r = my.map.df$Red[col.pos.sample],              #Specify Bands
                     g = my.map.df$Green[col.pos.sample],
                     b = my.map.df$Blue[col.pos.sample],
                     maxColorValue = 255))

# figure ggplot ==================================

kept <- my.map.df %>% dim %>% `[`(1) %>% `/`(10) %>% round
ggplot(data = my.map.df[1:kept, ], aes(x = x, y = y)) + # plot partial map
  geom_raster(
    fill = rgb(r = my.map.df$Red[1:kept],
               g = my.map.df$Green[1:kept],
               b = my.map.df$Blue[1:kept],
               maxColorValue = 255),
    show.legend = FALSE) +
  scale_fill_identity() + 
  ggtitle("Maeva") +
  theme_minimal()

# try keep blue only =============================

#colors.list <- my.map.df$color.code %>% unique %>% sort
colors.list <- my.map.df$color.code %>% table %>% sort
colors.list %>% length

# check color names assignment works
colors.list %>% names %>% `[`(sample.int(size = 200, n = length(colors.list))) %>% 
  l_colorName()

install.packages('pryr')
require('pryr')
object_size(my.map.df)

my.color.names <- 
  colors.list %>% names %>% l_colorName()

# to keep <- 
my.color.names %>% `[`(grep(., pattern = 'blue|Blue|turquoise|Turquoise|cyan|cyan|Navy|Navy|azure|Azure|aqua|Aqua|marine|Marine|sea|Sea'))

my.map.dt <- my.map.df %>% data.table::as.data.table(.)
my.map.dt
object_size(my.map.dt)

my.map.df$color.name <- NA
for(i in 1:dim(my.map.df)[1]){
  my.map.df$color.name[i] <-  
    my.map.df$color.code[i] %>% l_colorName()
}

#