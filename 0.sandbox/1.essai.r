rm(list = ls())

require(magrittr)
require(prismatic)
require(dplyr)

wd <- 'C:/Users/gbal/Desktop/maeva' %T>% setwd


img <- stack('montagne.tif')
df <- as.data.frame(img, xy = TRUE)

head(df)

df <- df %>% rename(Red = montagne_1,   #Rename bands
                    Green = montagne_2,
                    Blue = montagne_3)

df <- df %>% filter(Red != 0)
attach(df)

prismatic::color(rgb(r = df$Red,              #Specify Bands
                     g = df$Green,
                     b = df$Blue,
                     maxColorValue = 255)[1:200]) #subsample

df %>% sapply(., class)
df %>% summary()

ggplot(data = df, aes(x = x, y = y))+                   #plot map
  geom_raster(fill = rgb(r = Red,
                         g = Green,
                         b = Blue,
                         maxColorValue = 255),
              show.legend = FALSE) +
  scale_fill_identity() + 
  ggtitle("Plot .tif rgb") +
  theme_minimal()
