#bricolage car ca ne marchait pas ====================

# my.map.df %<>%  
#   mutate(Red = Red %>% round %>% as.integer(),
#          Green = Green %>% round %>% as.integer(),
#          Blue = Blue %>% round %>% as.integer())

# rgb(r = my.map.df$Red,
#     g = my.map.df$Green,
#     b = my.map.df$Blue,
#     maxColorValue = 255) %>% is.na %>% any

# my.map.df %>% sapply(., class)
# my.map.df %>% summary()
# my.map.df %>% dim
# paste(my.map.df$x, my.map.df$y, sep = '@') %>% unique %>% length

# # parallel loop
# require(snowfall)
# n_cores <- 4
# sfInit(parallel = TRUE, cpus = n_cores)
# sfLibrary('loon')
# outSnow <- sfSapply(
#   colors.list,
#   function(x){
#     x %>% l_colorName()
#   }
# ) 
# sfStop()


# very heavy on memory
# blue.lines <- 
#   my.map.df %>% 
#   apply(., 1, function(x){
#     x[c('Red', 'Green', 'Blue')] %>% which.max() %>% `==`(3) %>% `names<-`(NULL)
#   }) %>% c %>% which
# blue.lines %>% length

# not conclusive
# install.packages("simplecolors")
# require(simplecolors)
# sc_blue(100)
# ?sc_blue
