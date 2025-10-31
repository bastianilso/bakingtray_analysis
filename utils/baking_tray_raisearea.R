library(sf)# sf is meant to replace sp
baking_tray_raisearea <- function(datas, bun_raise) {
  
#bun_raise = 0.28 # buns are 6.8cm size so use approximately double size as raising potential.
# 0.28 = 100/6.8 * 2
# 0.14 = 100/6.8
Bsf <- D %>% filter(!is.na(x), bun_trail %in% c("End")) %>% select(x_bun = x,z_bun = z, measure, personID) %>% st_as_sf(coords = c("x_bun", "z_bun"), crs = NA, remove=T)
Bsf <- st_buffer(Bsf, dist = bun_raise) # buns are 6.8cm size so use approximately double size as raising potential.

#test1 <- Bsf[1,]
#plot_ly(test1)
#test1 = Tsf[1,]
#test2 = Bsf[1,]
#test3 = st_difference(test1,test2)
#test3 %>% st_area()
#test3 = test2 %>% rowwise() %>% mutate(geometry = st_difference(tray_geom,geometry))

Bsf <- Bsf %>% group_by(personID, measure) %>%
  summarize(geometry = st_union(geometry))
#st_polygon(list(matrix(c(-1,1, 0,1, 0,-1, -1,-1, -1,1),ncol=2,byrow=T)))
# Set CRS to NA when you dont use a coordinate reference system (no map)
Tsf <- tibble(x_tray = c(-1,1,1,-1), z_tray = c(1,1,-1,-1)) %>% 
  st_as_sf(coords = c("x_tray", "z_tray"), crs = NA) %>%
  summarize() %>%
  st_convex_hull() %>%
  uncount(34, .id='personID') %>%
  uncount(2, .id='measure') %>%
  mutate(measure = ifelse(measure == 1, "VR", "conventional")) %>%
  st_as_sf()



Bsf = Bsf %>% mutate(bun_geom = geometry) %>% add_column(tray_geom = Tsf$geometry)
Bsf = Bsf %>% rowwise() %>% mutate(geometry = st_difference(tray_geom,bun_geom))

return(Bsf)
}

# Get convex hull area.
#dat <- matrix(stats::rnorm(2000), ncol = 2)
#dat <- as.data.frame(dat)
#dat <- dat %>% filter(V1 < 0 )
#ch <- chull(dat)
#coords <- dat[c(ch, ch[1]), ]  # closed polygon
#po = Polygon(coords)
#Polygon(coords)@area
#plot(dat, pch=19)
#lines(coords, col="red")