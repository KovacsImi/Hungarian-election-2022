#Spatial regression
library(spdep)
library(rgdal)
library(spatialreg)
library(car)
library(data.table)
library(psych)
library(stargazer)
library(olsrr)

library(sf)
library(ggplot2)
library(ggpattern)

#Jaras terkem es regresszio
#setwd("/jarasterkep_3part")
getwd()
setwd("Maps/jarasterkep_BPker")
setwd("C:/Users/imre9/OneDrive - Károli Gáspár Református Egyetem/4. félév/TDK/2022_valasztas_OTDK/Hungarian-election-2022/Maps/jarasterkep_BPker")
jaras <- readOGR(dsn = ".", layer = "jaras")
#sulymatrix
queen.R.nb=poly2nb(jaras)
queen.nb=read.gal("jaras.gal", region.id=jaras$FIRST_JARA)
summary(queen.nb)
queen.listw=nb2listw(queen.nb)
listw1= queen.listw

#sci kikapcs 7 tizedesjegyig
options(scipen=7)
names(jaras)

#Exogen variables
exogen_vars <- data.table(data.frame(jaras[,c("N65_X_ARAN", 
                                              "UNI2",
                                              "POPULATION",
                                              "DOCTOR1000",
                                              "SZJA1000", "GZDSZRV100")]))

#summary(exogen_vars)
vars_reg <- cbind(data.table(data.frame(jaras[,"MGJL_LA"]), exogen_vars))
vars_regExoCent <- cbind(data.table(data.frame(jaras[,"MGJL_LA"]), scale(exogen_vars)))
vars_regAllCent <- cbind(data.table(scale(data.frame(jaras[,"MGJL_LA"])), scale(exogen_vars)))



library(foreign)
adat <- read.spss("Tstar2005_vegső_2.sav", rownames=FALSE, stringsAsFactors=FALSE, tolower=FALSE, to.data.frame = TRUE, reencode="UTF-8")
str(adat)
p@data$NUTS5KSH <- as.character(p@data$NUTS5KSH)

xmerged <- merge(p, adat, by.x = "NUTS5KSH", by.y = "ksh_kod5")

# mnknélkuliek száma: TAAS001
# 18-59 évesek száma: TAAA206
xmerged@data$mnkl_rate <- xmerged@data$TAAS001/xmerged@data$TAAA206

library(tmap)
qtm(xmerged, "mnkl_rate")

## LISA

xmerged2 <- xmerged[!is.na(xmerged@data$mnkl_rate),]
xmerged2 <- jaras22
qtm(xmerged2, "mnkl_rate")


library(gstat)

merged_nbq <- poly2nb(xmerged2)  #queen
merged_nbq_w <- nb2listw(merged_nbq)
moran(xmerged2@data$mnkl_rate, merged_nbq_w, n=length(merged_nbq_w$neighbours), S0=Szero(merged_nbq_w))
moran.test(xmerged2@data$mnkl_rate, merged_nbq_w, randomisation=FALSE)

?localmoran
queen.listw=nb2listw(queen.nb22)
jaras <- jaras22

locm <- localmoran(xmerged2@data$mnkl_rate, merged_nbq_w)  #local moran's I
locm <- localmoran(jaras@data$MGJL_LA, queen.listw, )  #local moran's I
locm <- localmoran_perm(jaras@data$MGJL_LA, queen.listw, nsim = 9999)  #local moran's I


summary(locm)

#plot
#standardizálva:
#xmerged2$smnkl_rate <- scale(xmerged2$mnkl_rate)  #save to a new column
xmerged2 <- jaras
xmerged2$smnkl_rate <- scale(jaras$MGJL_LA)  #save to a new column

# LAG
queen.listw
xmerged2$lag_smnkl_rate <- lag.listw(queen.listw, xmerged2$smnkl_rate)
#xmerged2$lag_smnkl_rate <- lag.listw(merged_nbq_w, xmerged2$smnkl_rate)

summary(xmerged2$smnkl_rate)
summary(xmerged2$lag_smnkl_rate)

plot(x = xmerged2$smnkl_rate, y = xmerged2$lag_smnkl_rate, main = " Moran Scatterplot mnkl_rate")
abline(h = 0, v = 0)
abline(lm(xmerged2$lag_smnkl_rate ~ xmerged2$smnkl_rate), lty = 3, lwd = 4, col = "red")


# identify the moran plot 
xmerged2$quad_sig <- NA
xmerged2@data[(xmerged2$smnkl_rate >= 0 & xmerged2$lag_smnkl_rate >= 0) & (locm[, 5] <= 0.05), "quad_sig"] <- 1
xmerged2@data[(xmerged2$smnkl_rate <= 0 & xmerged2$lag_smnkl_rate <= 0) & (locm[, 5] <= 0.05), "quad_sig"] <- 2
xmerged2@data[(xmerged2$smnkl_rate >= 0 & xmerged2$lag_smnkl_rate <= 0) & (locm[, 5] <= 0.05), "quad_sig"] <- 3
xmerged2@data[(xmerged2$smnkl_rate <= 0 & xmerged2$lag_smnkl_rate >= 0) & (locm[, 5] <= 0.05), "quad_sig"] <- 4
xmerged2@data[(locm[, 5] >  0.05), "quad_sig"] <- 5  # NON-SIGNIFICANT 
#xmerged2@data[(xmerged2$smnkl_rate <= 0 & xmerged2$lag_smnkl_rate >= 0) & (locm[, 5] <= 0.05), "quad_sig"] <- 5  # NON-SIGNIFICANT 


# Cimkék
labels <- c("High-High", "Low-Low", "High-Low", "Low-High", "Not Signif.")
breaks <- seq(1, 5, 1)
# 
np <- findInterval(xmerged2$quad_sig, breaks)

# szinezés


colors <- c("red", "blue", "lightpink", "skyblue2", "white")
plot(xmerged2, col = colors[np])  #
mtext("Local Moran's I", cex = 1.5, side = 3, line = 1)
legend("topleft", legend = labels, fill = colors, bty = "n")

library(sf)
library(ggplot2)
library(ggpattern)

nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)

# here is where the magic happens
ggplot(nc) +
  geom_sf_pattern(aes(pattern=substr(NAME, 1,1)))

jar <- sf::st_read("jaras.shp", quiet = TRUE)

names(jar)

ggplot(jar) +
  geom_sf_pattern(aes(pattern=substr(LISA_CL, 1,1)))

states_map <- map_data(jar$geometry)

map <- data.frame(jar$LISA_CL)

map <- fortify(jar)
#install.packages("broom")
library(broom)
?broom
augment(jar)

ggplot(jar) +
  geom_map_pattern(
    map = map,
        aes(
      pattern_type = state
    ),
    pattern              = 'magick',
    pattern_fill         = 'black',
    pattern_aspect_ratio = 1.75,
    fill                 = 'white',
    colour               = 'black',
  )


?geom_map_pattern


install.packages("magick")
USArrests
state
states_map <- map_data("state")
states_map
crimes

if (require("magick") && require("maps")) {
  
  crimes <- data.frame(state = tolower(rownames(USArrests)), USArrests)
  
  states_map <- map_data("state")
  
  p <- ggplot(crimes, aes(map_id = state)) +
    geom_map_pattern(
      map = states_map,
      aes(
        pattern_type = state
      ),
      pattern              = 'magick',
      pattern_fill         = 'black',
      pattern_aspect_ratio = 1.75,
      fill                 = 'white',
      colour               = 'black',
    ) +
    expand_limits(x = states_map$long, y = states_map$lat) +
    coord_map() +
    theme_bw(18) +
    labs(title = "ggpattern::geom_map_pattern()") + 
    labs(
      title = "ggpattern::geom_map_pattern()",
      subtitle = "pattern = 'magick'"
    ) + 
    scale_pattern_type_discrete(choices = gridpattern::names_magick) +
    theme(legend.position = 'none')
  
  p
  
}
#> Loading required package: maps

?map_data
maps::usa()
map('hungary')
map_data('hungary')
data(countyMapEnv)
map_data(jaras)
jaras$LISA_CL <- as.character(jaras$LISA_CL)

?geom_map_pattern
if (require("magick") && require("maps")) {
  
  jaras2 <- data.frame(jaras)
  
  states_map <- map_data(jaras)
  
  p <- ggplot(jaras2, aes(map_id = POLY_ID)) +
    geom_map_pattern(
      map = states_map,
      aes(
        pattern_type = LISA_CL
      ),
      pattern              = 'magick',
      pattern_fill         = as.factor(LISA_CL),
      pattern_aspect_ratio = 1.75,
      fill                 = 'white',
      colour               = 'black',
    ) +
    expand_limits(x = states_map$long, y = states_map$lat) +
    coord_map() +
    theme_bw(18) +
    labs(title = "ggpattern::geom_map_pattern()") + 
    labs(
      title = "ggpattern::geom_map_pattern()",
      subtitle = "pattern = 'magick'"
    ) + 
    scale_pattern_type_discrete(choices = gridpattern::names_magick) +
    theme(legend.position = 'none')
  
  p
  
}
#> Loading required package: maps

 ggplot(jaras2, aes(map_id = POLY_ID)) +
  geom_map_pattern(
    map = states_map,
    aes(
      pattern_type = POLY_ID
    ),
    pattern              = 'magick',
    pattern_fill         = 'black',
    pattern_aspect_ratio = 1.75,
    fill                 = 'white',
    colour               = 'black',
  )
 
 
 if (require("magick") && require("maps")) {
   
   jaras2 <- data.frame(jaras)
   
   states_map <- map_data(jaras)
   
   p <- ggplot(jaras2, aes(map_id = JARASNEV2)) +
     geom_map_pattern(
       map = states_map,
       aes(
         pattern              = LISA_CL,
         pattern_fill         = LISA_CL,
         fill                 = 'white',
         colour               = 'black',
       ),
     ) +
     expand_limits(x = states_map$long, y = states_map$lat) +
     coord_map() +
     theme_bw(18) +

   
   p
   
 }
 
 
 library(sf)
 library(dplyr)
 library(giscoR)
 library(cartography)
 
 jar <- sf::st_read("jaras.shp", quiet = TRUE)
 
 DE <- gisco_get_countries(country = "Germany", epsg = 3857)
 hatchedLayer(DE, "dot")
 
 ?hatchedLayer
 plot(st_geometry(jar))
 hatchedLayer(jar, "dot")
 hatchedLayer(jar$LISA_CL, "diamond", add = T)
 
 hatchedLayer(
   jar,
   "dot",
   pch = 10,
   density = 0.5,
   cex = 2,
   col = "darkblue",
   add = T
 )
 
 choroLayer(spdf = jaras, df = jaras, var = "MGJL_LA", 
            legend.pos = "bottomright",
            legend.title.txt = var
 )
 
 ?choroLayer()
 
 
 library(maps)
 
 crimes <- data.frame(state = tolower(rownames(USArrests)), USArrests)
 crimesm <- reshape2::melt(crimes, id = 1)
 
 states_map <- map_data("state")
 
 (p <- ggplot(crimes, aes(map_id = state)) +
     geom_map_pattern(
       aes(
         # fill            = Murder,
         pattern_fill    = Murder,
         pattern_spacing = state,
         pattern_density = state,
         pattern_angle   = state,
         pattern         = state
       ),
       fill = 'white',
       colour = 'black',
       map = states_map
     ) +
     expand_limits(x = states_map$long, y = states_map$lat) +
     coord_map() +
     theme_bw() +
     labs(title = "ggpattern::geom_map_pattern()") + 
     scale_pattern_density_discrete(range = c(0.01, 0.3)) + 
     scale_pattern_spacing_discrete(range = c(0.01, 0.05)) + 
     theme(legend.position = 'none'))

 library(maps)
 
 crimes <- data.frame(state = tolower(jaras$POLY_ID), jaras)
 crimesm <- reshape2::melt(crimes, id = 1)
 
 states_map <- map_data("state")
 
 (p <- ggplot(crimes, aes(map_id = state)) +
     geom_map_pattern(
       aes(
         # fill            = Murder,
         pattern_fill    = Murder,
         pattern_spacing = state,
         pattern_density = state,
         pattern_angle   = state,
         pattern         = state
       ),
       fill = 'white',
       colour = 'black',
       map = states_map
     ) +
     expand_limits(x = states_map$long, y = states_map$lat) +
     coord_map() +
     theme_bw() +
     labs(title = "ggpattern::geom_map_pattern()") + 
     scale_pattern_density_discrete(range = c(0.01, 0.3)) + 
     scale_pattern_spacing_discrete(range = c(0.01, 0.05)) + 
     theme(legend.position = 'none')) 
 
 
 (p <- ggplot(mtcars) +
     geom_density_pattern(aes(x=mpg, pattern_fill=as.factor(cyl), pattern = as.factor(cyl)), 
                          fill = 'white',
                          pattern_density = 0.4, 
                          pattern_key_scale_factor = 8/9, 
                          pattern_lwd = 3) +
     theme_bw() +
     labs(title = "ggpattern::geom_density_pattern()") + 
     theme(legend.key.size = unit(1, 'cm')) +
     # theme(legend.position = 'none') +
     coord_fixed(ratio = 100)) 
 