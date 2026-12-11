# CombineV1.R
# R script to analyze combine data from Professor Al Hansen
# by Robert A. Stevens, 02/21/14

library(ggplot2) # Required for plot routines
library(maps)    # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr)    # Required for sorting dataframe to make sure in the correct order
library(ggmap)
library(rpart)
library(rpart.plot)
library(rattle)

###############################################################

# http://ryouready.wordpress.com/2009/02/17/r-good-practice-adding-footnotes-to-graphics/
# R: Good practice - adding footnotes to graphics

# basic information at the beginning of each script
sourceText <- "Source: 'Modeling and Analysis of Row Crop Harvesting Patterns by Combines' by Hansen et al."
scriptName <- "Script: Combine.R"
author <- "RAStevens"
footnote <- paste(sourceText, scriptName, format(Sys.time(), "%d %b %Y"), author, sep=" / ")

# default footnote is today's date, cex = 0.7 (size) and color is a kind of grey

makeFootnote <- function(footnoteText = format(Sys.time(), "%d %b %Y"), size= 0.7, color = grey(0.5)) {
  require(grid)
  pushViewport(viewport())
  grid.text(label= footnoteText ,
            x = unit(1,"npc") - unit(2, "mm"),
            y = unit(2, "mm"),
            just = c("right", "bottom"),
            gp = gpar(cex = size, col = color))
  popViewport()
}

makeFootnote(footnote)

## Example ##
#plot(1:10)
#makeFootnote(footnote)

###############################################################


setwd("C:\\Users\\rs62172\\Documents\\Corn\\") # user specific - need to edit to run

filename <- "Corn-harvesting-CAN.csv"
filedata <- read.csv(filename, header = TRUE, as.is = TRUE)

str(filedata)
names(filedata)

# 12013 obs. of  19 variables:
#  1. LONGITUDE
#  2. LATITUDE
#  3. Easting
#  4. Northing
#  5. TIME
#  6. STATUS
#  7. DRY_YIELD
#  8. DAYOFMONTH
#  9. HOUR
# 10. MINUTE
# 11. SECOND
# 12. SPEED
# 13. TORQUE
# 14. ENG_SPD
# 15. CURVE
# 16. FUEL
# 17. FUEL_KG.HR
# 18. GRD_SPD
# 19. MPH

# Plot each individual GPS/CAN channel
plotMtgVar <- function(MTGdata) {
  # Go through all columns and plot their data
  for (i in 1:length(MTGdata)) {
    png(paste(filename, "-Plot-", i, "-", names(MTGdata[i]), ".png", sep=""), width = 1024, height = 768)
    plot(MTGdata[, i], xlab = "", ylab = names(MTGdata[i]), 
           main = paste(filename, " : ", names(MTGdata[i]), sep=""), type = "l")
    print(paste("plot ", names(MTGdata[i]), ": ok"))
    makeFootnote(footnote)
    dev.off()
  }
}

plotMtgVar(filedata) # plot each individual GPS/CAN channel

# Plot overall path to check
plotMtgPath <- function(MTGdata) {
  # plot path with color code based on Ground Speed
  png(paste(filename, ".png", sep=""), width=1024, height=768)
  p <- qplot(LONGITUDE, LATITUDE, data=MTGdata, geom="point", color=GRD_SPD, size=I(2)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') + 
        coord_map() +
        labs(title = paste(filename)) +
        scale_colour_gradientn(colours = rainbow(7))
  print(p)
  makeFootnote(footnote)
  dev.off()
}

plotMtgPath(filedata) # plot path


# repeat for Combine 2

filename <- "Corn-Harvest-2-CAN.csv"
filedata <- read.csv(filename, header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

# 11824 obs. of  18 variables
# Combine 1 had 12013 obs. of 19 variables (Easting and Northing, but not TIMELAPSE):
#  1. LONGITUDE
#  2. LATITUDE
#  3. TIME
#  4. STATUS
#  5. DRY_YIELD
#  6. DAYOFMONTH
#  7. HOUR
#  8. MINUTE
#  9. SECOND
# 10. SPEED
# 11. TIMELAPSE - New!
# 12. TORQUE
# 13. ENG_SPD
# 14. CURVE
# 15. FUEL
# 16. FUEL_KG.HR
# 17. GRD_SPD
# 18. MPH

plotMtgVar(filedata) # plot each individual GPS/CAN channel
plotMtgPath(filedata) # plot path
# Removed 305 rows containing missing values (geom_point).
11824 - 11519
# 11824 obs, but CSV had 11519 rows, difference = 305 - must have read blank rows
# delete them and try again

filename <- "Corn-Harvest-2-CAN.csv"
filedata <- read.csv(filename, header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

plotMtgVar(filedata) # plot each individual GPS/CAN channel
plotMtgPath(filedata) # plot path

# Al said Combine 2 is backwards - rows in reverse order (check the times)

head(filedata[,c(3, 6:9)])
filedata <- arrange(filedata, DAYOFMONTH, HOUR, MINUTE, SECOND) # put in the right time order
head(filedata[,c(3, 6:9)])

plotMtgVar(filedata) # plot each individual GPS/CAN channel
plotMtgPath(filedata) # plot path

filename <- "Corn-harvesting-CAN.csv"
Combine1 <- read.csv(filename, header=TRUE, as.is = TRUE)
filename <- "Corn-Harvest-2-CAN.csv"
Combine2 <- read.csv(filename, header=TRUE, as.is = TRUE)
Combine2 <- arrange(Combine2, DAYOFMONTH, HOUR, MINUTE, SECOND) # put in the right time order

Combine1 <- Combine1[ , -c(3:4)] # remove Easting and Northing
dim(Combine1)
names(Combine1)
Combine2 <- Combine2[ , -c(11)] # remove TIMELAPSE
dim(Combine2)
names(Combine2)

Combine1$Combine <- 1
Combine2$Combine <- 2

Combine12 <- rbind(Combine1, Combine2)
names(Combine12)
dim(Combine12)

mapLon <- median(Combine12$LONGITUDE)
mapLat <- median(Combine12$LATITUDE)

revgeocode(c(mapLon, mapLat))

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 10"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 10, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 11"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 11, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 12"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 12, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 13"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 13, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 14"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 15"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 15, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 16"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 16, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Combine 1 and Combine 2 Paths using ggmap with zoom = 17"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 17, maptype = 'hybrid')
ggmap(map) + 
  geom_path(data = Combine12, aes(x = LONGITUDE, y = LATITUDE, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

# Plot overall path to check - with color variable as an input
Combine12$Combine <- as.factor(Combine12$Combine)
plotTitle <- "Combine 1 and Combine 2 Paths"
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = Combine, size=I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with CURVE (unloading auger:  1 = off, 2 = engaged)"
Combine12$CURVE <- as.factor(Combine12$CURVE)
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = CURVE, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine)
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with STATUS (head position:  1 = down, 0 = up)"
Combine12$STATUS <- as.factor(Combine12$STATUS)
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = STATUS, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine)
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with Dry Yield (bushels/acre)"
qplot(LONGITUDE, LATITUDE, data=Combine12, geom="point", color=DRY_YIELD, size=I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine) +
  scale_colour_gradientn(colours = rainbow(7))
makeFootnote(footnote)

plotTitle <- "Dry Yield Histograms (Combine 1 = Red, Combine 2 = Blue)"
ggplot(Combine12, aes(x = DRY_YIELD)) + 
  geom_histogram(data=subset(Combine12, Combine == 1), fill = "red", alpha = 0.2) +
  geom_histogram(data=subset(Combine12, Combine == 2), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle), x = "Dry Yield (bushels/acre)") + 
  theme_bw()
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with Engine Speed (rpm)"
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = ENG_SPD, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine) +
  scale_colour_gradientn(colours = rainbow(7))
makeFootnote(footnote)

plotTitle <- "Engine Speed Histograms (Combine 1 = Red, Combine 2 = Blue)"
ggplot(Combine12, aes(x=ENG_SPD)) + 
  geom_histogram(data=subset(Combine12, Combine == 1), fill = "red", alpha = 0.2) +
  geom_histogram(data=subset(Combine12, Combine == 2), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle), x = "Engine Speed (rpm)") + 
  theme_bw() +
  xlim(2100, 2500)
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with TORQUE (% of torque at rated)"
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = TORQUE, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine) +
  scale_colour_gradientn(colours = rainbow(7))
makeFootnote(footnote)

plotTitle <- "TORQUE Histograms (Combine 1 = Red, Combine 2 = Blue)"
ggplot(Combine12, aes(x = TORQUE)) + 
  geom_histogram(data=subset(Combine12, Combine == 1), fill = "red", alpha = 0.2) +
  geom_histogram(data=subset(Combine12, Combine == 2), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle), x = "TORQUE (% of torque at rated)") + 
  theme_bw()
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with Ground Speed (mph)"
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = MPH, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine) +
  scale_colour_gradientn(colours = rainbow(7))
makeFootnote(footnote)

plotTitle <- "Ground Speed Histograms (Combine 1 = Red, Combine 2 = Blue)"
ggplot(Combine12, aes(x=MPH)) + 
  geom_histogram(data=subset(Combine12, Combine == 1), fill = "red", alpha = 0.2) +
  geom_histogram(data=subset(Combine12, Combine == 2), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle), x = "Ground Speed (mph)") + 
  theme_bw()
makeFootnote(footnote)

plotTitle <- "Harvest Pattern for Combines 1 and 2 with Fuel Rate (kg/hour)"
qplot(LONGITUDE, LATITUDE, data = Combine12, geom = "point", color = FUEL_KG.HR, size = I(2)) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  labs(title = paste(plotTitle)) +
  facet_grid(. ~ Combine) +
  scale_colour_gradientn(colours = rainbow(7))
makeFootnote(footnote)

plotTitle <- "Fuel Rate Histograms (Combine 1 = Red, Combine 2 = Blue)"
ggplot(Combine12, aes(x = FUEL_KG.HR)) + 
  geom_histogram(data = subset(Combine12, Combine == 1), fill = "red", alpha = 0.2) +
  geom_histogram(data = subset(Combine12, Combine == 2), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle), x = "Fuel Rate (kg/hour)") + 
  theme_bw()
makeFootnote(footnote)

# when done with graphs, try some data mining

FuelRate.rp <- rpart(FUEL_KG.HR ~ STATUS + DRY_YIELD + TORQUE + ENG_SPD + CURVE + MPH + Combine, 
                     data = Combine12, cp = 1e-3)

plotTitle <- "rpart cp for Fuel Rate"
plotcp(FuelRate.rp, main = plotTitle)
makeFootnote(footnote)

#FuelRate.rpp <- prune(FuelRate.rp, cp = 0.015) # no need to prune
#FuelRate.rpp
FuelRate.rp

plotTitle <- "rpart Results for Fuel Rate (kg/hour)"
plot(FuelRate.rp, main = plotTitle)
text(FuelRate.rp, digits=4, cex=0.65)
makeFootnote(footnote)

plotTitle <- "rpart Results for Fuel Rate (kg/hour) using prp"
prp(FuelRate.rp, main = plotTitle)
makeFootnote(footnote)

plotTitle <- "rpart Results for Fuel Rate (kg/hour) using prp Enhanced"
prp(FuelRate.rp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", branch.lty = 3, 
    main = plotTitle)
makeFootnote(footnote)

plotTitle <- "ENG_SPD versus TORQUE by CURVE (unloading auger:  1 = off, 2 = engaged)"
qplot(ENG_SPD, TORQUE, data = Combine12, color = FUEL_KG.HR, alpha = I(1/4), size = I(4)) + 
  facet_grid(. ~ CURVE) +
  labs(title = paste(plotTitle)) +
  scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()
makeFootnote(footnote)

plotTitle <- "ENG_SPD versus TORQUE by CURVE (columns) and Combine (rows)"
qplot(ENG_SPD, TORQUE, data = Combine12, color = FUEL_KG.HR, alpha = I(1/4), size = I(4)) + 
  facet_grid(Combine ~ CURVE) +
  labs(title = paste(plotTitle)) +
  scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()
makeFootnote(footnote)


rm(list = ls()) # optional - remove objects to save space