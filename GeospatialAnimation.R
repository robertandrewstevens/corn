# http://www.maths.lancs.ac.uk/~rowlings/Teaching/UseR2012/crime.html (dead link)

setwd("C:\\Users\\rs62172\\Documents\\Data\\Languages\\R\\Geospatial\\")

allCrime = read.csv("allCrime.csv", as.is = TRUE)
head(allCrime[, 1:5])


neighbourhoods = spTransform(readOGR(Datadir, "neighbourhoods"), CRS(proj4string(streetCrime)))

plot(neighbourhoods)
plot(streetCrime, add = TRUE)
title("Neighbourhood polygons")


# To plot maps of criminal damage and arson over time, we'll reformat the data into a matrix of neighbourhood
# by month and attach it to the neighbourhood map data object. 
# We have to do some work with the months to get them into something that can be used in a formula for the 
# spplot function. We'll just plot the first four months. 

library("reshape2")

criminalDamage = dcast(allCrime, Neighbourhood ~ Month, value.var = "Criminal.damage.and.Arson")

months = names(criminalDamage)[-1]
names(criminalDamage)[-1] = format(as.Date(sprintf("%s-01", months)), "%b.%Y")

criminalDamage = criminalDamage[match(neighbourhoods$ID, criminalDamage$Neighbourhood), ]
neighbourhoods@data = cbind(neighbourhoods@data, criminalDamage)
names(neighbourhoods) <- make.names(names(neighbourhoods))
sp.theme(set = TRUE, regions = list(col = colours2, lwd = 2))
spplot(neighbourhoods, c("Sep.2011", "Oct.2011", "Nov.2011", "Dec.2011"), main = "Criminal Damage")



# The animation package provides functions for creating frame-based animations. 
# All you need to do is write the code that produces a plot as each frame of the animation. 

library("animation")
months = names(criminalDamage)[-1]
ani.options(verbose = FALSE, outdir = getwd())
saveHTML({
  ani.options(interval = 0.5, verbose = FALSE)
  for (month in months) {
    sp.theme(set = TRUE, regions = list(col = colours2, lwd = 2))
    print(spplot(neighbourhoods, month, at = seq(0, 55, len = 20), main = month))
    ani.pause()
  }
}, img.name = "crime_ani", single.opts = "'utf8': false", autoplay = FALSE, interval = 0.5, imgdir = "crime_dir",
         htmlfile = "crimeAni.html", ani.height = 400, ani.width = 600, title = "Crime animation")
