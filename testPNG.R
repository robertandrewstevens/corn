# http://stackoverflow.com/questions/10026227/png-function-in-r-fail-to-create-png-file-with-dimension-larger-than-3000x3000
png("a.png", width = 3000, height = 3000)
image(matrix(rnorm(3000*3000), 3000), useRaster = TRUE)
dev.off()