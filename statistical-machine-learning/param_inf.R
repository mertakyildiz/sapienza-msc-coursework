data("quakes"); ?quakes
View(quakes)
x <- quakes$mag # magnitude

hist(x, prob = T, col = "pink",
     border = "white", main = "Earthquakes off Fiji: Magnitude",
     xlab = "Richter magnitude")
lines(density(x), col = "orchid",
      lty = 3, lwd = 6)
rug(x)
box()

# Gamma and Lognormal fits (+ SE)
library(MASS); ?fitdistr
gfit <- fitdistr(x, "gamma")
gfit
lfit <- fitdistr(x, "lognormal")
lfit
names(gfit); names(lfit)

gfit$estimate
lfit$estimate

# Add fit
curve(dgamma(x, shape = gfit$estimate["shape"],
             gfit$estimate["rate"]), lwd = 5, col = "palevioletred3", add = T)
curve(dlnorm(x, meanlog = lfit$estimate["meanlog"],
             lfit$estimate["sdlog"]), lwd = 5, col = "palevioletred4", add = T)
legend("topright", legend = c("Kernel density", "Gamma fit", "LogNormal fit"),
       col = c("orchid", "palevioletred3", "palevioletred4"), 
       lty = c(3, 1, 1),                                     
       lwd = c(6, 5, 5),                                     
       bty = "n")


# ecdf
plot(ecdf(quakes$mag), main="ECDF of Earthquake Magnitudes")

