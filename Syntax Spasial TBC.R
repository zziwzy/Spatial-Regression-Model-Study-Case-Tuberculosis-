# Packages
install.packages("maptools", repos = "https://packagemanager.posit.co/cran/2023-10-13")
library(spdep)
library(maptools)
library(readxl)
library(gvlma)
library(car)
library(spatialreg)

# Import Data SHP
mr <- readShapeSpatial("jatim.shp")
names(mr)
View(mr)

# Import Data TBC
data4 = read_excel("tbc fix.xlsx")
names(data4)
y <- data4$y
x1 <- data4$x1
x2 <- data4$x2
x3 <- data4$x3
x4 <- data4$x4
x5 <- data4$x5
x6 <- data4$x6
x7 <- data4$x7
x8 <- data4$x8
x9 <- data4$x9
x10 <- data4$x10
x11 <- data4$x11
data1 <- cbind(y,x1,x3,x4,x5,x6,x7,x8,x9,x10,x11)
View(data1)

# Matriks Pembobot Spasial
plot(mr, main = "Jawa Timur", axes = TRUE)
## bobot queen contiguity 
queen.w <- poly2nb(mr, row.names = mr$KABKOTNO, queen = TRUE)
summary(queen.w)
## standarisasi matrik bobot queen
queen.wl <- nb2listw(queen.w, style = "W")
summary(queen.wl)
## bobot rook contiguity
rook.w <- poly2nb(mr, row.names = mr$NAME, queen = FALSE)
summary(rook.w)
## plot matrik bobot W Queen 
plot(mr, border = "black")
plot.queen <- plot(queen.w, coordinates(mr), add = TRUE, col = "red")

# Regresi Global (OLS)
ols <- lm(y ~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11, data=data4)
summary(ols, correlation = FALSE, Nagelkerke = TRUE, Hausman=TRUE, adj.se=TRUE)

## Pemeriksaan Asumsi
gvmodel <- gvlma(ols) 
summary(gvmodel)

shapiro.test(ols$residuals)
lmtest::bptest(ols)
durbinWatsonTest(ols)
## Multicollinearity
car::vif(ols)

# Regresi Spasial
## Spasial Dependensi
globalmorans <- lm.morantest(ols, listw = queen.wl, 
                             alternative = "two.sided")
globalmorans

## Uji LM
ujilagrange1 <- lm.RStests(ols, listw=queen.wl, test="all")
summary(ujilagrange1)

## Spatial SAR 
lagakb <- lagsarlm(ols, listw=queen.wl, data=mr, type="lag")
summary(lagakb, correlation = FALSE, Nagelkerke = TRUE, Hausman=TRUE, adj.se=TRUE)

## Pemeriksaan Asumsi
bptest.Sarlm(lagakb)
shapiro.test(lagakb$residuals)
durbinWatsonTest(lagakb$residuals)

# Pemilihan model terbaik
AIC(ols)
AIC(lagakb)

