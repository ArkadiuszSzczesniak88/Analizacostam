
library(ggmice)
library(ggplot2)
library(mice)
library(glmnet)
library(mitml)

dane_rent <- read.csv("apartments_rent_pl_2024_06.csv")

dane2 <- data.frame(dane_rent$buildYear, dane_rent$centreDistance)
plot_miss(dane2)
plot_pattern(dane2)
ggmice(dane2, aes(x = dane_rent.buildYear, y = dane_rent.centreDistance)) +
  geom_point(size = 2) +
  labs(title = "Odległość od centrum, a rok budowy - wartości obeserwowane i brakujące")

set.seed(2024)
imp2 <- mice(dane2, m = 5, maxit = 10, printFlag = FALSE)
plot_trace(imp2, trend = TRUE)
ggmice(imp2, aes(x = dane_rent.centreDistance, y = dane_rent.buildYear)) + geom_point()
ggmice(imp2, aes(x = dane_rent.buildYear)) + geom_density()

dane2_uzupelnione <- complete(imp2, 1)
dane_rent$buildYear <- dane2_uzupelnione$dane_rent.buildYear