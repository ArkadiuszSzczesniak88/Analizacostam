## -----------------------------------------------------------------------------------------------------------
library(ggmice)
library(ggplot2)
library(mice)
library(glmnet)
library(mitml)


## -----------------------------------------------------------------------------------------------------------
dane_sell <- read.csv("apartments_pl_2024_06.csv")
dane_rent <- read.csv("apartments_rent_pl_2024_06.csv")

dane1 <- data.frame(dane_sell$buildYear, dane_sell$centreDistance)
dane2 <- data.frame(dane_rent$buildYear, dane_rent$centreDistance)


## -----------------------------------------------------------------------------------------------------------
plot_miss(dane1)
plot_pattern(dane1)

plot_miss(dane2)
plot_pattern(dane2)


## -----------------------------------------------------------------------------------------------------------
ggmice(dane1, aes(x = dane_sell.buildYear, y = dane_sell.centreDistance)) +
  geom_point(size = 2) +
  labs(title = "Odległość od centrum, a rok budowy - wartości obeserwowane i brakujące")

set.seed(2024)
imp <- mice(dane1, m = 5, maxit = 10, printFlag = FALSE)
plot_trace(imp, trend = TRUE)
ggmice(imp, aes(x = dane_sell.centreDistance, y = dane_sell.buildYear)) + geom_point()
ggmice(imp, aes(x = dane_sell.buildYear)) + geom_density()

ggmice(dane2, aes(x = dane_rent.buildYear, y = dane_rent.centreDistance)) +
  geom_point(size = 2) +
  labs(title = "Odległość od centrum, a rok budowy - wartości obeserwowane i brakujące")

set.seed(2024)
imp2 <- mice(dane2, m = 5, maxit = 10, printFlag = FALSE)
plot_trace(imp2, trend = TRUE)
ggmice(imp2, aes(x = dane_rent.centreDistance, y = dane_rent.buildYear)) + geom_point()
ggmice(imp2, aes(x = dane_rent.buildYear)) + geom_density()

