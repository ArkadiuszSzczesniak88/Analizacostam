
library(ggmice)
library(ggplot2)
library(mice)
library(glmnet)
library(mitml)


dane_sell <- read.csv("apartments_pl_2024_06.csv")

dane1 <- data.frame(dane_sell$buildYear, dane_sell$centreDistance)

plot_miss(dane1)
plot_pattern(dane1)

ggmice(dane1, aes(x = dane_sell.buildYear, y = dane_sell.centreDistance)) +
  geom_point(size = 2) +
  labs(title = "Odległość od centrum, a rok budowy - wartości obeserwowane i brakujące")

set.seed(2024)
imp <- mice(dane1, m = 5, maxit = 10, printFlag = FALSE)
plot_trace(imp, trend = TRUE)
ggmice(imp, aes(x = dane_sell.centreDistance, y = dane_sell.buildYear)) + geom_point()
ggmice(imp, aes(x = dane_sell.buildYear)) + geom_density()

dane1_uzupelnione <- complete(imp, 1)
dane_sell$buildYear <- dane1_uzupelnione$dane_sell.buildYear