install.packages("ggmice")
install.packages("mice")
install.packages("glmnet")
install.packages("mitml")

library(ggmice)
library(ggplot2)
library(mice)
library(glmnet)
library(mitml)

dane_sell <- read.csv("apartments_pl_2024_06.csv")
dane_rent <- read.csv("apartments_rent_pl_2024_06.csv")

dane1 <- data.frame(dane_sell$buildYear, dane_sell$centreDistance)
dane2 <- dane_rent$buildYear

plot_miss(dane1)
plot_pattern(dane1)
# Na podstawie analizy stwierdzamy, że występuje/nie występuje wzorzec.
#najlepszym spodobem do wypełnienia danych jest:
# średnia, wariancja (niezbyt rekomendowane), hotdeck(najbardziej podobny wiersz kiedy nie ma zależności/wzorca), mice (jak jest zależność)
ggmice(dane1, aes(x = dane_sell$buildYear, y = dane_sell$centreDistance)) +
  geom_point(size = 2) +
  labs(title = "coś - wartości obeserwowane i brakujące")

set.seed(2024)
imp <- mice(dane1, m = 5, maxit = 10, printFlag = FALSE)
plot_trace(imp, trend = TRUE)
ggmice(imp, aes(x = dane_sell.centreDistance, y = dane_sell.buildYear)) + geom_point()
ggmice(imp, aes(x = dane_sell.buildYear)) + geom_density()
