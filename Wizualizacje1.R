# - miasta oraz ilość mieszkań  - wykres kolumnowy, fajnie byłoby zrobić mapę
# - cena wg miast - wykres kolumnowy, wartością ceny może być średnia
# - cena za metr wg miast - wykres kolumnowy, trzeba będzie zrobić zmienną "cena za metr"
# - zależność między ceną a rokiem budowy - korelacja a potem wykres
# - zależność między metrażem a rokiem budowy - jak wyżej
# - ile jest ofert, które mają wszystko (parking, balkon, winda, schowek, ochrona) - wykres kolumnowy poziomy
# - dystans do cetrum a liczba punktów zainteresowania - korelacja 

library(dplyr)
library(ggplot2)
library(scales)

# dane_sell
liczba_mieszkan_sell <- dane_sell |>
  count(city, name = "liczba_mieszkan") |>
  arrange(desc(liczba_mieszkan))

ggplot(liczba_mieszkan_sell,
       aes(x = reorder(city, liczba_mieszkan),
           y = liczba_mieszkan)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = liczba_mieszkan),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  labs(
    title = "Liczba mieszkań na sprzedaż według miasta",
    x = "Miasto",
    y = "Liczba mieszkań"
  ) +
  theme_minimal()

# Średnia cena mieszkania na sprzedaż wg miasta
średnia_sell <- dane_sell |>
  mutate(price = as.numeric(price)) |>
  group_by(city) |>
  summarise(średnia_cena = mean(price, na.rm = TRUE)) |>
  arrange(desc(średnia_cena))

ggplot(średnia_sell,
       aes(x = reorder(city, średnia_cena),
           y = średnia_cena)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = comma(round(średnia_cena))),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Średnia cena mieszkania na sprzedaż wg miasta",
    x = "Miasto",
    y = "Średnia cena"
  ) +
  theme_minimal()

# Dodanie zmiennej cena za metr
dane_sell <- dane_sell |>
  mutate(
    cena_za_metr = as.numeric(price) / as.numeric(squareMeters)
  )

# Średnia cena za metr na sprzedaż wg miasta
cena_metr_sell <- dane_sell |>
  group_by(city) |>
  summarise(srednia_cena_za_metr = mean(cena_za_metr, na.rm = TRUE)) |>
  arrange(desc(srednia_cena_za_metr))

ggplot(cena_metr_sell,
       aes(x = reorder(city, srednia_cena_za_metr),
           y = srednia_cena_za_metr)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = comma(round(srednia_cena_za_metr))),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  scale_y_continuous(labels = comma,
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Średnia cena za metr mieszkania na sprzedaż wg miasta",
    x = "Miasto",
    y = "Cena za m²"
  ) +
  theme_minimal()
