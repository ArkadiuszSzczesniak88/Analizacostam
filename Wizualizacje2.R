library(dplyr)
library(ggplot2)
library(scales)

# dane_rent
liczba_mieszkan_rent <- dane_rent |>
  count(city, name = "liczba_mieszkan") |>
  arrange(desc(liczba_mieszkan))

ggplot(liczba_mieszkan_rent,
       aes(x = reorder(city, liczba_mieszkan),
           y = liczba_mieszkan)) +
  geom_col(fill = "darkorange") +
  geom_text(aes(label = liczba_mieszkan),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  labs(
    title = "Liczba mieszkań na wynajem według miasta",
    x = "Miasto",
    y = "Liczba mieszkań"
  ) +
  theme_minimal()

# Średnia cena wynajmu mieszkania wg miasta
średnia_rent <- dane_rent |>
  mutate(price = as.numeric(price)) |>
  group_by(city) |>
  summarise(średnia_cena = mean(price, na.rm = TRUE)) |>
  arrange(desc(średnia_cena))

ggplot(średnia_rent,
       aes(x = reorder(city, średnia_cena),
           y = średnia_cena)) +
  geom_col(fill = "darkorange") +
  geom_text(aes(label = comma(round(średnia_cena))),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Średnia cena wynajmu mieszkania wg miasta",
    x = "Miasto",
    y = "Średnia cena"
  ) +
  theme_minimal()

# Dodanie zmiennej cena za metr
dane_rent <- dane_rent |>
  mutate(
    cena_za_metr = as.numeric(price) / as.numeric(squareMeters)
  )

# Średnia cena za metr wynajmu wg miasta
cena_metr_rent <- dane_rent |>
  group_by(city) |>
  summarise(srednia_cena_za_metr = mean(cena_za_metr, na.rm = TRUE)) |>
  arrange(desc(srednia_cena_za_metr))

ggplot(cena_metr_rent,
       aes(x = reorder(city, srednia_cena_za_metr),
           y = srednia_cena_za_metr)) +
  geom_col(fill = "darkorange") +
  geom_text(aes(label = comma(round(srednia_cena_za_metr))),
            hjust = -0.1,
            size = 3) +
  coord_flip() +
  scale_y_continuous(labels = comma,
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Średnia cena za metr mieszkania na wynajem wg miasta",
    x = "Miasto",
    y = "Cena za m²"
  ) +
  theme_minimal()