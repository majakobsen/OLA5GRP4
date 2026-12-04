# ===========================
# Opgave 1.1 - Afstandssensor
# ===========================

afstand <- read.csv(
  "https://raw.githubusercontent.com/majakobsen/OLA5GRP4/refs/heads/main/distance%20(8).csv"
)

afstand <- afstand |>
  mutate(
    # Saml dato og tid
    tidspunkt = as.POSIXct(
      paste(date, time),
      format = "%Y-%m-%d %H:%M:%OS",
      tz = "Europe/Copenhagen"
    )
  ) |>
  arrange(tidspunkt) |>
  # Fjern ugyldige målinger og målinger på 115 cm eller mere
  filter(
    !is.na(tidspunkt),
    !is.na(distance_cm),
    distance_cm < 115
  ) |>
  mutate(
    # Beregn tiden siden den foregående måling
    pause_sekunder = as.numeric(
      difftime(tidspunkt, lag(tidspunkt), units = "secs")
    ),
    
    # Start en ny linje efter pauser på mere end 5 sekunder
    gruppe = cumsum(
      row_number() == 1 |
        coalesce(pause_sekunder > 5, FALSE)
    ),
    
    # Find overgange fra mindst 100 cm til under 100 cm
    under_100 = distance_cm < 100,
    passage = under_100 & !lag(under_100, default = FALSE)
  )

personer <- afstand |>
  filter(passage) |>
  mutate(
    sekunder_siden_sidste = as.numeric(
      difftime(tidspunkt, lag(tidspunkt), units = "secs")
    )
  ) |>
  # Fjern registreringer mindre end 0,3 sekunder efter den forrige
  filter(
    is.na(sekunder_siden_sidste) |
      sekunder_siden_sidste >= 0.3
  ) |>
  mutate(nummer = row_number())

antal_personer <- personer |>
  summarise(antal = n()) |>
  pull(antal)

print(antal_personer)

# Graf over afstand
ggplot(
  afstand,
  aes(x = tidspunkt, y = distance_cm, group = gruppe)
) +
  geom_line(colour = "#2463A0", linewidth = 1) +
  geom_point(colour = "#2463A0", size = 1.5) +
  geom_hline(
    yintercept = 100,
    colour = "red",
    linetype = "dashed"
  ) +
  geom_text(
    data = personer,
    aes(
      y = max(afstand$distance_cm, na.rm = TRUE) + 5,
      label = nummer
    ),
    fontface = "bold",
    size = 5
  ) +
  labs(
    title = "Hvor tæt er noget på måleren?",
    subtitle = paste(
      "Antal registrerede passager:",
      antal_personer
    ),
    x = "Tidspunkt",
    y = "Afstand fra måleren (cm)",
    caption = "Rød linje: 100 cm. Kilde: HC-SR04"
  ) +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  theme_minimal(base_size = 14)


