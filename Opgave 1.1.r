# ===========================
# Opgave 1.1 - Afstandssensor
# ===========================

afstand <- read.csv("https://raw.githubusercontent.com/majakobsen/OLA5GRP4/refs/heads/main/distance%20(8).csv")

# Saml dato og tid, og sortér målingerne
afstand$tidspunkt <- as.POSIXct(
  paste(afstand$date, afstand$time),
  format = "%Y-%m-%d %H:%M:%OS",
  tz = "Europe/Copenhagen"
)

afstand <- afstand[order(afstand$tidspunkt), ]

#Fjern outlier målinger, som er over 115 cm væk som er vores væg
afstand <- afstand |> filter(distance_cm < 115)

# Undgå linjer hen over pauser på mere end 5 sekunder
afstand$gruppe <- cumsum(c(
  TRUE,
  diff(as.numeric(afstand$tidspunkt)) > 5
))

# Find de steder, hvor afstanden falder under 100 cm
start <- which(diff(c(FALSE, afstand$distance_cm < 100)) == 1)

personer <- afstand[start, ]

# Fjern registreringer mindre end 0,3 sekunder efter den forrige.
# Vi oplvede at en svigende arm kunne registere 2 personer
if (nrow(personer) > 0) {
  personer <- personer[
    c(TRUE, diff(as.numeric(personer$tidspunkt)) >= 0.3),
  ]
}

personer$nummer <- seq_len(nrow(personer))
antal_personer <- nrow(personer)

print(antal_personer)

# Graf over afstand
ggplot(afstand, aes(tidspunkt, distance_cm, group = gruppe)) +
  geom_line(colour = "#2463A0", linewidth = 1) +
  geom_point(colour = "#2463A0", size = 1.5) +
  geom_hline(yintercept = 100, colour = "red", linetype = "dashed") +
  geom_text(
    data = personer,
    aes(y = max(afstand$distance_cm, na.rm = TRUE) + 5, label = nummer),
    fontface = "bold",
    size = 5
  ) +
  labs(
    title = "Hvor tæt er noget på måleren?",
    subtitle = paste("Antal registrerede passager:", antal_personer),
    x = "Tidspunkt",
    y = "Afstand fra måleren (cm)",
    caption = "Rød linje: 100 cm. Kilde: HC SR04"
  ) +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  theme_minimal(base_size = 14)
