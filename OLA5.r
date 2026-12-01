library(ggplot2)
library(dplyr)
library(ggpubr)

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

# ===========================
# Opgave 2 - Distance Logger
# ===========================




# ===========================
# Opgave 3.1 - Visualiser svar
# ===========================

regnskaber <- read.csv2(
  "https://raw.githubusercontent.com/majakobsen/OLA5GRP4/main/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
  fileEncoding = "Windows-1252"
)

# Find kolonnerne i datasættet
branche_kol <- grep("^Branchebetegnelse", names(regnskaber), value = TRUE)[1]
afkast_kol <- grep("^Afkastningsgrad.*2020", names(regnskaber), value = TRUE)[1]
soliditet_kol <- grep("^Soliditetsgrad.*2020", names(regnskaber), value = TRUE)[1]

# Første kolonne indeholder svarene
df <- regnskaber |>
  mutate(
    svar = regnskaber[[1]],
    svar = if_else(svar == "Dårlig", "Dårlige", svar),
    svar = factor(
      svar,
      levels = c(
        "Meget dårlige", "Dårlige", "Neutrale",
        "Gode", "Meget gode", "Ved ikke"
      )
    )
  )

# Samlet fordeling af svar
fordeling <- df |>
  count(svar) |>
  mutate(procent = n / sum(n))

ggplot(fordeling, aes(svar, procent)) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  labs(
    title = "Fordeling af svar på det fiktive spørgsmål",
    x = NULL,
    y = "Andel af virksomheder",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  )


# Svarfordeling i de fire største brancher
top4 <- names(sort(table(df[[branche_kol]]), decreasing = TRUE))[1:4]

branche_svar <- df |>
  filter(.data[[branche_kol]] %in% top4) |>
  transmute(branche = .data[[branche_kol]], svar) |>
  count(branche, svar)

# El-installation
plot1 <- branche_svar |>
  filter(branche == "El-installation") |>
  mutate(procent = n / sum(n) * 100) |>
  ggplot(aes(x = svar, y = procent)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(round(procent, 1), "%")), vjust = -0.5) +
  labs(title = "El-installation", x = NULL, y = "Procent af svar",
       caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger") +
  theme_minimal()


# Tømrer- og bygningssnedkervirksomhed
plot2 <- branche_svar |>
  filter(branche == "Tømrer- og bygningssnedkervirksomhed") |>
  mutate(procent = n / sum(n) * 100) |>
  ggplot(aes(x = svar, y = procent)) +
  geom_text(aes(label = paste0(round(procent, 1), "%")), vjust = -0.5) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Tømrer- og bygningssnedkervirksomhed",
    x = NULL,
    y = "Procent af svar",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  theme_minimal()


# VVS- og blikkenslagerforretninger
plot3 <- branche_svar |>
  filter(branche == "VVS- og blikkenslagerforretninger") |>
  mutate(procent = n / sum(n) * 100) |>
  ggplot(aes(x = svar, y = procent)) +
  geom_text(aes(label = paste0(round(procent, 1), "%")), vjust = -0.5) +
  geom_col(fill = "steelblue") +
  labs(
    title = "VVS- og blikkenslagerforretninger",
    x = NULL,
    y = "Procent af svar",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  theme_minimal()


# Vejgodstransport
plot4 <- branche_svar |>
  filter(branche == "Vejgodstransport") |>
  mutate(procent = n / sum(n) * 100) |>
  ggplot(aes(x = svar, y = procent)) +
  geom_text(aes(label = paste0(round(procent, 1), "%")), vjust = -0.5) +
  geom_col(fill = "steelblue") +
  labs(title = "Vejgodstransport", x = NULL, y = "Procent af svar",
       caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger") +
  theme_minimal()


# Vis de fire plots samlet
ggarrange(plot1, plot2, plot3, plot4, ncol = 2, nrow = 2)


#Samlet søjle
branche_svar |>
  group_by(branche) |>
  mutate(procent = n / sum(n) * 100) |>
  ungroup() |>
  ggplot(aes(svar, procent, fill = branche)) +
  geom_vline(
    xintercept = 1:5 + 0.5,
    colour = "black"
  ) +
  geom_col(position = position_dodge(0.9), width = 0.8) +
  geom_text(
    aes(label = paste0(round(procent, 1), "%")),
    position = position_dodge(0.9),
    vjust = -0.5,
    size = 3
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Svarfordeling i de fire største brancher",
    x = "Svar",
    y = "Procent af svar",
    fill = "Branche",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )


#
# har økonomien nogle tydelige udfald
#

# Median afkastningsgrad i 2020
afkastningsgrad <- df |>
  group_by(svar) |>
  summarise(
    antal = sum(!is.na(.data[[afkast_kol]])),
    median_afkastningsgrad = median(.data[[afkast_kol]], na.rm = TRUE),
    .groups = "drop"
  )

ggplot(afkastningsgrad, aes(svar, median_afkastningsgrad)) +
  geom_col(fill = "#2463A0") +
  geom_text(
    aes(label = round(median_afkastningsgrad, 1)),
    vjust = -0.5
  ) +
  labs(
    title = "Afkastningsgrad fordelt på svar",
    x = "Svar",
    y = "Median afkastningsgrad (%)",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  theme_minimal(base_size = 14)


# Median soliditetsgrad i 2020
soliditetsgrad <- df |>
  group_by(svar) |>
  summarise(
    antal = sum(!is.na(.data[[soliditet_kol]])),
    median_soliditetsgrad = median(.data[[soliditet_kol]], na.rm = TRUE),
    .groups = "drop"
  )

ggplot(soliditetsgrad, aes(svar, median_soliditetsgrad)) +
  geom_col(fill = "#2463A0") +
  geom_text(
    aes(label = round(median_soliditetsgrad, 1)),
    vjust = -0.5
  ) +
  labs(
    title = "Soliditetsgrad fordelt på svar",
    x = "Svar",
    y = "Median soliditetsgrad (%)",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  theme_minimal(base_size = 14)

# ===========================
# Opgave 3.2 - Cumulative Link Models
# ===========================)

library(ordinal)
library(dplyr)

modeldata <- df |>
  filter(svar != "Ved ikke", !is.na(svar)) |>
  mutate(
    svar = ordered(
      svar,
      levels = c(
        "Meget dårlige",
        "Dårlige",
        "Neutrale",
        "Gode",
        "Meget gode"
      )
    ),
    afkast = .data[[afkast_kol]],
    soliditet = .data[[soliditet_kol]]
  ) |>
  filter(!is.na(afkast), !is.na(soliditet))

# Kontrollér svarfordelingen og antal virksomheder
table(modeldata$svar)
nrow(modeldata)

model <- clm(
  svar ~ afkast + soliditet,
  data = modeldata,
  link = "logit"
)

summary(model)

# ===========================
# Opgave 3.3 - Illustration af afkastningsgrad
# ===========================

afkast_svar <- modeldata |>
  mutate(
    svargruppe = case_when(
      svar %in% c("Meget dårlige", "Dårlige") ~ "Meget dårlige/Dårlige",
      svar == "Neutrale" ~ "Neutrale",
      svar %in% c("Gode", "Meget gode") ~ "Gode/Meget gode"
    ),
    svargruppe = factor(
      svargruppe,
      levels = c("Meget dårlige/Dårlige", "Neutrale", "Gode/Meget gode")
    )
  ) |>
  group_by(svargruppe) |>
  summarise(
    median_afkast = median(afkast, na.rm = TRUE),
    antal = n(),
    .groups = "drop"
  )

ggplot(afkast_svar, aes(x = svargruppe, y = median_afkast, fill = svargruppe)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(median_afkast, 1), "%")),
    vjust = -0.5
  ) +
  scale_fill_manual(values = c("#BDBDBD", "#444444", "#008FD0")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Afkastningsgrad og virksomhedernes svar",
    subtitle = "Median afkastningsgrad i 2020 fordelt på svargrupper",
    x = "Vurdering af mulighederne for at låne penge",
    y = "Median afkastningsgrad (%)",
    caption = "Kilde: Spørgeskema om virksomheders lånemuligheder | Egne beregninger"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

