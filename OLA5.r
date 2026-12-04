library(ggplot2)
library(dplyr)
library(ggpubr)
library(ordinal)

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


# ===========================
# Opgave 2 - Distance Logger
# ===========================

# Indsæt din kode til Distance Logger her.


# ===========================
# Opgave 3.1 - Visualiser svar
# ===========================

regnskaber <- read.csv2(
  "https://raw.githubusercontent.com/majakobsen/OLA5GRP4/main/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
  fileEncoding = "Windows-1252"
)

# Find de relevante kolonner
branche_kol <- regnskaber |>
  select(matches("^Branchebetegnelse")) |>
  names() |>
  first()

afkast_kol <- regnskaber |>
  select(matches("^Afkastningsgrad.*2020")) |>
  names() |>
  first()

soliditet_kol <- regnskaber |>
  select(matches("^Soliditetsgrad.*2020")) |>
  names() |>
  first()

# Første kolonne indeholder svarene
svar_kol <- names(regnskaber)[1]

svarniveauer <- c(
  "Meget dårlige",
  "Dårlige",
  "Neutrale",
  "Gode",
  "Meget gode",
  "Ved ikke"
)

df <- regnskaber |>
  mutate(
    svar = .data[[svar_kol]],
    svar = if_else(svar == "Dårlig", "Dårlige", svar),
    svar = factor(svar, levels = svarniveauer),
    branche = .data[[branche_kol]],
    afkast = .data[[afkast_kol]],
    soliditet = .data[[soliditet_kol]]
  )

kilde <- paste(
  "Kilde: Spørgeskema om virksomheders lånemuligheder",
  "| Egne beregninger"
)

# Samlet fordeling af svar
fordeling <- df |>
  count(svar, .drop = FALSE) |>
  mutate(procent = n / sum(n) * 100)

ggplot(fordeling, aes(x = svar, y = procent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(
    labels = function(x) paste0(round(x), "%")
  ) +
  labs(
    title = "Fordeling af svar på det fiktive spørgsmål",
    x = NULL,
    y = "Andel af virksomheder",
    caption = kilde
  ) +
  theme_minimal()


# Find de fire største brancher
top4 <- df |>
  filter(!is.na(branche)) |>
  count(branche, sort = TRUE) |>
  slice_head(n = 4) |>
  pull(branche)

# Beregn svarfordelingen inden for hver branche
branche_svar <- df |>
  filter(branche %in% top4) |>
  group_by(branche) |>
  count(svar, .drop = FALSE) |>
  mutate(procent = n / sum(n) * 100) |>
  ungroup()

# Funktion til et plot for én branche
lav_brancheplot <- function(branchenavn) {
  branche_svar |>
    filter(branche == branchenavn) |>
    ggplot(aes(x = svar, y = procent)) +
    geom_col(fill = "steelblue") +
    geom_text(
      aes(label = paste0(round(procent, 1), "%")),
      vjust = -0.5
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(
      title = branchenavn,
      x = NULL,
      y = "Procent af svar",
      caption = kilde
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )
}

# Lav et plot for hver af de fire største brancher
plot1 <- lav_brancheplot(top4[1])
plot2 <- lav_brancheplot(top4[2])
plot3 <- lav_brancheplot(top4[3])
plot4 <- lav_brancheplot(top4[4])

# Vis de fire plots samlet
ggarrange(
  plot1, plot2, plot3, plot4,
  ncol = 2,
  nrow = 2
)


# Samlet søjlediagram for de fire største brancher
ggplot(
  branche_svar,
  aes(x = svar, y = procent, fill = branche)
) +
  geom_vline(
    xintercept = seq_len(length(svarniveauer) - 1) + 0.5,
    colour = "black"
  ) +
  geom_col(
    position = position_dodge(0.9),
    width = 0.8
  ) +
  geom_text(
    aes(label = paste0(round(procent, 1), "%")),
    position = position_dodge(0.9),
    vjust = -0.5,
    size = 3,
    angle = 90,
    hjust = 0
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "Svarfordeling i de fire største brancher",
    x = "Svar",
    y = "Procent af svar",
    fill = "Branche",
    caption = kilde
  ) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )


# ===========================
# Økonomi fordelt på svar
# ===========================

# Median afkastningsgrad i 2020
afkastningsgrad <- df |>
  group_by(svar) |>
  summarise(
    antal = sum(!is.na(afkast)),
    median_afkastningsgrad = median(
      afkast,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

ggplot(
  afkastningsgrad,
  aes(x = svar, y = median_afkastningsgrad)
) +
  geom_col(fill = "#2463A0") +
  geom_text(
    aes(label = round(median_afkastningsgrad, 1)),
    vjust = -0.5
  ) +
  labs(
    title = "Afkastningsgrad fordelt på svar",
    x = "Svar",
    y = "Median afkastningsgrad (%)",
    caption = kilde
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.1, 0.15))
  ) +
  theme_minimal(base_size = 14)


# Median soliditetsgrad i 2020
soliditetsgrad <- df |>
  group_by(svar) |>
  summarise(
    antal = sum(!is.na(soliditet)),
    median_soliditetsgrad = median(
      soliditet,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

ggplot(
  soliditetsgrad,
  aes(x = svar, y = median_soliditetsgrad)
) +
  geom_col(fill = "#2463A0") +
  geom_text(
    aes(label = round(median_soliditetsgrad, 1)),
    vjust = -0.5
  ) +
  labs(
    title = "Soliditetsgrad fordelt på svar",
    x = "Svar",
    y = "Median soliditetsgrad (%)",
    caption = kilde
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.1, 0.15))
  ) +
  theme_minimal(base_size = 14)


# ===========================
# Opgave 3.2 - Cumulative Link Model
# ===========================

modeldata <- df |>
  filter(
    !is.na(svar),
    svar != "Ved ikke",
    !is.na(afkast),
    !is.na(soliditet)
  ) |>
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
    )
  )

# Kontrollér svarfordelingen
modeldata |>
  count(svar, .drop = FALSE) |>
  print()

# Kontrollér antal virksomheder
modeldata |>
  summarise(antal_virksomheder = n()) |>
  print()

# Estimér modellen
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
      svar %in% c("Meget dårlige", "Dårlige") ~
        "Meget dårlige/Dårlige",
      
      svar == "Neutrale" ~
        "Neutrale",
      
      svar %in% c("Gode", "Meget gode") ~
        "Gode/Meget gode"
    ),
    svargruppe = factor(
      svargruppe,
      levels = c(
        "Meget dårlige/Dårlige",
        "Neutrale",
        "Gode/Meget gode"
      )
    )
  ) |>
  group_by(svargruppe) |>
  summarise(
    median_afkast = median(afkast, na.rm = TRUE),
    antal = n(),
    .groups = "drop"
  )

ggplot(
  afkast_svar,
  aes(
    x = svargruppe,
    y = median_afkast,
    fill = svargruppe
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(median_afkast, 1), "%")),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = c("#BDBDBD", "#444444", "#008FD0")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.1, 0.15))
  ) +
  labs(
    title = "Afkastningsgrad og virksomhedernes svar",
    subtitle = paste(
      "Median afkastningsgrad i 2020",
      "fordelt på svargrupper"
    ),
    x = "Vurdering af mulighederne for at låne penge",
    y = "Median afkastningsgrad (%)",
    caption = kilde
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )
