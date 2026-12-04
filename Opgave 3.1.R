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


