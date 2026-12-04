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

