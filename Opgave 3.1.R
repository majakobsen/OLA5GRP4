# ===========================
# Opgave 3.1 - Visualiser svar
# ===========================

# Samlet fordeling af svar. Ved ikke indgår.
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

# Find de fire største overgrupper i 10-grupperingen
top4_overgrupper <- df |>
  filter(!is.na(overgruppe_10)) |>
  count(overgruppe_10, sort = TRUE) |>
  slice_head(n = 4) |>
  pull(overgruppe_10)

# Beregn svarfordelingen inden for hver overgruppe.
# Ved ikke indgår i disse beskrivende fordelinger.
overgruppe_svar <- df |>
  filter(overgruppe_10 %in% top4_overgrupper) |>
  group_by(overgruppe_10) |>
  count(svar, .drop = FALSE) |>
  mutate(procent = n / sum(n) * 100) |>
  ungroup()

# Funktion til et plot for én overgruppe
lav_overgruppeplot <- function(overgruppenavn) {
  overgruppe_svar |>
    filter(overgruppe_10 == overgruppenavn) |>
    ggplot(aes(x = svar, y = procent)) +
    geom_col(fill = "black") +
    geom_text(
      aes(label = paste0(round(procent, 1), "%")),
      vjust = -0.5
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(
      title = overgruppenavn,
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

# Lav et plot for hver af de fire største overgrupper
plot1 <- lav_overgruppeplot(top4_overgrupper[1])
plot2 <- lav_overgruppeplot(top4_overgrupper[2])
plot3 <- lav_overgruppeplot(top4_overgrupper[3])
plot4 <- lav_overgruppeplot(top4_overgrupper[4])

# Vis de fire plots samlet
ggarrange(
  plot1, plot2, plot3, plot4,
  ncol = 2,
  nrow = 2
)

# Samlet søjlediagram for de fire største overgrupper
ggplot(
  overgruppe_svar,
  aes(x = svar, y = procent, fill = overgruppe_10)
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
    title = "Svarfordeling i de fire største overgrupper",
    x = "Svar",
    y = "Procent af svar",
    fill = "Overgruppe",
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

# Median afkastningsgrad i 2020. Ved ikke indgår som svargruppe.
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

# Median soliditetsgrad i 2020. Ved ikke indgår som svargruppe.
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
