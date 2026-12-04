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


