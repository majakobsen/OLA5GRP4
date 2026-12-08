
# ===========================
# Opgave 3.2 - Cumulative Link Models
# ===========================

modeldata <- df |>
  filter(
    !is.na(svar),
    svar != "Ved ikke",
    !is.na(afkast),
    !is.na(soliditet),
    !is.na(balance),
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

modeldata |>
  count(svar, .drop = FALSE) |>
  print()

modeldata |>
  summarise(antal_virksomheder = n()) |>
  print()

# Gammel model: afkast og soliditet
model_gammel <- clm(
  svar ~ afkast + soliditet,
  data = modeldata,
  link = "logit"
)

summary(model_gammel)

# Fælles datasæt til model-sammenligningen
modeldata_tregrupper <- df |>
  filter(
    !is.na(svar),
    svar != "Ved ikke",
    overgruppe_10 %in% c(
      "Industri, råstoffer, forsyning",
      "Bygge og anlæg",
      "Handel og transport mv."
    ),
    if_all(
      all_of(c("afkast", "soliditet", "balance", "Likviditet", "Alder")),
      is.finite
    )
  ) |>
  mutate(
    svar = ordered(
      svar,
      levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")
    ),
    overgruppe_10 = droplevels(factor(overgruppe_10))
  )

# Model 1: rentabilitet og soliditet
model_1 <- clm(
  svar ~ afkast + soliditet,
  data = modeldata_tregrupper,
  link = "logit"
)

summary(model_1)

# Model 2: tilføj virksomhedsstørrelse
model_2 <- clm(
  svar ~ afkast + soliditet + balance,
  data = modeldata_tregrupper,
  link = "logit"
)

summary(model_2)

# Model 3: tilføj branche
model_3 <- clm(
  svar ~ afkast + soliditet + balance + overgruppe_10,
  data = modeldata_tregrupper,
  link = "logit"
)

summary(model_3)

# Model 4: tilføj likviditet, egenkapitalensforretning og virksomhedsalder
model_4 <- clm(
  svar ~ afkast + soliditet + balance +
    overgruppe_10 + Likviditet + Alder,
  data = modeldata_tregrupper,
  link = "logit"
)

summary(model_4)

