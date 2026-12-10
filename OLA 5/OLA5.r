library(ggplot2)
library(dplyr)
library(ggpubr)
library(plumber)
library(ordinal)

# ===========================
# Opgave 1.1 - Afstandssensor
# ===========================

afstand <- read.csv(
  "https://raw.githubusercontent.com/majakobsen/OLA5GRP4/refs/heads/main/DistanceFil1.1"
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



# ===========================
# Opgave 3 - CLM
# ===========================
library(dplyr)
library(ggplot2)
library(ggpubr)
library(ordinal)

regnskaber <- read.csv2(
  "https://raw.githubusercontent.com/majakobsen/OLA5GRP4/main/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
  fileEncoding = "Windows-1252"
)

#Tilføj virksomhedsalder

dato <- as.Date(regnskaber$Etableringsdato, format = "%Y-%m-%d")
regnskaber$Virksomhedsalder <- 2020 - as.integer(format(dato, "%Y"))


# Find de relevante kolonner
branche_kol <- regnskaber |>
  select(matches("^Branchebetegnelse")) |>
  names() |>
  first()

branchekode_kol <- names(regnskaber)[
  grepl("^Branchekode", names(regnskaber))
][1]

afkast_kol <- regnskaber |>
  select(matches("^Afkastningsgrad.*2020")) |>
  names() |>
  first()

soliditet_kol <- regnskaber |>
  select(matches("^Soliditetsgrad.*2020")) |>
  names() |>
  first()

balance_kol <- regnskaber |>
  select(matches("^Balance.*2020")) |>
  names() |>
  first()

alder_kol <- "Virksomhedsalder"

Likviditetsgrad_kol <- names(regnskaber)[
  grepl("^Likviditetsgrad.*2020", names(regnskaber))
][1]

Egenkapitalforrentning_kol <- names(regnskaber)[
  grepl("^Egenkapital\\.forrentning.*2020", names(regnskaber))
][1]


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

# Tilføj både 10-grupperingens overgruppe og 19-grupperingen fra DST
regnskaber <- regnskaber |>
  mutate(
    branchekode = as.numeric(.data[[branchekode_kol]]),
    branchekode_2cifret = floor(branchekode / 10000),
    
    overgruppe_10 = case_when(
      branchekode == 999999 ~ "Uoplyst aktivitet",
      branchekode_2cifret %in% 1:3 ~ "Landbrug, skovbrug og fiskeri",
      branchekode_2cifret %in% c(5:33, 35:39) ~
        "Industri, råstoffer, forsyning",
      branchekode_2cifret %in% 41:43 ~ "Bygge og anlæg",
      branchekode_2cifret %in% c(45:47, 49:53, 55:56) ~
        "Handel og transport mv.",
      branchekode_2cifret %in% 58:63 ~ "Information og kommunikation",
      branchekode_2cifret %in% 64:66 ~ "Finansiering og forsikring",
      branchekode_2cifret == 68 ~ "Ejendomshandel og udlejning",
      branchekode_2cifret %in% 69:82 ~ "Erhvervsservice",
      branchekode_2cifret %in% 84:88 ~
        "Off. adm., undervisn., sundhed",
      branchekode_2cifret %in% 90:99 ~
        "Kultur, fritid, anden service",
      TRUE ~ NA_character_
    ),
    
    branchegruppe_19 = case_when(
      branchekode == 999999 ~ "Uoplyst aktivitet",
      branchekode_2cifret %in% 1:3 ~ "Landbrug, skovbrug og fiskeri",
      branchekode_2cifret %in% 5:9 ~ "Råstofindvinding",
      branchekode_2cifret %in% 10:33 ~ "Industri",
      branchekode_2cifret == 35 ~ "Energiforsyning",
      branchekode_2cifret %in% 36:39 ~
        "Vandforsyning og renovation",
      branchekode_2cifret %in% 41:43 ~ "Bygge og anlæg",
      branchekode_2cifret %in% 45:47 ~ "Handel",
      branchekode_2cifret %in% 49:53 ~ "Transport",
      branchekode_2cifret %in% 55:56 ~ "Hoteller og restauranter",
      branchekode_2cifret %in% 58:63 ~
        "Information og kommunikation",
      branchekode_2cifret %in% 64:66 ~
        "Finansiering og forsikring",
      branchekode_2cifret == 68 ~ "Ejendomshandel og udlejning",
      branchekode_2cifret %in% 69:75 ~ "Videnservice",
      branchekode_2cifret %in% 77:82 ~
        "Rejsebureauer, rengøring mv.",
      branchekode_2cifret == 84 ~ "Off. adm., forsvar og politi",
      branchekode_2cifret == 85 ~ "Undervisning",
      branchekode_2cifret %in% 86:88 ~ "Sundhed og socialvæsen",
      branchekode_2cifret %in% 90:93 ~ "Kultur og fritid",
      branchekode_2cifret %in% c(94:97, 99) ~
        "Andre serviceydelser mv.",
      TRUE ~ NA_character_
    )
  )

# Opret analyse-df. Den indeholder også overgruppe_10 og branchegruppe_19
# fra regnskaber. Ved ikke bevares her.
df <- regnskaber |>
  mutate(
    svar = .data[[svar_kol]],
    svar = if_else(svar == "Dårlig", "Dårlige", svar),
    svar = factor(svar, levels = svarniveauer),
    branche = .data[[branche_kol]],
    afkast = .data[[afkast_kol]],
    soliditet = .data[[soliditet_kol]],
    balance = log(.data[[balance_kol]]),
    Likviditet = .data[[Likviditetsgrad_kol]],
    Egenkapitalensforretning = .data[[Egenkaptialensforretning_kol]],
    Alder = .data[[alder_kol]]
  )

kilde <- paste(
  "Kilde: Spørgeskema om virksomheders lånemuligheder",
  "| Egne beregninger"
)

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
