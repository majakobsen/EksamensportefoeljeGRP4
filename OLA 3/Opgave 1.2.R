# OPGAVE 1.2 | REGRESSIONER OG R2
# ========================================================================

#### REGRESSIONER FOR ALLE 2047 INDIKATORER

#samler forbrugsvækst og indikatorer
regressionsdata <- merge(
  privatforbrug,
  zALLE,
  by.x = "Tidsinterval",
  by.y = "TID"
)

#finder de 2047 indikatorer
indikatorer <- grep("^X[0-9]+$", names(regressionsdata), value = TRUE)

#kontrollerer datagrundlaget
dim(regressionsdata)

#opretter en tabel til resultater
resultater <- data.frame(
  indikator = indikatorer,
  R2 = NA_real_,
  koefficient = NA_real_,
  p_vaerdi = NA_real_
)

#beregner en lineær regression for hver indikator
for(i in 1:length(indikatorer)) {
  
  x <- regressionsdata[[indikatorer[i]]]
  
  model <- lm(regressionsdata$Realvaekst ~ x)
  
  resultater$R2[i] <- summary(model)$r.squared
  resultater$koefficient[i] <- coef(model)[2]
  resultater$p_vaerdi[i] <- summary(model)$coefficients[2,4]
}

#sorterer efter højeste r2
resultater <- resultater[order(-resultater$R2), ]

#viser de 10 bedste
print(head(resultater, 10))

View(resultater)

# ========================================================================


# OPGAVE 1.2 | BEDSTE MODEL
# ========================================================================

#### FINDER DEN BEDSTE MODEL

#finder automatisk indikatoren med højeste r2
bedste_navn <- resultater$indikator[1]

#beregner den bedste regression
bedste_model <- lm(
  reformulate(bedste_navn, response = "Realvaekst"),
  data = regressionsdata
)

#viser regressionsresultatet
print(summary(bedste_model))

#### SAMMENLIGNING MED DI'S FORBRUGERTILLIDSINDIKATOR

# Henter DI's samlede forbrugertillidsindikator fra samme DST-tabel.
di_raw <- dst_get_data(
  table = "FORV1",
  query = list(
    INDIKATOR = "Forbrugertillidsindikatoren",
    Tid = "*"
  ),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

di_raw$Kvartal <- paste0(
  substr(di_raw$TID, 1, 4),
  "K",
  ceiling(as.numeric(substr(di_raw$TID, 6, 7)) / 3)
)

di_kvt <- aggregate(
  as.numeric(di_raw$value),
  by = list(Tidsinterval = di_raw$Kvartal),
  FUN = mean
)
names(di_kvt)[2] <- "DI_Indikator"

di_sammenligning <- merge(
  regressionsdata[, c("Tidsinterval", "Realvaekst", bedste_navn)],
  di_kvt,
  by = "Tidsinterval"
)

model_bedste_sammenligning <- lm(
  reformulate(bedste_navn, response = "Realvaekst"),
  data = di_sammenligning
)
model_di <- lm(Realvaekst ~ DI_Indikator, data = di_sammenligning)

sammenligning_indikatorer <- data.frame(
  Indikator = c(bedste_navn, "DI's forbrugertillidsindikator"),
  R2 = c(
    summary(model_bedste_sammenligning)$r.squared,
    summary(model_di)$r.squared
  ),
  N = nrow(di_sammenligning)
)
print(sammenligning_indikatorer)

# ========================================================================
