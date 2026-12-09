# OPGAVE 2.1 | MULTIPEL REGRESSION OG PCA-REGRESSION
#-----------------------------------------------
#---------------------------------------------
# Saml spørgsmål og realvækst efter kvartal
#---------------------------------------------
multipel_data <- merge(
  forv1_kvt,
  privatforbrug[, c("Tidsinterval", "Realvaekst")],
  by.x = "TID",
  by.y = "Tidsinterval"
)

multipel_data <- multipel_data[
  multipel_data$TID >= "2000K1" &
    multipel_data$TID <= "2026K3",
]

# Bevarer den ønskede slutperiode, men udelader prognosekvartalet fra PCA-træningen.
pca_traeningsdata <- multipel_data[
  multipel_data$TID < "2026K3",
]

#---------------------------------------------
# Fjern tidskolonnen
#---------------------------------------------
multipel_data$TID <- NULL

#-----------------------------------------------
# Multipel lineær regression med alle 11 spørgsmål
#-----------------------------------------------
model_multipel <- lm(Realvaekst ~ ., data = multipel_data)

summary(model_multipel)

library(pls)

# Brug alle 11 spørgsmål og realvæksten frem til 2026K2.
pca_data <- na.omit(
  pca_traeningsdata[, setdiff(names(pca_traeningsdata), "TID")]
)

# PCA-regression
set.seed(123)

pcr.fit11 <- pcr(
  Realvaekst ~ .,
  data = pca_data,
  scale = TRUE,
  validation = "CV"
)

summary(pcr.fit11)

# ========================================================================
