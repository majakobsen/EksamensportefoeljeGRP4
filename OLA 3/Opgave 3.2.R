# OPGAVE 3.2 | VALIDERING AF JULEHANDELSMODELLEN
# ========================================================================

# Hvert testår forudsiges kun med tidligere år. Det undgår informationslækage.
validering_julehandel <- data.frame()

for (aar_test in 2010:2025) {
  traening_test <- julehandel_data[julehandel_data$Aar < aar_test, ]
  testaar <- julehandel_data[julehandel_data$Aar == aar_test, ]
  
  if (
    nrow(testaar) == 1 &&
    nrow(traening_test) >= 8 &&
    length(unique(traening_test$Stoerre_K4)) == 2
  ) {
    model_test <- glm(
      Stoerre_K4 ~ Forbrugertillid,
      data = traening_test,
      family = binomial(link = "logit")
    )
    
    sandsynlighed_test <- as.numeric(
      predict(model_test, newdata = testaar, type = "response")
    )
    sandsynlighed_naiv <- mean(traening_test$Stoerre_K4)
    
    validering_julehandel <- rbind(
      validering_julehandel,
      data.frame(
        Aar = aar_test,
        Faktisk = testaar$Stoerre_K4,
        Sandsynlighed = sandsynlighed_test,
        Forudsagt = as.integer(sandsynlighed_test >= 0.5),
        Naiv_sandsynlighed = sandsynlighed_naiv,
        Naiv_forudsagt = as.integer(sandsynlighed_naiv >= 0.5)
      )
    )
  }
}

print(validering_julehandel)
valideringsmaal_julehandel <- data.frame(
  Model = c("Logistisk model", "Naiv historisk andel"),
  Korrekte_pct = 100 * c(
    mean(validering_julehandel$Forudsagt == validering_julehandel$Faktisk),
    mean(validering_julehandel$Naiv_forudsagt == validering_julehandel$Faktisk)
  ),
  Brier_score = c(
    mean((validering_julehandel$Sandsynlighed - validering_julehandel$Faktisk)^2),
    mean((validering_julehandel$Naiv_sandsynlighed - validering_julehandel$Faktisk)^2)
  )
)
print(round(valideringsmaal_julehandel, 3))

# ========================================================================
