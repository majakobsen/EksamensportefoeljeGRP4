# OPGAVE 2.4 | DI-FORVENTNING OG FAKTISK REALVÆKST
# ==============

# Samlet realt privatforbrug i 2015 og 2016
forbrug_2015 <- sum(privatforbrug$Privatforbrug[
  substr(privatforbrug$Tidsinterval, 1, 4) == "2015"
])

forbrug_2016 <- sum(privatforbrug$Privatforbrug[
  substr(privatforbrug$Tidsinterval, 1, 4) == "2016"
])

# Realvækst for hele 2016
realvaekst_2016 <- (forbrug_2016 / forbrug_2015 - 1) * 100

realvaekst_2016

# DI's August 2016 forecast estimated 2.0% real growth in private consumption.
# Source copy of DI's forecast: https://abcdocz.com/doc/4943155/di-prognose--fortsat-lav-dansk-v%C3%A6kst
DI_forventning_2016_pct <- 2.0
sammenligning_2016 <- data.frame(
  Maal = c("DI's skøn for 2016", "Beregnet realvækst i DST-data"),
  Realvaekst_pct = c(DI_forventning_2016_pct, realvaekst_2016)
)
print(round(sammenligning_2016, 2))

# OLA 3
