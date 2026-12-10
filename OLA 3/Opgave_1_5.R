library(dkstat)
library(tidyr)
library(ggplot2)

# OPGAVE 1.5 | MIKROØKONOMISK INDIKATOR
# ========================================================================

####finder den bedste mikroøkonomiske indikator

#vælger de mikroøkonomiske spørgsmål
mikro_spg <- c("F2", "F3", "F9", "F10", "F12", "F13")

#finder indikatorer der kun indeholder mikrospørgsmål
mikro_resultater <- resultater[
  sapply(strsplit(resultater$Spoergsmaal, ", "), function(x) {
    all(x %in% mikro_spg)
  }),
]

#viser de 10 bedste mikroøkonomiske indikatorer
top10_mikro <- head(mikro_resultater, 10)

print(top10_mikro)
View(top10_mikro)

# Direkte sammenligning af den bedste samlede og bedste mikroøkonomiske indikator.
bedste_mikro <- mikro_resultater[1, ]
sammenligning_mikro <- data.frame(
  Indikator = c(bedste_navn, bedste_mikro$indikator),
  Spoergsmaal = c(resultater$Spoergsmaal[1], bedste_mikro$Spoergsmaal),
  R2 = c(resultater$R2[1], bedste_mikro$R2)
)
print(sammenligning_mikro)


#-----------------------------------------------
