library(dkstat)
library(tidyr)
library(ggplot2)

# OPGAVE 2.2 | DE TRE VIGTIGSTE SPØRGSMÅL
# ========================================================================

# Loadings på første komponent
loadings1 <- as.matrix(pcr.fit11$loadings)[, 1]

# Kvadrerede loadings som procentandele
pca_resultater <- data.frame(
  Spoergsmaal = names(loadings1),
  Loading = loadings1,
  Vaegt_procent = 100 * loadings1^2
)

# Sortér største vægt øverst
pca_resultater <- pca_resultater[
  order(pca_resultater$Vaegt_procent, decreasing = TRUE),
]

top3_pca <- head(pca_resultater, 3)
print(top3_pca)
View(pca_resultater)

# Fortolkning: De tre største kvadrerede loadings bidrager mest til første
# hovedkomponent. De er ikke i sig selv kausale effekter på forbruget; vurder
# derfor også fortegn, spørgetekst og stabilitet på tværs af perioder.

# ==============
