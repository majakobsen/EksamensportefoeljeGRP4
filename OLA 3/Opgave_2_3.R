library(dkstat)
library(tidyr)
library(ggplot2)

# OPGAVE 2.3 | FORUDSIG FORBRUGET
# ==============

forudsigelse <- predict(
  pcr.fit11,
  newdata = forv1_kvt[forv1_kvt$TID == "2026K3", ],
  ncomp = 2
)

forudsigelse

# ==============
