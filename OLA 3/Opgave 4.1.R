# OPGAVE 4.1 | STABILITETs TEST
# ========================================================================

# Fem faste perioder

# Fem perioder: 21, 21, 21, 21 og 22 kvartaler
stabilitetsdata <- regressionsdata[
  order(regressionsdata$Tidsinterval),
]
periode <- rep(1:5, c(21, 21, 21, 21, 22))

stabilitet <- data.frame(
  indikator = indikatorer,
  P1 = NA_real_,
  P2 = NA_real_,
  P3 = NA_real_,
  P4 = NA_real_,
  P5 = NA_real_
)

stabilitet$Spoergsmaal <- resultater$Spoergsmaal[
  match(stabilitet$indikator, resultater$indikator)
]

for (p in 1:5) {
  data_periode <- stabilitetsdata[periode == p, ]
  
  for (i in seq_along(indikatorer)) {
    model <- lm(
      data_periode$Realvaekst ~ data_periode[[indikatorer[i]]]
    )
    stabilitet[i, p + 1] <- summary(model)$r.squared
  }
}

stabilitet$Gennemsnit_R2 <- rowMeans(stabilitet[, 2:6])
stabilitet$SD_R2 <- apply(stabilitet[, 2:6], 1, sd)
stabilitet <- stabilitet[order(-stabilitet$Gennemsnit_R2), ]
stabilitet$Placering <- seq_len(nrow(stabilitet))

print(head(stabilitet, 10))
print(stabilitet[stabilitet$indikator == "X1450", ])


# STABILITET I RULLENDE 15-ÅRS VINDUER
# Opgave 4.1: rullende R² i 15-årsvinduer, fra ældste til nyeste kvartal.

z <- as.matrix(zALLE[, -1, drop = FALSE])
colnames(z) <- paste0("V", seq_len(ncol(z)))

spg_navne <- sub(" .*", "", names(forv1_kvt)[-1])
spg_kombinationer <- character()
for (k in seq_along(spg_navne)) {
  spg_kombinationer <- c(
    spg_kombinationer,
    combn(spg_navne, k, FUN = paste, collapse = "+")
  )
}

data_rul <- merge(
  data.frame(Tidsinterval = zALLE$TID, z),
  privatforbrug[, c("Tidsinterval", "Realvaekst")],
  by = "Tidsinterval"
)
data_rul <- data_rul[complete.cases(data_rul), ]
data_rul <- data_rul[order(data_rul$Tidsinterval), ]

antal_kvartaler_pr_vindue <- 60
stopifnot(nrow(data_rul) >= antal_kvartaler_pr_vindue)

r2_rul <- matrix(
  NA_real_,
  nrow = nrow(data_rul) - antal_kvartaler_pr_vindue + 1,
  ncol = ncol(z)
)

for (rul in seq_len(nrow(r2_rul))) {
  periode <- data_rul[rul:(rul + antal_kvartaler_pr_vindue - 1), ]
  
  for (v in seq_len(ncol(z))) {
    model <- lm(periode$Realvaekst ~ periode[[v + 1]])
    r2_rul[rul, v] <- summary(model)$r.squared
  }
}

colnames(r2_rul) <- paste0("V", seq_len(ncol(z)))
rownames(r2_rul) <- paste(
  data_rul$Tidsinterval[seq_len(nrow(r2_rul))],
  data_rul$Tidsinterval[seq_len(nrow(r2_rul)) + antal_kvartaler_pr_vindue - 1],
  sep = "-"
)

stab_rul <- data.frame(
  Indikator = paste0("X", seq_len(ncol(z))),
  R2 = colMeans(r2_rul),
  Spoergsmaal = spg_kombinationer,
  Standardafvigelse = apply(r2_rul, 2, sd)
)
stab_rul <- stab_rul[order(stab_rul$R2, decreasing = TRUE), ]
top10_rul <- head(stab_rul, 10)

print(top10_rul)
View(top10_rul)


# ========================================================================
