# ===== Originalfil: Opgave_2.4.R =====
#Opgave 2.4
#Helårsprognoser

hent_forbrug <- function(kvartaler) {
  privatforbrug$Privatforbrug[
    match(kvartaler, privatforbrug$Tidsinterval)
  ]
}

helårsprognose <- function(k4_vaekst) {
  forbrug_2025 <- sum(hent_forbrug(paste0("2025K", 1:4)))
  forbrug_2026_k1_k3 <- sum(hent_forbrug(paste0("2026K", 1:3)))
  
  # Anslå 2026K4 ud fra modellens K4-vækst
  forbrug_2026_k4 <- hent_forbrug("2025K4") *
    (1 + as.numeric(k4_vaekst) / 100)
  
  ((forbrug_2026_k1_k3 + forbrug_2026_k4) / forbrug_2025 - 1) * 100
}

c(
  DI = helårsprognose(forudsig_DI_2026K4),
  DST = helårsprognose(forudsig_DST_2026K4),
  X1450 = helårsprognose(forudsig_X1450_2026K4)
)

#----- ----------------------------------------------

