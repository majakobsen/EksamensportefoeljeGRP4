# ===== Originalfil: Opgave_5.4.R =====
# Opgave 5.4
#--------------

effekt_corona <- realvaekst |>
  filter(time >= "2020-Q1", time <= "2026-Q3") |>
  group_by(geo) |>
  summarise(
    gennemsnit_pct = mean(realvaekst_pct)
  ) |>
  mutate(land = geo) |>
  select(land, gennemsnit_pct) |>
  arrange(gennemsnit_pct)

print(effekt_corona)

ggplot(effekt_corona, aes(x = land, y = gennemsnit_pct)) + geom_col(fill="#2563EB") +
  labs(
    x = "Land",
    y = "Gennemsnitlig realvækst %",
    title = "Gennemsnitlig stigning i realvækst i perioden 2020 til 2026",
    subtitle = "Spanien i stor vækst",
    caption = "Kilde: Egen beregnet realvækst i procent, ud fra EuroStat Namq_10"
  )

