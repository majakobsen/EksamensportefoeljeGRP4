# 2.2
# Gem foerste scrape i de tre tabeller
# Koer kun indsaettelserne nedenfor paa tomme tabeller.

biler <- readRDS("Bilbasen-Biler.rds") |>
  distinct(id, .keep_all = TRUE) |>
  mutate(
    carid = as.character(id),
    forhandlerid = na_if(trimws(as.character(forhandler)), "")
  )


scrapedato <- Sys.time()

# Forhandlere
eksisterende <- dbGetQuery(
  con,
  "SELECT forhandlerid FROM Forhandler"
)$forhandlerid

nye_forhandlere <- forhandlere |>
  filter(!forhandlerid %in% eksisterende)

if (nrow(nye_forhandlere) > 0) {
  dbWriteTable(
    con, "Forhandler", nye_forhandlere,
    append = TRUE, row.names = FALSE
  )
}

# Faste biloplysninger
eksisterende_carid <- dbGetQuery(
  con,
  "SELECT carid FROM Bil"
)$carid

nye_biloplysninger <- biloplysninger |>
  filter(!carid %in% eksisterende_carid)

if (nrow(nye_biloplysninger) > 0) {
  dbWriteTable(
    con, "Bil", nye_biloplysninger,
    append = TRUE, row.names = FALSE
  )
}
# Foerste observation: tidligere observation er automatisk NULL.
observationer <- biler |>
  transmute(
    carid,
    scrapedate = scrapedato,
    pris = as.numeric(gsub("[^0-9]", "", as.character(pris))),
    kilometer = as.integer(gsub("[^0-9]", "", as.character(kilometer))),
    sold = FALSE
  )

dbWriteTable(con, "BilObservation", observationer,
             append = TRUE, row.names = FALSE)

# Se data fra de sammenkoblede tabeller
BilerFraDatabase <- dbGetQuery(con, "
  SELECT b.carid, b.maerke, b.model, b.registrering,
         b.link, f.forhandlerid,
         o.scrapedate, o.pris, o.kilometer, o.sold
  FROM Bil b
  LEFT JOIN Forhandler f ON f.forhandlerid = b.forhandlerid
  JOIN BilObservation o ON o.carid = b.carid
")

View(BilerFraDatabase)



# -------------------
