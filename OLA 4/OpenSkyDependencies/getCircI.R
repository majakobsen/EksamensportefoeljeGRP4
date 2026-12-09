library(jsonlite)
library(leaflet)
library(httr)
library(stringr)
library(ggplot2)
source("util.R")

baseurl <- "https://opensky-network.org/api"

#
endpointS <- "/states/all"
endpointT <- "/tracks/all"

#
queryS <- paste0(baseurl,endpointS)
queryT <- paste0(baseurl,endpointT)


#### NORDSØEN ####
lamin=52.055129
lamax=56.196869
lomin=-6.065140
lomax=4.305954

fullurl=paste0("https://opensky-network.org/api/states/all?lamin=",lamin,"&lomin=",lomin,"&lamax=",lamax,"&lomax=",lomax)
fullurl=paste0(baseurl,endpointS,"?lamin=",lamin,"&lomin=",lomin,"&lamax=",lamax,"&lomax=",lomax)

# Eksempel på en flyvning over Nordsøen (skateboard)
token=getToken()
res <- httr::GET(fullurl,add_headers(Authorization = paste("Bearer", token)))
rescontent <- httr::content(res, as="text")
resretval <- jsonlite::fromJSON(rescontent)
statedfpr <- as.data.frame(resretval$states)

# Find alle ICAO-koder, og gem dem i en vektor

icaov=statedfpr$V1

# Find flyspor for hvert ICAO-nummer
# Start med ét test-ICAO-nummer
ictest=icaov[[8]]
token=getToken()
turl=paste0(baseurl,endpointT,"?icao24=",ictest, "&time=0")
res <- httr::GET(turl,add_headers(Authorization = paste("Bearer", token)))
res$status_code
resretval <- fromJSON(content(res, as="text"))
statedf <- as.data.frame(resretval)
colnv=c("icao24","callsign","startTime","endTime","time","lat","lng","alt","crs","grd")
colnames(statedf)=colnv
myEDAPlots(statedf)
myMapPlot(statedf)


# Indlæs træningsdata
fl=list.files(path = "./train",pattern = "*rds", full.names = T)
collist=lapply(fl,readRDS)
testdf=collist[[4]]
testdf <- readRDS("./train/circMT.rds")

# Diagrammer til at undersøge data
myEDAPlots(testdf)
# Kortplot til at kontrollere flyvningen
myMapPlot(testdf)
par(mfrow=c(1,1))
plot(testdf$lng,testdf$lat)
plot(testdf$time,testdf$crs)

dlatv=diff(testdf$lat)
dlnv=diff(testdf$lng)
dlatv=c(0,dlatv)
dlnv=c(0,dlnv)
testdf$dlat=dlatv
testdf$dlng=dlnv

ggplot(testdf,aes(x=time,y=lat))+geom_line()+
  theme(axis.text.x = element_text(angle = 90))+
  scale_x_continuous(breaks = scales::pretty_breaks(n=35))


# Beregn cirkelmålingerne (circmetrics)
# Lineær model (lm)
cmodel=lm(lat ~ lng+crs+alt, data=testdf)
nmodel=lm(lat ~ lng+crs+alt, data=statedf)
summary(cmodel)
summary(nmodel)
# Standardafvigelse (sd)
csd=sd(testdf$crs)
nsd=sd(statedf$crs)

# Min egen registreringsalgoritme
# Brug diff til at registrere fortegnsændringer


myMapPlot <- function(df) {
  leaflet(df) %>% 
    addTiles() %>% 
    addPolylines(lat = ~lat, lng = ~lng)
}

myEDAPlots <- function(df) {
  par(mfcol=c(1,3), ann=F)
  plot(df$lat,df$lng)
  plot(df$crs,df$time)
  plot(df$alt,df$time)
}

fl <- list.files(path = "./train", pattern = "\\.rds$", full.names = TRUE)
length(fl)
basename(fl)
testdf <- readRDS("./train/circMT.rds")

currentDF |>
  filter(icao24 == ictest) |>
  select(icao24, callsign, origin_country)
