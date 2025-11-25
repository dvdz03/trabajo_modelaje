#datos de distribución de algas pez pez
install.packages ("spocc")
library (spocc)
install.packages("sf")
library(sf)

#abundancia de especies para el alga
alga<-occ(query= "Gambierdiscus toxicus", from = "gbif",
          date=c("2000-01-01","2024-12-31"),
          gbifopts = list(country= "MX"),
          has_coords=T, limit= 1000)
d<-occ2df(alga)
print(names(d))
print(head(d))
d<-st_as_sf(d, coords = c("longitude", "latitude"))
st_crs(d) <- 4326
mapview::mapview(d)
#para la barracuda
barra<-occ(query= "Sphyraena barracuda", from = "gbif",
           date=c("2000-01-01","2024-12-31"),
           gbifopts = list(country= "MX"),
           has_coords=T, limit= 1000)
dba<-occ2df(barra)
print(names(dba))
print(head(dba))
dba1<-st_as_sf(dba, coords = c("longitude", "latitude"))
st_crs(dba1) <- 4326
mapview::mapview(dba1)
#para el otro pez 
huachi<-occ(query= "Lutjanus campechanus", from = "gbif",
            date=c("2000-01-01","2024-12-31"),
            gbifopts = list(country= "MX"),
            has_coords=T, limit= 1000)
dhu<-occ2df(huachi)
print(names(dhu))
print(head(dhu))
dhu1<-st_as_sf(dhu, coords = c("longitude", "latitude"))
st_crs(dhu1) <- 4326
mapview::mapview(dhu1)

# para juntarlos
mapa_alga <- mapview::mapview(d, 
                              col.regions = "green", 
                              layer.name = "Algas (G. toxicus)",
                              cex = 4)
mapa_barra <- mapview::mapview(dba1, 
                               col.regions = "red", 
                               layer.name = "Barracuda",
                               cex = 4)
mapa_huachi <- mapview::mapview(dhu1, 
                                col.regions = "blue", 
                                layer.name = "Huachinango",
                                cex = 4)
mapa_final <- mapa_alga + mapa_barra + mapa_huachi

# Mostrar
mapa_final
