#### Générer les shapefiles de espèces à partir des "samples.csv"
d <- samples %>% distinct(species) # dataframe avec suppression des doublons pour les espèces
listD <- d$species # liste des espèces depuis le fichier "samples.csv"
dir.create(here::here("outputs/shp_esp", recursive = TRUE))
cheminx <- file.path("outputs/shp_esp")# Définir dossier de stockage des shapefiles des espèces

for (i in 1:length(listD)){
s <- samples %>% filter(species == listD[i]) # sélectionne les lignes correspondant à l'espèce dans le dataframe
coords <- data.frame(x = s$dd.long, y = s$dd.lat) # set the coordinates
map<-st_as_sf(s, coords = c("dd.long", "dd.lat"), crs = 2154)
st_write(map, paste("points_",listD[i],".shp", sep = ""), driver="ESRI Shapefile")
}


shapefiles <- function() {
d <- samples_file %>% distinct(species) # dataframe avec suppression des doublons pour les espèces
listD <- d$species # liste des espèces depuis le fichier "samples.csv"
dir.create(here::here("outputs/shp_esp", recursive = TRUE))
cheminx <- file.path("outputs/shp_esp")# Définir dossier de stockage des shapefiles des espèces

for (i in 1:length(listD)){
s <- samples %>% filter(species == listD[i]) # sélectionne les lignes correspondant à l'espèce dans le dataframe
coords <- data.frame(x = s$dd.long, y = s$dd.lat) # set the coordinates
map<-st_as_sf(s, coords = c("dd.long", "dd.lat"), crs = 2154)
st_write(map, paste("points_",listD[i],".shp", sep = ""), driver="ESRI Shapefile")
  }
}

#### stack des rasters contenus dans le dossier des vars enviro  ####
stack_r <- function() {
  stack(list.files(here::here("data_hetre", "hetre_10vars"), pattern = "asc"))
}


#### Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces ###
#### et les enregistrer en csv (/!\/!\/!\ tps de calcul et d'écriture /!\/!\/!\) ####
vars_env_esp <- function() {
  dir.create(here::here("outputs", "vars_env_esp"), recursive = TRUE)
  for (i in 1:length(listD)) {
    shp <- st_read(here::here("outputs", "shp_esp", paste("points_", listD[i], ".shp", sep = "")))
    extract_r <- extract(stack_r, shp)
    write.csv2(extract_r, file = here::here("outputs", "vars_env_esp", paste("vars_env_", listD[i], ".csv", sep = "")))
  }
}


