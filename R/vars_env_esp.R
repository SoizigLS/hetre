

#### Créer une liste des espèces
List_sp <- function(samples_data) {
df <- samples_data %>% dplyr::distinct(species) # dataframe avec suppression des doublons pour les espèces
List_sp <- df$species # liste des espèces depuis le fichier "samples_hetre.csv"
}

#### Générer les shapefiles de espèces à partir des "samples.csv"
shapefiles <- function(samples_data) {
dir.create(here::here("outputs", "shp_esp"), recursive = TRUE) # Créer un dossier de stockage des shapefiles des espèces
for (i in 1:length(List_sp)){
s <- samples_data %>% dplyr::filter(species == List_sp[i]) # sélectionne les lignes correspondant à l'espèce dans le dataframe
coords <- data.frame(x = s$dd.long, y = s$dd.lat) # set the coordinates
map<-sf::st_as_sf(s, coords = c("dd.long", "dd.lat"), crs = 2154)
sf::st_write(map, file = here::here("outputs", "shp_esp", paste("points_", List_sp[i], ".shp", sep = ""), driver="ESRI Shapefile"))
}
}


#### stack des rasters contenus dans le dossier des vars enviro  ####
stack_r <- function() {
  stack(list.files(here::here("data_hetre", "hetre_10vars"), pattern = "asc"))
}


#### Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces ###
#### et les enregistrer en csv (/!\/!\/!\ tps de calcul et d'écriture /!\/!\/!\) ####
vars_env_esp <- function(List_sp) {
  dir.create(here::here("outputs", "vars_env_esp"), recursive = TRUE)
  for (i in 1:length(List_sp)) {
    shp <- st_read(here::here("outputs", "shp_esp", paste("points_", List_sp[i], ".shp", sep = "")))
    extract_r <- extract(stack_r, shp)
    write.csv2(extract_r, file = here::here("outputs", "vars_env_esp", paste("vars_env_", List_sp[i], ".csv", sep = "")))
  }
}


### Charger les valeurs associées à chacun des points XY de l'espèce pour les variables enviro
ind_vars_env_esp <- function(List_sp) {
  dir.create(here::here("outputs", "ind_vars_env_esp"), recursive = TRUE)
  for (i in 1:length(List_sp)) {
    vars_env <- read.csv2(here::here("outputs", "vars_env_esp", paste("vars_env_", List_sp[i], ".csv", sep = "")), header=T)
    v<-vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id
  }
}


