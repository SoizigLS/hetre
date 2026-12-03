#### Récupérer les valeurs des variables enviro pour chacune des espèces
list_r <- list.files(
  "C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/hotspots_SDC_53vars",
  full.names = T,
  pattern = "asc"
) # Importer les rasters de variables enviro
stack_r <- stack(list_r) # compiler les rasters de variables enviro

# Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces et les enregistrer en csv (!!!tps de calcul et d'écriture!!!)
dir.create(
  "C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp",
  recursive = TRUE
)
for (i in 1:length(listD)) {
  shp <- st_read(paste(
    "C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/shp_esp/points_",
    listD[i],
    ".shp",
    sep = ""
  ))
  extract_r <- extract(stack_r, shp)
  write.csv2(
    extract_r,
    file = paste(
      "C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp/vars_env_",
      listD[i],
      ".csv",
      sep = ""
    )
  )
}


#### stack des rasters contenus dans le dossier des vars enviro  ####
stack_r <- function() {
  stack(list.files(here::here("data_hetre", "hetre_10vars"), pattern = "asc"))
}

#### Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces et les enregistrer en csv (!!!tps de calcul et d'écriture!!!) ####
vars_env_esp <- function() {
  dir.create(
    here::here("outputs", "vars_env_esp")
    recursive = TRUE
  )
  for (i in 1:length(listD)) {
    shp <- st_read(paste(
      here::here("data_hetre", "hetre_10vars", "shp_esp/points_",
      listD[i],
      ".shp",
      sep = ""
    ))
    extract_r <- extract(stack_r, shp)
    write.csv2(
      extract_r,
      file = paste(
        "C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp/vars_env_",
        listD[i],
        ".csv",
        sep = ""
      )
    )
  }
}


read_identifiants <- function(
  file = here::here("data_hetre", "cdref_vers_latin_tot.csv")
) {
  suppressMessages(
    readr::read_csv2(file)
  )
}
