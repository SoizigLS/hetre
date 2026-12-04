#### Créer une liste des espèces
make_List_sp <- function(samples_data) {
  # df <- samples_data %>% dplyr::distinct(species) # dataframe avec suppression des doublons pour les espèces
  # List_sp <- df$species # liste des espèces depuis le fichier "samples_hetre.csv"
  dplyr::distinct(samples_data, species)$species
}

#### Générer les shapefiles de espèces à partir des "samples.csv"
make_shapefiles <- function(samples_data, List_sp) {
  dir.create(
    here::here("outputs", "shp_esp"),
    recursive = TRUE,
    showWarnings = FALSE
  ) # Créer un dossier de stockage des shapefiles des espèces
  for (sp in List_sp) {
    s <- dplyr::filter(samples_data, species == sp)
    map <- sf::st_as_sf(s, coords = c("dd long", "dd lat"), crs = 2154)

    chemin <- here::here(
      "outputs",
      "shp_esp",
      paste0("points_", sp, ".shp")
    )

    sf::st_write(
      obj = map,
      dsn = chemin,
      driver = "ESRI Shapefile",
      delete_dsn = TRUE,
      quiet = TRUE
    )
  }
}


#### stack des rasters contenus dans le dossier des vars enviro  ####
make_stack_r <- function() {
  fichiers <- list.files(
    here::here("data_hetre", "hetre_10vars"),
    pattern = "\\.asc$",
    full.names = TRUE
  )
  raster::stack(fichiers)
  # stack(list.files(here::here("data_hetre", "hetre_10vars"), pattern = "asc"))
}


#### Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces ###
#### et les enregistrer en csv (/!\/!\/!\ tps de calcul et d'écriture /!\/!\/!\) ####
make_vars_env_esp <- function(List_sp, shapefiles, stack_r) {
  dir.create(here::here("outputs", "vars_env_esp"), recursive = TRUE)
  for (i in 1:length(List_sp)) {
    shp <- sf::st_read(here::here(
      "outputs",
      "shp_esp",
      paste("points_", List_sp[i], ".shp", sep = "")
    ))
    # shp <- sf::st_read(shapefile_paths[[as.character(List_sp[i])]], quiet = TRUE)
    extract_r <- raster::extract(stack_r, shp)
    # extract_r <- raster::extract(raster_stack, shp)
    write.csv2(
      extract_r,
      file = here::here(
        "outputs",
        "vars_env_esp",
        paste("vars_env_", List_sp[i], ".csv", sep = "")
      )
    )
  }
}


### Gnénérer un tableau par espèce avec les valeurs de tous les indices pour toutes les variables
# Charger les valeurs associées à chacun des points XY de l'espèce pour les variables enviro
make_ind_vars_env_esp <- function(List_sp, vars_env_esp) {
  dir.create(here::here("outputs", "ind_vars_env_esp"), recursive = TRUE)
  for (j in 1:length(List_sp)) {
    vars_env <- read.csv2(
      here::here(
        "outputs",
        "vars_env_esp",
        paste("vars_env_", List_sp[j], ".csv", sep = "")
      ),
      header = T
    )
    v <- vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id
  }

  # Créer les listes
  mode_value <- character()
  mediane <- character()
  moyenne <- character()
  perc5 <- character()
  perc95 <- character()
  amplAv <- character()
  amplTot <- character()

  # Boucle pour remplir les listes avec les valeurs d'indices
  for (i in colnames(v)) {
    y <- subset(v, select = i)
    z <- y[!is.na(y)]

    #### mode de la kernel density
    density_estimate <- density(z, na.rm = TRUE) # récupérer les valeurs de la fonction densité
    mode_val <- density_estimate$x[which.max(density_estimate$y)] # récupérer le mode de la densité
    mode_value <- c(mode_value, mode_val)

    #### médiane
    med <- median(z, na.rm = TRUE)
    mediane <- c(mediane, med)

    #### moyenne
    moy <- mean(z, na.rm = TRUE)
    moyenne <- c(moyenne, moy)

    #### percentiles (données avérées)
    perc <- unname(stats::quantile(z, probs = seq(0, 1, 1 / 100), na.rm = TRUE)) # Percentiles
    p5 <- perc[6] # valeur à 5%
    perc5 <- c(perc5, p5)
    p95 <- perc[96] # valeur à 95%
    perc95 <- c(perc95, p95)

    #### amplitude à 95% sur la variable (données avérées)
    amplA <- perc[96] - perc[6]
    amplAv <- c(amplAv, amplA)

    #### modèle linéaire et intervalle à 95% (
    PI <- stats::predict(stats::lm(z ~ 1), interval = "predict")
    amplT <- PI[1, 3] - PI[1, 2]
    amplTot <- c(amplTot, amplT)
  }

  # Regrouper les listes dans un dataframe des valeurs d'indices
  df_vals <- cbind(
    data.frame(as.numeric(mode_value)),
    data.frame(as.numeric(mediane)),
    data.frame(as.numeric(moyenne)),
    data.frame(as.numeric(perc5)),
    data.frame(as.numeric(perc95)),
    data.frame(as.numeric(amplAv)),
    data.frame(as.numeric(amplTot))
  )
  names(df_vals) <- c(
    "mode_value",
    "mediane",
    "moyenne",
    "perc5",
    "perc95",
    "amplAv",
    "amplTot"
  )
  rownames(df_vals) <- c(colnames(v))

  # Enregistrer le dataframe des valeurs d'indices de toutes les variables pour une espèce
  write.csv2(
    df_vals,
    file = here::here(
      "outputs",
      "ind_vars_env_esp",
      paste("indices_varsEnv_", List_sp[j], ".csv", sep = "")
    )
  )
}


### Histogrammes pour toutes les variables pour chaque espèce ###
make_pdf_hist_var_env <- function(List_sp, vars_env_esp) {
  dir.create(here::here("outputs", "hist_vars_env"), recursive = TRUE)
  for (j in 1:length(List_sp)) {
    vars_env <- read.csv2(
      here::here(
        "outputs",
        "vars_env_esp",
        paste("vars_env_", List_sp[j], ".csv", sep = "")
      ),
      header = T
    )
    v <- vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id

    pdf(here::here(
      "outputs",
      "hist_vars_env",
      paste("hist_varsEnv_", List_sp[j], ".pdf", sep = "")
    ))
    for (i in colnames(v)) {
      y <- subset(v, select = i)
      z <- y[!is.na(y)]

      #### histogramme des valeurs de présence de l'espèce pour la variable env
      hist(
        z,
        breaks = 100,
        xlab = colnames(y),
        main = paste("taxrefV13_", List_sp[j], sep = ""), # cdref espèce
        cex.main = 1.2 # titre de la carte avec le nom latin de l'espece qui correspond au cdref
      )

      #### mode de la kernel density
      density_estimate <- density(z, na.rm = TRUE) # récupérer les valeurs de la fonction densité
      lines(density_estimate, lwd = 2)

      mode_val <- density_estimate$x[which.max(density_estimate$y)] # récupérer le mode de la densité
      abline(v = mode_val, col = "black", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### médiane
      med <- median(z, na.rm = TRUE)
      abline(v = med, col = "red", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### moyenne
      moy <- mean(z, na.rm = TRUE)
      abline(v = moy, col = "blue", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### percentiles (données avérées)
      perc <- unname(quantile(z, probs = seq(0, 1, 1 / 100), na.rm = TRUE)) # Percentiles
      p5 <- perc[6] # valeur à 5%
      p95 <- perc[96] # valeur à 95%

      abline(v = perc[6], col = "green", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur 5%
      abline(v = perc[96], col = "green", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur 95%

      #### modèle linéaire et intervalle à 95% (
      PI <- predict(lm(z ~ 1), interval = "predict")
      abline(v = PI[1, 2], col = "orange", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur lwr
      abline(v = PI[1, 3], col = "orange", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur upr
      amplT <- PI[1, 3] - PI[1, 2]
    }
    dev.off()
  }
}


# png(file="C:/Datamentor/R-tutorial/saving_plot2.png",
# width=600, height=350)
# hist(Temperature, col="gold")
# dev.off()

### Images png pour une variable choisie pour chaque espèce ###
make_png_hist_var_env <- function(List_sp, vars_env_esp) {
  dir.create(here::here("outputs", "png_hist_vars_env"), recursive = TRUE)
  for (j in 1:length(List_sp)) {
    vars_env <- read.csv2(
      here::here(
        "outputs",
        "vars_env_esp",
        paste("vars_env_", List_sp[j], ".csv", sep = "")
      ),
      header = T
    )
    v <- vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id

    for (i in colnames(v)) {
      y <- subset(v, select = i)
      z <- y[!is.na(y)]

      png(
        file = here::here(
          "outputs",
          "png_hist_vars_env",
          paste("hist_varsEnv_", List_sp[j], "_", i, ".png", sep = "")
        )
      )

      #### histogramme des valeurs de présence de l'espèce pour la variable env
      hist(
        z,
        breaks = 100,
        xlab = colnames(y),
        main = paste("taxrefV13_", List_sp[j], sep = ""), # cdref espèce
        cex.main = 1.2 # titre de la carte avec le nom latin de l'espece qui correspond au cdref
      )

      #### mode de la kernel density
      density_estimate <- density(z, na.rm = TRUE) # récupérer les valeurs de la fonction densité
      lines(density_estimate, lwd = 2)

      mode_val <- density_estimate$x[which.max(density_estimate$y)] # récupérer le mode de la densité
      abline(v = mode_val, col = "black", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### médiane
      med <- median(z, na.rm = TRUE)
      abline(v = med, col = "red", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### moyenne
      moy <- mean(z, na.rm = TRUE)
      abline(v = moy, col = "blue", lwd = 2) # ajouter une ligne verticale sur le graphe à la valeur du mode

      #### percentiles (données avérées)
      perc <- unname(quantile(z, probs = seq(0, 1, 1 / 100), na.rm = TRUE)) # Percentiles
      p5 <- perc[6] # valeur à 5%
      p95 <- perc[96] # valeur à 95%

      abline(v = perc[6], col = "green", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur 5%
      abline(v = perc[96], col = "green", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur 95%

      #### modèle linéaire et intervalle à 95% (
      PI <- predict(lm(z ~ 1), interval = "predict")
      abline(v = PI[1, 2], col = "orange", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur lwr
      abline(v = PI[1, 3], col = "orange", lwd = 2, lty = 2) # ajouter une ligne verticale sur le graphe à la valeur upr
      amplT <- PI[1, 3] - PI[1, 2]

      dev.off()
    }
  }
}
