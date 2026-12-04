library(targets)
library(tarchetypes)
library(ggplot2)

tar_source()

list(
  # vérifier les data
  tar_target(
    name = samples_file,
    # "data_hetre/samples_hetre.csv",
    here::here("data_hetre", "samples_hetre.csv"),
    format = "file"
  ),

  # vérifier les data
  tar_target(
    name = identifiants_file,
    # "data_hetre/samples_hetre.csv",
    here::here("data_hetre", "cdref_vers_latin_tot.csv"),
    format = "file"
  ),

  #read.R
  tar_target(name = samples_data, read_samples(samples_file)),
  tar_target(name = identifiants_data, read_identifiants(identifiants_file)),

  # I changed the colomns name from sample file
  tar_target(
    name = sample_data1,
    samples_data |>
      dplyr::select(cd_ref = species, dd_long = "dd long", dd_lat = "dd lat")
  ),

  # I join the two tables
  tar_target(
    name = sample_file_latin,
    sample_data1 |> dplyr::left_join(identifiants_data, by = "cd_ref")
  ),

  #Histo species
  tar_target(
    name = histo_species,
    ggplot2::ggplot(sample_file_latin, ggplot2::aes(x = species)) +
      ggplot2::geom_bar() +
      ggplot2::labs(x = "espèces", y = "nb indiv") +
      ggplot2::aes(fill = species)+
      ggplot2::theme_minimal()
  ),
  tar_target(
    name = histo_png,
    {
      ggplot2::ggsave(
        filename = "images/histo_species.png",
        plot = histo_species,
        width = 8,
        height = 6,
        dpi = 300
      )
      "images/histo_species.png"
    },
    format = "file"
  ),

  # Carte coord
  tar_target(
    name = map_species,
    map_coord(sample_file_latin, dd_long, dd_lat)
  ),
    tar_target(
    name = map_png,
    {
      ggplot2::ggsave(
        filename = "images/map_species.png",
        plot = map_species,
        width = 8,
        height = 6,
        dpi = 300
      )
      "images/map_species.png"
    },
    format = "file"
  ),

  # Créer une liste des espèces contenues dans le csv
  tar_target(name = List_sp, make_List_sp(samples_data)),

  # Générer les shapefiles "points" de chaque espèce à partir des données lat/long
  tar_target(
    name = shapefiles,
    make_shapefiles(samples_data, List_sp),
    format = "file"
  ),

  # Lister les rasters disponibles
  tar_target(
    name = rasters_files,
    list.files(
      here::here("data_hetre", "hetre_10vars"),
      pattern = "\\.asc$",
      full.names = TRUE
    ),
    format = "file"
  ),

  # Stack des rasters contenus dans le dossier des vars enviro
  # tar_target(name = stack_r, stack_r()),
  tar_target(name = stack_r, raster::stack(rasters_files)),

  # Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces
  tar_target(
    name = vars_env_esp,
    make_vars_env_esp(List_sp, shapefiles, stack_r),
    format = "file"
  ),

  # Un tableau par espèce avec tous les indices pour toutes les variables
  tar_target(
    name = ind_vars_env_esp,
    make_ind_vars_env_esp(List_sp, vars_env_esp)
  ),

  # pdf des histogrammes
  tar_target(name = pdf_hist_var_env, make_pdf_hist_var_env(List_sp, vars_env_esp)),

  # png des histogrammes
  tar_target(name = png_hist_var_env, make_png_hist_var_env(List_sp, vars_env_esp))
)
