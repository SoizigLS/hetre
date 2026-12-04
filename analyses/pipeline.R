library(targets)
library(tarchetypes)
library(ggplot2)

tar_source()

list(
  # vérifier les data
  tar_target(samples_file, 
    readr::read_csv("data_hetre/cdref_vers_latin_tot.csv"),
    format = "file"
  ),

  tar_target(
    name = identifiants_file,
    readr::read_csv("data_hetre/samples_hetre.csv"),
    format = "file"
  ),

  #read.R
  tar_target(samples_data, read_samples(samples_file)),
  tar_target(identifiants_data, read_identifiants(identifiants_file)),

  # I changed the colomns name from sample file
  tar_target(
    sample_data1,
    samples_data |>
      dplyr::select(cd_ref = species, dd_long = "dd long", dd_lat = "dd lat")
  ),

  # I join the two tables
  tar_target(
    sample_file_latin,
    sample_data1 |> dplyr::left_join(identifiants_data, by = "cd_ref")
  ),

  #Histo species
  tar_target(
    histo_species,
    ggplot2::ggplot(sample_file_latin, aes(x = species)) + 
      ggplot2::geom_bar()+
      ggplot2::labs(x = "espèces", y = "nb indiv") + ggplot2:
      ggplot2::theme_minimal()
  )
)
