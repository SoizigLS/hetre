library(targets)
library(tarchetypes)

tar_source()

list(

  # vérifier les data
  tar_target(
    name = samples_file, 
    "data_hetre/samples_hetre.csv",
    format = "file"
  ),

    tar_target(
    name = identifiants_file, 
    "data_hetre/cdref_vers_latin_tot.csv",
    format = "file"
  ),
  
  
  #read.R
  tar_target(samples_data, read_samples(samples_file)), 
  tar_target(identifiants_data, read_identifiants(identifiants_file))
  
  #transform.R  --> SOIZIG
  tar_target(..., func(samples_data))