samples_hetre<-readr::read_csv(here::here ("data_hetre/samples_hetre.csv"))
cdref_vers_latin_tot<-readr::read_csv2(here::here ("data_hetre/cdref_vers_latin_tot.csv"))


samples_hetre_latin<-samples_hetre |> 
  dplyr::select(cd_ref=species, dd_lat="dd long", dd_long="dd lat") |> 
  dplyr::left_join(cdref_vers_latin_tot, by="cd_ref")

