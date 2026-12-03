#### csv ####
read_samples <- function(
    file = here::here("data_hetre", "samples_hetre.csv")
) {
  suppressMessages(
    readr::read_csv(file)
  )
}
  
read_identifiants <- function(
    file = here::here("data_hetre", "cdref_vers_latin_tot.csv")
) {
  suppressMessages(
    readr::read_csv2(file)
  )
})

#### raster ####
read_raster_zones_hum <- function(
    file = here::here("data_hetre", "hetre_10vars", "ACO_zones_hum.asc")
) {
  suppressMessages(
    raster::raster(file)
  )
})

read_raster_arid <- function(
    file = here::here("data_hetre", "hetre_10vars", "CGIAR-CSI_arid.asc")
) {
  suppressMessages(
    raster::raster(file)
  )
})