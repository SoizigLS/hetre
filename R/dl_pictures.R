#' dl_pictures
#'
#' @param url url de l'image qu'on veut télépcharger
#' @param filename : nom que l'on veut donner à notre fichier image
#' @description
#' Les images sont téléchargées directement dans le folder
#' figurs/images, au format .png
#' 
#'
#'
  dl_pictures <- function(url, filename) {
    # Télécharger l'image temporairement
    temp_file <- tempfile()

    response <- httr2::request(url) |>
      httr2::req_perform()

    httr2::resp_body_raw(response) |>
      writeBin(temp_file)

    # Lire et convertir l'image en PNG
    img <- magick::image_read(temp_file)

    # Construire le chemin de destination
    output_file <- file.path(
      here::here ("figures/images"),
      paste0(filename, ".png")
    )

    # Enregistrer au format PNG
    magick::image_write(
      img,
      path = output_file,
      format = "png"
    )

    # Supprimer le fichier temporaire
    unlink(temp_file)

    message("Image enregistrée : ", output_file)

    invisible(output_file)
  }
