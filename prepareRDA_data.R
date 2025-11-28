library(usethis)

#' non-numeric value exist here
MTBE = read.csv("data-raw/MTBE.csv")

#' non-numeric value exist here
ddt    = read.csv("data-raw/DDT.csv")
#' all numeric values
spruce = read.csv("data-raw/SPRUCE.csv")
#' all numeric values
epagas = read.csv("data-raw/EPAGAS.csv")
#' eq
EARTHQUAKE = read.csv("data-raw/EARTHQUAKE.csv")
#'gobi daught
GOBIANTS = read.csv("data-raw/GOBIANTS.csv")
#' gal2
GALAXY2 = read.csv("data-raw/GALAXY2.csv")
#' gal2
SWEDEFECTS = read.csv("data-raw/SWDEFECTS.csv")
#' gal2
VOLTAGE = read.csv("data-raw/VOLTAGE.csv")

usethis::use_data(ddt,
                  spruce,
                  epagas,
                  MTBE,
                  EARTHQUAKE,
                  GOBIANTS,
                  GALAXY2,
                  SWEDEFECTS,
                  VOLTAGE,
                  overwrite = TRUE)
