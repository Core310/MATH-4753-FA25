

#' Shiny mle
#' @returns app
#' @export
#' @example
#' /dontrun{shinymle()}
shinymle<- function(){
  shiny::runApp(system.file("SHINY"),package="mkdir",launch.browser = TRUE)

}
