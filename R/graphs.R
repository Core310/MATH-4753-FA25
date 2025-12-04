#' Adds curve ontop of current plot
#' @return added curve
#' @param crv curve to add
#' @export
add_curve = function(crv){
  curve(crv,
        lwd = 2, #how thic
        col = "red",
        add = TRUE#ontop of cur plt
  )
}


#' plot the residuals vs fitted values
#' @param graph graph to put which=1 onto
#' @return added plot
#' @export
QQ_Plot = function(graph){
  #Residuals vs fitted
  plot(graph, which = 1)
}


