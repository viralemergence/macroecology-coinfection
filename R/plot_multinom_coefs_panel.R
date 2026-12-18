#' plot multinomial model coefficients
#'
#' @title plot_multinom_coefs_panel
#'
#' @param model_list
#'
#' @return 
#' @export
plot_multinom_coefs_panel <- function(model_list){
  
  p1 <- plot_multinom_coefs(model_output = model_list$all, 
                            pretty_labels = c("Southeast Asia", "Anseriformes", 
                                              "Eulipotyphla", "Rodentia",
                                              "male", "subadult", "juvenile", 
                                              "# virus groups tested",
                                              "# specimen types"),
                            show_x_label = FALSE, show_legend = TRUE)
  
  p2 <- plot_multinom_coefs(model_output = model_list$bats, 
                            pretty_labels = c("Southeast Asia", "Molossidae",
                                              "Pteropodidae", "Rhinolophidae", 
                                              "Rhinopomatidae",
                                              "Vespertilionidae", "male",
                                              "subadult", "juvenile",
                                              "cave-roosting",
                                              "# virus groups tested",
                                              "# specimen types"),
                            show_x_label = FALSE, show_legend = FALSE)
  
  p3 <- plot_multinom_coefs(model_output = model_list$rodents, 
                            pretty_labels = c("male", "subadult/juvenile",
                                              "wild in captivity",
                                              "# virus groups tested",
                                              "# specimen types"),
                         show_x_label = TRUE, show_legend = FALSE)
  
  coefs_panel <- (p1 / p2 / p3) #+
  #plot_layout(axes = "collect")
  
  return(coefs_panel)
}