#' plot multinomial model coefficients for a single model
#'
#' @title plot_multinom_coefs
#'
#' @param model_output either model_list$all, model_list$bats, or model_list$rodents
#' @param pretty_labels labels for model predictors
#' @param show_x_label boolean, whether "Odds ratios and 95% CIs" should appear
#' @return 
#' @export
plot_multinom_coefs <- function(model_output, pretty_labels, show_x_label,
                                show_legend) {
  
  # coinfection coefs
  CIs_coinf <- confint(model_output)[-1, , 2]
  model_coefs_coinf <- data.frame(
    beta = coefficients(model_output)[2, -1], 
    ci.lb = CIs_coinf[, 1],
    ci.ub = CIs_coinf[, 2])
  model_coefs_coinf$coef <- pretty_labels
  model_coefs_coinf$model <- "coinfection"
  rownames(model_coefs_coinf) <- NULL
  
  # single infection coefs
  CIs_inf <- confint(model_output)[-1, , 1]
  model_coefs_inf <- data.frame(
    beta = coefficients(model_output)[1, -1], 
    ci.lb = CIs_inf[, 1],
    ci.ub = CIs_inf[, 2])
  model_coefs_inf$coef <- pretty_labels
  model_coefs_inf$model <- "infection"
  rownames(model_coefs_inf) <- NULL
  
  # bind the coefs together
  model_coefs <- dplyr::bind_rows(model_coefs_coinf, model_coefs_inf)
  
  # exponentiate to get ORs
  model_coefs[, 1:3] <- exp(model_coefs[, 1:3])

  # set the order for plotting variables
  model_coefs$coef <- as.factor(model_coefs$coef)
  model_coefs$coef <- factor(model_coefs$coef, levels = rev(pretty_labels))
  
  # set color formatting based on whether CI crosses 1
  list <- c()
  for(i in 1:nrow(model_coefs)){
    if(model_coefs$ci.lb[i] < 1 & model_coefs$ci.ub[i] < 1){
      new_element <- "no"
      list <- c(list, new_element)
    }
    else if(model_coefs$ci.lb[i] > 1 & model_coefs$ci.ub[i] > 1){
      new_element <- "no"
      list <- c(list, new_element)
    }
    else{
      new_element <- "yes"
      list <- c(list, new_element)
    }
  }
  model_coefs$ci_crosses_one <- list
  model_coefs$ci_crosses_one <- as.factor(model_coefs$ci_crosses_one)
  
  mycols <- c("yes" = "darkgray", "no" = "#5e4fa2")
  
  
  coef_plot <- ggplot(model_coefs, 
                      aes(x = coef, color = ci_crosses_one, group = model, 
                          shape = model)) + 
    geom_hline(yintercept = 1, linetype = "dashed", colour = "black") + 
    geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub), 
                  width = 0, linewidth = 1.5, 
                  position = position_dodge(width = -0.7)) + 
    scale_color_manual(values = mycols, guide = "none") + 
    geom_point(aes(y = beta), 
               size = 3, position = position_dodge(width = -0.7)) + 
    coord_flip() + 
    theme_bw(base_size = 12) + 
    labs(x = NULL) + 
    ylab("Odds ratios and 95% CIs") + 
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border = element_blank(),
          axis.text = element_text(color = "black"),
          axis.line = element_line(),
          legend.position = "inside",
          legend.position.inside = c(0.8, 0.2),
          legend.title = element_blank()
          #,scale_y_continuous(limits = c(0, 7.5)
          )

  
  # helps for later plotting
  if(show_x_label == FALSE){
    coef_plot <- coef_plot + ylab("")
  }
  
  if(show_legend == FALSE){
    coef_plot <- coef_plot + theme(legend.position = "none")
  }
  
  return(coef_plot)
  
}