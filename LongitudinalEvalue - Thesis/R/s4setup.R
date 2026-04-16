#' @export



setClass("SDEconfounderResultYuima",
         slots = list(data = "data.frame"))



setMethod("plot", "SDEconfounderResultYuima", function(x, ...) {
  # Extract the data from the S4 object
  sim_data <- x@data

  # Plot using ggplot2
  ggplot(sim_data, aes(x = time, y = mean_Confounder)) +
    geom_line(color = "blue", size = 1) +  # Plot the mean line
    geom_ribbon(aes(ymin = CIll, ymax = CIul), fill = "lightblue", alpha = 0.3)+
    labs(x = "Time", y = "Confounder Value",
         title = "Confounder with Credibility Intervals") +
    theme_minimal()
})

