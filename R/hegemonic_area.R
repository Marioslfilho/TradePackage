#'
#'
#'
#'
#'
#' @export

hegemonic_area = function(distance_vector, varies, alpha = 800, u = 400, tau = 600){
  seq_i <- seq(0.01, 1, 0.01)
  seq_j <- seq(0.01, 1, 0.01)

  n <- length(seq_i) * length(seq_j)

  first_vary       <- numeric(n)
  second_vary      <- numeric(n)
  hegemonic_choice <- numeric(n)
  idx <- 1L
  for (i in seq_i) {
    distance_vector[varies[1]] <- i
    for (j in seq_j) {
      distance_vector[varies[2]] <- j
      first_vary[idx]       <- i
      second_vary[idx]      <- j
      hegemonic_choice[idx] <- hegemonic_decision(distance_vector, alpha = alpha,
                                                  u = u, tau = tau)
      idx <- idx + 1L
    }
  }
  plot <- data.frame(first_vary, second_vary, hegemonic_choice) %>%
    ggplot(aes(x = first_vary, y = second_vary, group = hegemonic_choice, color = hegemonic_choice)) +
    geom_path(size = 2, alpha = 1) +
    scale_color_manual(
      values = c(
        "MT" = "#F8766D",
        "B1" = "#56B4E9",
        "B0" = "#009E73"
      )
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      legend.title = element_blank(),
      legend.position = "top"
    )
  return(plot)
}
