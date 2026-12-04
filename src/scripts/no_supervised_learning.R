standardise_data = function(data) {
  model = preProcess(data, method = c("center","scale"))
  return(predict(model,data))
}


plot_tsne_2d = function(tsne2d_df, fig_title="Visualización clustering efectos de la música"){
  colors = c("#5080F0", "#00954C")
  
  fig = ggplot(tsne2d_df, aes(x = X, y = Y, color = cluster)) +
    geom_point(size = 1.5) +
    scale_color_manual(values = colors) +
    labs(
      title = fig_title,
      x = "t-SNE Dimension 1",
      y = "t-SNE Dimension 2",
      color = "Cluster"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 20)
    )
  return(fig)
}