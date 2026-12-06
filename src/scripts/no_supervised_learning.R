standardise_data = function(data) {
  model = preProcess(data, method = c("center","scale"))
  return(predict(model,data))
}


plot_tsne_2d = function(tsne2d_df, fig_title="Visualización clustering efectos de la música"){
  
  fig = ggplot(tsne2d_df, aes(x = X, y = Y, color = cluster)) +
    geom_point(size = 1.5) +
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

plot_tsne_3d = function(tsne3d_df, fig_title="Visualización clustering efectos de la música"){
  
  plot_ly(
    tsne3d_df,
    x = ~X, y = ~Y, z = ~Z,
    color = ~cluster,
    type = "scatter3d",
    mode = "markers",
    marker = list(size = 3),
    text = ~paste("Efecto:", efecto),
    hoverinfo = "text+name"
  ) %>%
    layout(
      title = list(text = fig_title,
                   font = list(size = 20)),
      scene = list(
        xaxis = list(title = "t-SNE Dimension 1"),
        yaxis = list(title = "t-SNE Dimension 2"),
        zaxis = list(title = "t-SNE Dimension 3")
      ),
      legend = list(title = list(text = "Cluster"))
    )
}

build_targets_tsne_plots = function(tsne2D, targets_nosup) {
  
  coords = data.frame(
    X = tsne2D$Y[, 1],
    Y = tsne2D$Y[, 2]
  )
  
  plots = lapply(names(targets_nosup), function(target) {
    df = coords
    df$cluster = targets_nosup[[target]]
    return(plot_tsne_2d(df))
  })
  names(plots) = names(targets_nosup)
  
  return (plots)
}


sse_hclust = function(datos, grupos) {
  datos = as.matrix(datos)
  sum(sapply(unique(grupos), function(g) {
    x = datos[grupos == g, , drop = FALSE]
    sum(sweep(x, 2, colMeans(x))^2)
  }))
}