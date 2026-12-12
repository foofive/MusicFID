standardise_data = function(data) {
  model = preProcess(data, method = c("center","scale"))
  return(predict(model,data))
}


plot_tsne_2d = function(tsne2d_df, fig_title="Visualización clustering efectos de la música",
                        color_title = "Cluster", title_size = 20){

  fig = ggplot(tsne2d_df, aes(x = X, y = Y, color = cluster)) +
    geom_point(size = 1.5) +
    labs(
      title = fig_title,
      x = "t-SNE Dimension 1",
      y = "t-SNE Dimension 2",
      color = color_title
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = title_size)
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

# Una gráfica t-SNE por variable objetivo, coloreada con sus valores reales
build_targets_tsne_plots = function(tsne2D, targets_nosup, title_size = 20) {

  coords = data.frame(
    X = tsne2D$Y[, 1],
    Y = tsne2D$Y[, 2]
  )

  plots = lapply(names(targets_nosup), function(target) {
    df = coords
    df$cluster = targets_nosup[[target]]
    fig = plot_tsne_2d(df, paste("Valores reales:", target),
                       color_title = target, title_size = title_size)
    if (is.numeric(df$cluster)) {
      fig = fig + scale_color_viridis_c()
    }
    return(fig)
  })
  names(plots) = names(targets_nosup)

  return (plots)
}

# Las 7 gráficas enfrentadas: clusters de K-means, clusters del jerárquico
# y los valores reales de cada objetivo, todas sobre la misma proyección t-SNE
plot_clusters_vs_targets = function(tsne2D, km_clusters, hc_clusters, targets) {

  coords = data.frame(X = tsne2D$Y[, 1], Y = tsne2D$Y[, 2])

  km_fig = plot_tsne_2d(cbind(coords, cluster = factor(km_clusters)),
                        "Clusters K-means", title_size = 12)
  hc_fig = plot_tsne_2d(cbind(coords, cluster = factor(hc_clusters)),
                        "Clusters jerárquico", title_size = 12)

  plots = c(list(km_fig, hc_fig),
            build_targets_tsne_plots(tsne2D, targets, title_size = 12))

  gridExtra::grid.arrange(grobs = plots, ncol = 2)
}


sse_hclust = function(datos, grupos) {
  datos = as.matrix(datos)
  sum(sapply(unique(grupos), function(g) {
    x = datos[grupos == g, , drop = FALSE]
    sum(sweep(x, 2, colMeans(x))^2)
  }))
}

# SSE y silhouette medio de K-means para cada k
kmeans_k_metrics = function(data, ks, distances, nstart = 25) {
  sapply(ks, function(k) {
    km = kmeans(data, centers = k, nstart = nstart, iter.max = 50)
    c(sse = km$tot.withinss,
      sil = mean(silhouette(km$cluster, distances)[, 3]))
  })
}

# SSE y silhouette medio del jerárquico para cada corte k del árbol
hclust_k_metrics = function(data, tree, ks, distances) {
  sapply(ks, function(k) {
    grupos = cutree(tree, k = k)
    c(sse = sse_hclust(data, grupos),
      sil = mean(silhouette(grupos, distances)[, 3]))
  })
}

# Método del codo (SSE, eje izquierdo) y silhouette (eje derecho) en la misma
# gráfica. Marca en rojo el k con mayor silhouette y lo devuelve
plot_elbow_silhouette = function(ks, sse, sil, main = NULL) {
  par(mar = c(5, 5, 4, 5))

  plot(ks, sse, type = "b", pch = 16, cex = 1.3,
       xlab = "Número de clusters (k)", ylab = "SSE",
       xlim = range(ks), ylim = c(0, max(sse)),
       xaxt = "n", main = main)
  axis(side = 1, at = ks[ks %% 2 == 0])

  par(new = TRUE)
  plot(ks, sil, type = "b", pch = 1, cex = 1.3,
       axes = FALSE, xlab = "", ylab = "",
       xlim = range(ks), ylim = range(sil, na.rm = TRUE))
  axis(side = 4)
  mtext("Coeficiente de silhouette", side = 4, line = 3)

  best_k = ks[which.max(sil)]
  abline(v = best_k, col = "red", lty = 2)

  legend("topright",
         legend = c("SSE", "Silhouette"),
         pch = c(16, 1), lty = 1, bty = "o")

  invisible(best_k)
}

# Índice de Rand ajustado: 1 = particiones idénticas, ~0 = coincidencia al azar
adjusted_rand_index = function(a, b) {
  tab = table(a, b)
  comb2 = function(x) sum(choose(x, 2))
  index = comb2(tab)
  rows = comb2(rowSums(tab))
  cols = comb2(colSums(tab))
  expected = rows * cols / choose(sum(tab), 2)
  (index - expected) / ((rows + cols) / 2 - expected)
}

# Para cada objetivo: ARI frente a los clusters y p-valor de un contraste que
# comprueba si la distribución del objetivo cambia entre clusters
# (Kruskal-Wallis para los niveles 0-10, chi-cuadrado para Music.effects)
compare_clusters_with_targets = function(km_clusters, hc_clusters, targets) {

  p_value = function(target, clusters) {
    if (is.numeric(target)) {
      kruskal.test(target, factor(clusters))$p.value
    } else {
      suppressWarnings(chisq.test(table(clusters, target))$p.value)
    }
  }

  res = lapply(names(targets), function(t) {
    data.frame(
      Objetivo = t,
      ARI_kmeans = adjusted_rand_index(km_clusters, targets[[t]]),
      p_kmeans = p_value(targets[[t]], km_clusters),
      ARI_jerarquico = adjusted_rand_index(hc_clusters, targets[[t]]),
      p_jerarquico = p_value(targets[[t]], hc_clusters)
    )
  })
  res = do.call(rbind, res)
  res[, -1] = round(res[, -1], 3)
  return(res)
}

# Tamaño, nivel medio de cada trastorno y % de "Improve" en cada cluster
summarise_targets_by_cluster = function(clusters, targets) {
  targets %>%
    mutate(Cluster = factor(clusters)) %>%
    group_by(Cluster) %>%
    summarise(n = n(),
              across(c(Anxiety, Depression, Insomnia, OCD), ~ round(mean(.x), 2)),
              Pct_improve = round(mean(Music.effects == "Improve") * 100, 1))
}

# Mapa de calor de cuántas personas de cada género favorito caen en cada cluster
plot_clusters_vs_genre = function(clusters, genre, fig_title) {
  as.data.frame(table(Cluster = factor(clusters), Genero = genre)) %>%
    ggplot(aes(x = Cluster, y = Genero, fill = Freq)) +
    geom_tile(color = "white") +
    geom_text(aes(label = ifelse(Freq > 0, Freq, "")), size = 3) +
    scale_fill_gradient(low = "white", high = "steelblue") +
    labs(title = fig_title, x = "Cluster", y = "Género favorito", fill = "Personas") +
    theme_minimal()
}
