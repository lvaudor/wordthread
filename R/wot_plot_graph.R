#' Visualize the keyword co-occurrence graph
#'
#' @param graph A graph object produced by [wot_graph()]
#'
#' @return A `ggraph` plot
#' @export
#'
#' @examples
#' data(data_riches)
#' keywords <- c("diamonds?","gold","pearls?")
#' kw <- wot_keywords(df=wot_riches, keywords)
#' oc <- compute_keyword_stats(kw)
#' cooc <- compute_cooc(kw)
#' g <- wot_graph(oc, cooc)
#' wot_plot_graph(g)
wot_plot_graph <- function(graph) {
  ggraph::ggraph(graph, layout = "fr") +
    ggraph::geom_edge_link(ggplot2::aes(width = n, label = n),
                           color = "light grey", alpha = 0.6) +
    ggraph::geom_node_point(ggplot2::aes(size = n), color = "steelblue") +
    ggraph::geom_node_point(ggplot2::aes(size = n_times_alone), color = "red") +
    ggraph::geom_node_text(ggplot2::aes(label = paste0(keyword_found, " (",
                                              n_times_alone, "+", n - n_times_alone ,")")),
                           size = 4) +
    ggraph::scale_edge_width(range = c(0.2, 2)) +
    ggplot2::theme_void()
}
