#' Visualize the keyword co-occurrence graph
#'
#' @param graph A graph object produced by [build_graph()]
#'
#' @return A `ggraph` plot
#' @export
#'
#' @examples
#' df <- data.frame(id = 1:2, text = c("sand and gravel", "reservoir"))
#' kw <- detect_keywords_regex(df, keywords_regex = c("sand", "gravel", "reservoir"))
#' oc <- compute_keyword_stats(kw)
#' cooc <- compute_cooc(kw)
#' g <- build_graph(oc, cooc)
#' plot_graph(g)
plot_graph <- function(graph) {
  ggraph::ggraph(graph, layout = "fr") +
    ggraph::geom_edge_link(aes(width = n, label = n),
                           color = "light grey", alpha = 0.6, repel = TRUE) +
    ggraph::geom_node_point(aes(size = I(size_occ)), color = "steelblue") +
    ggraph::geom_node_point(aes(size = I(size_alone)), color = "red") +
    ggraph::geom_node_text(aes(label = paste0(keyword_found, " (",
                                              n_times_alone, "+", n - n_times_alone ,")")),
                           repel = TRUE, size = 4) +
    ggplot2::theme_void()
}
