#' Build a keyword co-occurrence graph
#'
#' @param oc A data frame produced by [compute_keyword_stats()]
#' @param cooc A data frame produced by [compute_cooc()]
#'
#' @return A `tbl_graph` object (tidygraph)
#' @export
#'
#' @examples
#' df <- data.frame(id = 1:2, text = c("sand and gravel", "reservoir"))
#' kw <- detect_keywords_regex(df, keywords_regex = c("sand", "gravel", "reservoir"))
#' oc <- compute_keyword_stats(kw)
#' cooc <- compute_cooc(kw)
#' g <- build_graph(oc, cooc)
build_graph <- function(oc, cooc) {
  tidygraph::tbl_graph(nodes = oc,
                       edges = cooc,
                       directed = FALSE) %>%
    dplyr::mutate(
      size_occ  = scales::rescale(n, to = c(1, 30)),
      size_alone = scales::rescale(n_times_alone,
                                   to = c(1, 30 * max(oc$n_times_alone, na.rm = TRUE) / max(oc$n, na.rm = TRUE)))
    )
}
