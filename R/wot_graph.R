#' Build a keyword co-occurrence graph
#'
#' @param oc A data frame produced by [compute_keyword_stats()]
#' @param cooc A data frame produced by [compute_cooc()]
#'
#' @return A `tbl_graph` object (tidygraph)
#' @export
#'
#' @examples
#' data(data_riches)
#' keywords <- c("diamonds?","gold","pearls?")
#' kw <- wot_keywords(df=wot_riches, keywords)
#' oc <- wot_oc(kw)
#' cooc <- wot_cooc(kw)
#' g <- wot_graph(oc, cooc)
wot_graph <- function(oc, cooc) {
  tidygraph::tbl_graph(nodes = oc,
                       edges = cooc,
                       directed = FALSE) %>%
    dplyr::mutate(
      size_occ  = scales::rescale(n, to = c(1, 30)),
      size_alone = scales::rescale(n_times_alone,
                                   to = c(1, 30 * max(oc$n_times_alone, na.rm = TRUE) / max(oc$n, na.rm = TRUE)))
    )
}
