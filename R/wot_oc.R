#' Compute keyword statistics
#'
#' This function computes keyword frequencies and counts how often
#' each keyword appears alone in a text.
#'
#' @param text_keywords A data frame produced by [wot_keywords()]
#' @param id_col Name of the identifier column (default `"id"`)
#'
#' @return A data frame with the columns:
#' - `keyword_found`: the keyword
#' - `n`: number of occurrences
#' - `n_times_alone`: number of times it appeared alone (with no other keyword) in a text
#' @export
#'
#' @examples
#' data(data_riches)
#' keywords <- c("diamonds?","gold","pearls?")
#' kw <- wot_keywords(df=wot_riches, keywords)
#' wot_oc(kw)
wot_oc <- function(text_keywords, id_col = "id") {
  keywords_alone_in_text <- text_keywords %>%
    dplyr::group_by(.data[[id_col]]) %>%
    dplyr::mutate(n_keywords = dplyr::n()) %>%
    dplyr::ungroup() %>%
    dplyr::filter(n_keywords == 1) %>%
    dplyr::group_by(keyword_found) %>%
    dplyr::summarise(n_times_alone = dplyr::n(), .groups = "drop")

  oc <- text_keywords %>%
    dplyr::filter(!is.na(keyword_found)) %>%
    dplyr::group_by(keyword_found) %>%
    dplyr::tally() %>%
    dplyr::left_join(keywords_alone_in_text, by = "keyword_found") %>%
    dplyr::mutate(n_times_alone=dplyr::case_when(is.na(n_times_alone)~0,
                                                 TRUE~n_times_alone)) %>%
    dplyr::arrange(dplyr::desc(n), dplyr::desc(n_times_alone))

  return(oc)
}
