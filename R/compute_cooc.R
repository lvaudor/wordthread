#' Compute keyword co-occurrences
#'
#' This function creates a co-occurrence table of keywords across texts.
#'
#' @param text_keywords A data frame produced by [detect_keywords_regex()]
#' @param id_col Name of the identifier column (default `"id"`)
#'
#' @return A data frame with the columns `name1`, `name2`, and `n` (co-occurrence frequency)
#' @export
#'
#' @examples
#' df <- data.frame(id = 1:2, text = c("sand and gravel", "reservoir"))
#' kw <- detect_keywords_regex(df, keywords_regex = c("sand", "gravel", "reservoir"))
#' compute_cooc(kw)
compute_cooc <- function(text_keywords, id_col = "id") {
  text_keywords %>%
    dplyr::filter(!is.na(keyword_found)) %>%
    dplyr::group_by(.data[[id_col]]) %>%
    dplyr::mutate(n = dplyr::n()) %>%
    dplyr::filter(n >= 2) %>%
    dplyr::summarise(pairs = tidyr::crossing(name1 = keyword_found,
                                             name2 = keyword_found), .groups = "drop") %>%
    dplyr::group_by(name1 = pairs$name1, name2 = pairs$name2) %>%
    dplyr::tally() %>%
    dplyr::filter(name1 != name2)
}
