#' Compute keyword statistics
#'
#' This function computes keyword frequencies and counts how often
#' each keyword appears alone in a text.
#'
#' @param text_keywords A data frame produced by [detect_keywords_regex()]
#' @param id_col Name of the identifier column (default `"id"`)
#'
#' @return A data frame with the columns:
#' - `keyword_found`: the keyword
#' - `n`: number of occurrences
#' - `n_times_alone`: number of times it appeared alone in a text
#' @export
#'
#' @examples
#' df <- data.frame(id = 1:2, text = c("sand and gravel", "reservoir"))
#' kw <- detect_keywords_regex(df, keywords_regex = c("sand", "gravel", "reservoir"))
#' compute_keywords_stats(kw)
compute_keywords_stats <- function(text_keywords, id_col = "id") {
  keyword_alone_in_text <- text_keywords %>%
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
    dplyr::left_join(keyword_alone_in_text, by = "keyword_found")

  oc
}
