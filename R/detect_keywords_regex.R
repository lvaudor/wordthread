#' Detect keywords in text using regular expressions
#'
#' This function searches each text for the presence of user-defined regex keywords.
#'
#' @param df A data frame containing at least one text column and one ID column
#' @param text_col Name of the text column (default `"text"`)
#' @param keywords_regex A character vector of regex patterns representing keywords
#' @param id_col Name of the identifier column (default `"id"`)
#'
#' @return A data frame with two columns: `id_col` and `keyword_found`
#' @export
#'
#' @examples
#' df <- data.frame(id = 1:2, text = c("sand and gravel", "water reservoir"))
#' detect_keywords_regex(df, keywords_regex = c("sand", "reservoir"))
detect_keywords_regex <- function(df, text_col="text", keywords_regex, id_col = "id") {
  if (!text_col %in% names(df)) stop("The text column does not exist in df")
  if (!id_col %in% names(df)) stop("The ID column does not exist in df")

  pattern <- stringr::str_c("\\b(", stringr::str_c(keywords_regex, collapse = "|"), ")\\b")

  df %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      keyword_found = list(
        keywords_regex[sapply(keywords_regex,
                              function(k) stringr::str_detect(.data[[text_col]],
                                                              stringr::str_c("\\b", k, "\\b")))]
      )
    ) %>%
    tidyr::unnest(keyword_found) %>%
    dplyr::filter(!is.na(keyword_found)) %>%
    dplyr::select(dplyr::all_of(id_col), keyword_found)
}
