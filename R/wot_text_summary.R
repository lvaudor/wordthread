#' Compute keyword statistics
#'
#' This function computes keyword frequencies and counts how often
#' each keyword appears alone in a text.
#'
#' @param df A data frame containing at least one text column and one ID column
#' @param kw data frame produced by [wot_keywords()]
#' @return A data frame with the columns:
#' - `id`: the text id
#' - `keywords`: the concatenated keywords found in text
#' - `n`: number of distinct keywords in text
#' @export
#'
#' @examples
#' data(wot_riches)
#' keywords <- c("diamonds?","gold","pearls?")
#' kw=wot_keywords(df=wot_riches,keywords)
#' wot_text_summary(wot_riches, kw)
wot_text_summary=function(df,kw){
  df=df %>%
    dplyr::filter(id %in% kw$id)
  kw %>%
    dplyr::group_by(id) %>%
    dplyr::summarise(keywords=paste0(keyword_found,collapse="; "),
                     n=dplyr::n()) %>%
    dplyr::arrange(desc(n))
}
