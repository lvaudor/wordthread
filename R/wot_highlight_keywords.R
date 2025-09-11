#' Highlight the keywords in a text
#' @param df A data frame containing at least one text column and one ID column
#' @param id_selected The ID of text to display (single text)
#' @param keywords_regex A character vector of regex patterns representing keywords
#' @param text_col Name of the text column (default `"text"`)
#' @param id_col Name of the identifier column (default `"id"`)
#' @param color the color in which to display the pattern (if html=TRUE)
#' @param html whether to produce an html output (defaults to FALSE)
#' @return The text with keywords highlighted
#' @export
#'
#' @examples
#' data(wot_riches)
#' keywords <- c("diamonds?","gold","pearls?")
#' wot_highlight_keywords(wot_riches, "txt1",keywords)
wot_highlight_keywords=function(df,id_selected, keywords_regex,
                                text_col="text",id_col="id",
                                color="blue",html=FALSE){
  if (!text_col %in% names(df)) stop("The text column does not exist in df")
  if (!id_col %in% names(df)) stop("The ID column does not exist in df")
  text=df %>%
    dplyr::filter(.data[[id_col]]==id_selected) %>%
    dplyr::pull(text_col)
  pattern <- stringr::str_c("\\b(", stringr::str_c(keywords_regex, collapse = "|"), ")\\b")
  if(html){
    result=stringr::str_replace_all(text, pattern,
                                    paste0('<span style="color:',color,';">\\1</span>'))
  }else{result=result=stringr::str_view(text,pattern)}
  return(result)
}
