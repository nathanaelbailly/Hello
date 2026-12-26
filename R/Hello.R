#' Hello World
#'
#' @description Displays a greeting in the selected language.
#'
#' @usage hello(who, lang = "EN", LangData = Hello::language)
#'
#' @param who A character string containing the person's name.
#' @param lang A character string containing the language code.
#' @param LangData A data frame with two character columns
#' containing language codes and corresponding greetings.
#'
#' @return a character vector with personalized "hello" message.
#'
#' @examples
#' hello("Julie")
#' hello("Julie", lang = "FR")
#' hello("Julie", lang = "PT")
#' hello("Julie", lang = "PT", LangData = data.frame("pt","Ola"))
#' hello(25) |> try() # error
#'
#' @export

hello <- function(who, lang = "EN", LangData = Hello::language) {
  if (!is.character(who) || !(length(who) == 1)) {
    stop("Please enter a valid 'who'; see ?hello")
  }
  if (!is.character(lang) || !(length(lang) == 1)) {
    stop("Please enter a valid 'lang'; see ?hello")
  }
  if (!is.data.frame(LangData) || !(ncol(LangData) == 2)) {
    stop("Please enter a valid 'LangData'; see ?hello")
  }
  colnames(LangData) <- c("code", "hello")
  if (!is.character(LangData$code) || !is.character(LangData$hello)) {
    stop("Please enter a valid ''LangData'; see ?hello")
  }
  llang <- tolower(lang)
  LangData$code <- tolower(LangData$code)
  hello <- subset(LangData, LangData$code == llang)[1, 2]
  ifelse(
    !is.na(hello),
    stringr::str_c(hello, ", ", who, "!", sep = ""),
    stringr::str_c("Sorry, ", who, ", ", "your language ", "('", lang, "') ", "is not available!", sep = "")
  ) |> cat()
}
