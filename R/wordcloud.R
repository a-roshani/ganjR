#' Create a word-frequency table from Ganjoor text
#'
#' Tokenizes Persian text from a character vector or from a tibble returned by
#' [ganj_author_poems()] and returns the most frequent words.
#'
#' @param x A character vector or a data frame containing a text column.
#' @param text_col Name of the text column when `x` is a data frame.
#' @param n Number of words to return.
#' @param stopwords Optional character vector of words to remove. If `NULL`, a
#'   small default Persian stopword list is used.
#' @param min_chars Minimum number of characters for a token to be kept.
#'
#' @return A tibble with columns `word` and `n`.
#'
#' @examples
#' \dontrun{
#' poems <- ganj_author_poems("haf", lang = "en", max_poems = 5)
#' ganj_word_freq(poems, n = 20)
#' }
#'
#' @export
#'
ganj_word_freq <- function(x,
                           text_col = "text",
                           n = 50,
                           stopwords = NULL,
                           min_chars = 2) {
  if (is.data.frame(x)) {
    if (!text_col %in% names(x)) {
      stop("text_col was not found in x.", call. = FALSE)
    }
    text <- x[[text_col]]
  } else {
    text <- x
  }

  text <- text[!is.na(text)]
  text <- paste(text, collapse = " ")

  text <- stringr::str_replace_all(text, "\u064A", "\u06CC")
  text <- stringr::str_replace_all(text, "\u0643", "\u06A9")
  text <- stringr::str_replace_all(text, "[[:punct:][:digit:]]+", " ")
  text <- stringr::str_replace_all(text, "[\u060C\u061B\u061F\u00AB\u00BB\u0640]+", " ")
  text <- stringr::str_squish(text)

  words <- unlist(strsplit(text, "\\s+"), use.names = FALSE)
  words <- words[!is.na(words) & words != ""]
  words <- words[nchar(words) >= min_chars]

  if (is.null(stopwords)) {
    stopwords <- .ganj_default_stopwords()
  }

  words <- words[!words %in% stopwords]

  if (length(words) == 0) {
    return(tibble::tibble(word = character(), n = integer()))
  }

  tibble::tibble(word = words) |>
    dplyr::count(.data$word, sort = TRUE, name = "n") |>
    dplyr::slice_head(n = n)
}

#' Draw a word cloud from Ganjoor text
#'
#' Creates a basic word cloud from a character vector or a data frame returned
#' by [ganj_author_poems()]. The function invisibly returns the word-frequency
#' table used for the plot.
#'
#' @param x A character vector or a data frame containing a text column.
#' @param text_col Name of the text column when `x` is a data frame.
#' @param max_words Maximum number of words to display.
#' @param stopwords Optional character vector of words to remove.
#' @param min_chars Minimum number of characters for a token to be kept.
#' @param random_order Logical. If `FALSE`, more frequent words are plotted first.
#' @param ... Additional arguments passed to [wordcloud::wordcloud()].
#'
#' @return Invisibly returns a tibble with columns `word` and `n`.
#'
#' @examples
#' \dontrun{
#' poems <- ganj_author_poems("haf", lang = "en", max_poems = 5)
#' ganj_wordcloud(poems)
#' }
#'
#' @export
#'
ganj_wordcloud <- function(x,
                           text_col = "text",
                           max_words = 100,
                           stopwords = NULL,
                           min_chars = 2,
                           random_order = FALSE,
                           ...) {
  freq <- ganj_word_freq(
    x = x,
    text_col = text_col,
    n = max_words,
    stopwords = stopwords,
    min_chars = min_chars
  )

  if (nrow(freq) == 0) {
    stop("No words available for word cloud after filtering.", call. = FALSE)
  }

  wordcloud::wordcloud(
    words = freq$word,
    freq = freq$n,
    max.words = max_words,
    random.order = random_order,
    ...
  )

  invisible(freq)
}
