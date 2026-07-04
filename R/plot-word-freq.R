#' Plot word frequencies
#'
#' Creates a bar plot of the most frequent words in a Ganjoor text data frame.
#'
#' @param data A data frame containing a text column, usually returned by
#'   [ganj_author_poems()].
#' @param n Number of top words to display. Default is 20.
#' @param min_chars Minimum number of characters for words to keep. Default is 2.
#' @param stopwords Optional character vector of words to remove.
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontrun{
#' poets <- ganj_poets()
#'
#' hafez_poems <- ganj_author_poems(
#'   query = "haf",
#'   lang = "en",
#'   poets = poets,
#'   max_poems = 5
#' )
#'
#' ganj_plot_word_freq(hafez_poems, n = 20)
#' }
#'
#' @export
ganj_plot_word_freq <- function(data,
                                n = 20,
                                min_chars = 2,
                                stopwords = NULL) {
  
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }
  
  if (!"text" %in% names(data)) {
    stop("data must contain a column named 'text'.", call. = FALSE)
  }
  
  freq <- ganj_word_freq(
    x = data,
    n = n,
    min_chars = min_chars,
    stopwords = stopwords
  )
  
  if (nrow(freq) == 0) {
    stop("No words available to plot.", call. = FALSE)
  }
  
  ggplot2::ggplot(
    freq,
    ggplot2::aes(
      x = stats::reorder(.data$word, .data$n),
      y = .data$n
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(
      x = "Word",
      y = "Frequency",
      title = "Most frequent words"
    ) +
    ggplot2::theme_minimal()
}