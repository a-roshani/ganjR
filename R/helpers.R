# Internal helper functions for ganjR

.ganj_base_url <- "https://api.ganjoor.net/api/ganjoor"

.ganj_get_json <- function(path) {
  if (!startsWith(path, "/")) {
    path <- paste0("/", path)
  }

  url <- paste0(.ganj_base_url, path)
  jsonlite::fromJSON(url, simplifyVector = FALSE)
}

.ganj_pick <- function(x, fields, default = NULL) {
  if (!is.list(x)) {
    return(default)
  }

  nms <- names(x)

  if (is.null(nms)) {
    return(default)
  }

  for (field in fields) {
    index <- which(tolower(nms) == tolower(field))

    if (length(index) > 0) {
      return(x[[index[1]]])
    }
  }

  default
}

.ganj_to_chr <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  if (is.atomic(x)) {
    return(as.character(x[1]))
  }

  NA_character_
}

.ganj_to_int <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_integer_)
  }

  suppressWarnings(as.integer(x[1]))
}

.ganj_default_stopwords <- function() {
  c(
    "\u0648", "\u062F\u0631", "\u0628\u0647", "\u0627\u0632",
    "\u06A9\u0647", "\u0631\u0627", "\u0628\u0627",
    "\u0627\u06CC\u0646", "\u0622\u0646",
    "\u0628\u0631\u0627\u06CC", "\u06CC\u06A9",
    "\u0627\u0648", "\u062A\u0648", "\u0645\u0646",
    "\u0645\u0627", "\u0634\u0645\u0627", "\u0647\u0645",
    "\u0628\u0631", "\u062A\u0627", "\u0646\u0647",
    "\u0686\u0648", "\u0686\u0648\u0646", "\u0632",
    "\u06AF\u0631", "\u0627\u06AF\u0631", "\u0627\u06CC",
    "\u0647\u0631", "\u06CC\u0627", "\u0634\u062F",
    "\u0627\u0633\u062A", "\u0646\u06CC\u0633\u062A",
    "\u0628\u0648\u062F", "\u0628\u0627\u0634\u062F",
    "\u0645\u06CC", "\u0631\u0627\u0633\u062A",
    "\u06A9\u0632", "\u062F\u06AF\u0631",
    "\u0627\u0646\u062F\u0631"
  )
}
