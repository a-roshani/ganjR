#' Download poems/verses for one poet
#'
#' Finds a poet by Persian name, English slug, or `poet_id`, then walks through
#' the poet's Ganjoor category tree and downloads poem lines/verses.
#'
#' @param query Optional character string. Persian name or English slug.
#' @param lang Search language for `query`. Use `"fa"` or `"en"`.
#' @param poet_id Optional numeric poet ID from Ganjoor.
#' @param poets Optional poets table returned by [ganj_poets()]. Supplying this
#'   avoids another API call for the poet list.
#' @param max_poems Maximum number of poems to download. Use `Inf` to download
#'   all poems found under the poet's root category.
#' @param selection Selection method when `max_poems` is finite. Use `"first"`
#'   for Ganjoor order or `"random"` for a random sample.
#' @param seed Optional random seed used when `selection = "random"`.
#' @param sleep Number of seconds to pause between API calls.
#' @param verbose Logical. If `TRUE`, print progress messages.
#'
#' @return A tibble where each row is one line/verse of a poem.
#'
#' @examples
#' \dontrun{
#' poets <- ganj_poets()
#' hafez <- ganj_author_poems("haf", lang = "en", poets = poets, max_poems = 3)
#' head(hafez)
#' }
#'
#' @export
#'
ganj_author_poems <- function(query = NULL,
                              lang = "fa",
                              poet_id = NULL,
                              poets = NULL,
                              max_poems = 5,
                              selection = c("first", "random"),
                              seed = NULL,
                              sleep = 0.1,
                              verbose = FALSE) {
  selection <- match.arg(selection)

  if (is.null(poets)) {
    poets <- ganj_poets()
  }

  if (!is.null(poet_id)) {
    poet_id <- suppressWarnings(as.integer(poet_id))

    if (length(poet_id) != 1 || is.na(poet_id)) {
      stop("poet_id must be one numeric value.", call. = FALSE)
    }

    poet_info <- poets |>
      dplyr::filter(.data$poet_id == poet_id | .data$id == poet_id)
  } else {
    if (is.null(query)) {
      stop("Please provide either query or poet_id.", call. = FALSE)
    }

    poet_info <- ganj_find_poet(query = query, lang = lang, poets = poets)
  }

  if (nrow(poet_info) == 0) {
    stop("No poet found.", call. = FALSE)
  }

  if (nrow(poet_info) > 1) {
    message("More than one poet found. Using the first match:")
    print(poet_info |>
      dplyr::select(dplyr::any_of(c("poet_id", "name", "poet_en", "rootcatid"))))
    poet_info <- poet_info[1, ]
  }

  selected_poet_id <- poet_info$poet_id[1]
  selected_poet_name <- poet_info$name[1]
  selected_poet_en <- poet_info$poet_en[1]
  rootcatid <- poet_info$rootcatid[1]

  if (is.na(rootcatid)) {
    stop("The selected poet does not have a valid rootcatid.", call. = FALSE)
  }

  if (verbose) {
    message("Selected poet: ", selected_poet_name)
    message("poet_id: ", selected_poet_id)
    message("rootcatid: ", rootcatid)
  }

  poem_index <- tibble::tibble()

  read_category <- function(cat_id) {
    if (verbose) {
      message("Reading category: ", cat_id)
    }

    Sys.sleep(sleep)

    raw <- .ganj_get_json(paste0("/cat/", cat_id, "?poems=true"))
    cat_obj <- .ganj_pick(raw, c("cat", "category"), default = raw)

    cat_title <- .ganj_to_chr(.ganj_pick(cat_obj, c("title", "name")))
    current_cat_id <- .ganj_to_int(.ganj_pick(cat_obj, c("id", "catid")))

    poems_raw <- .ganj_pick(cat_obj, c("poems", "poemlist", "poemList"), default = list())

    if (length(poems_raw) > 0) {
      poems_here <- dplyr::bind_rows(lapply(poems_raw, function(p) {
        tibble::tibble(
          poem_id = .ganj_to_int(.ganj_pick(p, c("id", "poemid", "poemId"))),
          poem_title = .ganj_to_chr(.ganj_pick(p, c("title", "fulltitle", "fullTitle", "plaintitle"))),
          poem_url = .ganj_to_chr(.ganj_pick(p, c("fullurl", "fullUrl", "url"))),
          cat_id = current_cat_id,
          cat_title = cat_title
        )
      }))

      poem_index <<- dplyr::bind_rows(poem_index, poems_here)
    }

    children_raw <- .ganj_pick(cat_obj, c("children", "cats", "categories"), default = list())

    if (length(children_raw) > 0) {
      for (child in children_raw) {
        child_id <- .ganj_to_int(.ganj_pick(child, c("id", "catid", "catId")))
        if (!is.na(child_id)) {
          read_category(child_id)
        }
      }
    }
  }

  read_category(rootcatid)

  poem_index <- poem_index |>
    dplyr::filter(!is.na(.data$poem_id)) |>
    dplyr::distinct(.data$poem_id, .keep_all = TRUE)

  if (nrow(poem_index) == 0) {
    stop("No poems found for this poet.", call. = FALSE)
  }

  if (is.finite(max_poems)) {
    max_poems <- as.integer(max_poems)

    if (max_poems < 1) {
      stop("max_poems must be at least 1 or Inf.", call. = FALSE)
    }

    if (selection == "random") {
      if (!is.null(seed)) {
        set.seed(seed)
      }
      poem_index <- poem_index |>
        dplyr::slice_sample(n = min(max_poems, dplyr::n()))
    } else {
      poem_index <- poem_index |>
        dplyr::slice_head(n = max_poems)
    }
  }

  if (verbose) {
    message("Number of selected poems: ", nrow(poem_index))
  }

  all_verses <- dplyr::bind_rows(lapply(seq_len(nrow(poem_index)), function(i) {
    poem_id_i <- poem_index$poem_id[i]

    if (verbose) {
      message("Downloading poem ", i, " of ", nrow(poem_index), " | poem_id: ", poem_id_i)
    }

    Sys.sleep(sleep)

    raw <- tryCatch(
      .ganj_get_json(paste0("/poem/", poem_id_i)),
      error = function(e) NULL
    )

    if (is.null(raw)) {
      return(tibble::tibble())
    }

    poem_obj <- .ganj_pick(raw, c("poem"), default = raw)
    verses_raw <- .ganj_pick(poem_obj, c("verses", "couplets", "lines"), default = list())

    if (length(verses_raw) == 0) {
      return(tibble::tibble())
    }

    dplyr::bind_rows(lapply(verses_raw, function(v) {
      tibble::tibble(
        poet_id = selected_poet_id,
        poet_name = selected_poet_name,
        poet_en = selected_poet_en,
        rootcatid = rootcatid,
        poem_id = poem_id_i,
        poem_title = poem_index$poem_title[i],
        poem_url = poem_index$poem_url[i],
        cat_id = poem_index$cat_id[i],
        cat_title = poem_index$cat_title[i],
        verse_id = .ganj_to_int(.ganj_pick(v, c("id", "verseid", "verseId"))),
        v_order = .ganj_to_int(.ganj_pick(v, c("vorder", "vOrder", "order"))),
        position = .ganj_to_chr(.ganj_pick(v, c("position", "verseposition", "versePosition"))),
        text = .ganj_to_chr(.ganj_pick(v, c("text", "verse", "line")))
      )
    }))
  }))

  all_verses |>
    dplyr::filter(!is.na(.data$text), .data$text != "")
}
