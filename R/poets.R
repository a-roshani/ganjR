#' Get all published poets from Ganjoor
#'
#' Downloads the list of published poets/writers from the public Ganjoor API.
#' The function also creates two useful columns: `poet_slug` and `poet_en`,
#' both extracted from the `fullurl` column by removing the leading slash.
#'
#' @return A tibble with poet metadata, including `poet_id`, `name`,
#'   `nickname`, `poet_en`, `fullurl`, and `rootcatid`.
#'
#' @examples
#' \dontrun{
#' poets <- ganj_poets()
#' head(poets)
#' }
#'
#' @export
#'
ganj_poets <- function() {
  url <- paste0(.ganj_base_url, "/poets")

  raw_data <- jsonlite::fromJSON(url, flatten = TRUE)

  poets <- tibble::as_tibble(raw_data) |>
    dplyr::rename_with(tolower) |>
    dplyr::mutate(
      poet_id = .data$id,
      poet_slug = .data$fullurl |>
        stringr::str_remove("^/") |>
        stringr::str_remove("/$"),
      poet_en = .data$poet_slug,
      source = "Ganjoor",
      api_url = url
    ) |>
    dplyr::relocate(
      dplyr::any_of(c(
        "poet_id", "id", "name", "nickname", "poet_en",
        "fullurl", "rootcatid", "description"
      ))
    )

  poets
}

#' Find a poet by Persian name or English slug
#'
#' Searches a poets table returned by [ganj_poets()]. If `poets` is not
#' supplied, the function downloads the poets table from Ganjoor first.
#'
#' @param query Character string. A Persian name or an English URL slug.
#' @param lang Search language. Use `"fa"` for Persian names and `"en"`
#'   for English slugs such as `"hafez"` or partial strings such as `"haf"`.
#' @param poets Optional poets table returned by [ganj_poets()]. Supplying this
#'   avoids another API call.
#' @param exact Logical. If `TRUE`, require exact matching.
#'
#' @return A tibble containing matching poet records.
#'
#' @examples
#' \dontrun{
#' poets <- ganj_poets()
#' ganj_find_poet("haf", lang = "en", poets = poets)
#' ganj_find_poet("\u062D\u0627\u0641", poets = poets)
#' }
#'
#' @export
#'
ganj_find_poet <- function(query,
                           lang = "fa",
                           poets = NULL,
                           exact = FALSE) {
  query <- stringr::str_squish(as.character(query))

  if (length(query) != 1 || is.na(query) || query == "") {
    stop("Please provide one poet name or poet slug.", call. = FALSE)
  }

  if (!lang %in% c("fa", "en")) {
    stop("lang must be either 'fa' or 'en'.", call. = FALSE)
  }

  if (is.null(poets)) {
    poets <- ganj_poets()
  }

  if (lang == "fa") {
    if (exact) {
      result <- poets |>
        dplyr::filter(.data$name == query | .data$nickname == query)
    } else {
      result <- poets |>
        dplyr::filter(
          stringr::str_detect(.data$name, stringr::fixed(query)) |
            stringr::str_detect(dplyr::coalesce(.data$nickname, ""), stringr::fixed(query))
        )
    }
  } else {
    query_en <- stringr::str_to_lower(query)

    if (exact) {
      result <- poets |>
        dplyr::filter(stringr::str_to_lower(.data$poet_en) == query_en)
    } else {
      result <- poets |>
        dplyr::filter(
          stringr::str_detect(
            stringr::str_to_lower(.data$poet_en),
            stringr::fixed(query_en)
          )
        )
    }
  }

  result <- result |>
    dplyr::select(
      dplyr::any_of(c(
        "poet_id", "id", "name", "nickname", "poet_en",
        "fullurl", "rootcatid", "description", "published", "imageurl",
        "birthyearinlhijri", "validbirthdate", "deathyearinlhijri",
        "validdeathdate", "birthplace", "birthplacelatitude",
        "birthplacelongitude", "deathplace", "deathplacelatitude",
        "deathplacelongitude"
      ))
    )

  if (nrow(result) == 0) {
    message("No poet found.")
  }

  result
}
