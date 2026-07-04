test_that("ganj_find_poet works with a local poets table", {
  poets <- tibble::tibble(
    poet_id = c(1L, 2L),
    id = c(1L, 2L),
    name = c("\u062D\u0627\u0641\u0638", "\u0641\u0631\u062F\u0648\u0633\u06CC"),
    nickname = c("\u062D\u0627\u0641\u0638", "\u0641\u0631\u062F\u0648\u0633\u06CC"),
    poet_en = c("hafez", "ferdousi"),
    fullurl = c("/hafez", "/ferdousi"),
    rootcatid = c(10L, 20L),
    description = c(NA_character_, NA_character_)
  )

  out <- ganj_find_poet("haf", lang = "en", poets = poets)
  expect_equal(out$name[1], "\u062D\u0627\u0641\u0638")
})
