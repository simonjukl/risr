# Only letters and digits, so that case, accents and punctuation do not matter.
clean_text <- function(x) {
  x |>
    str_remove_all("<[^>]+>") |>
    str_replace_all("&amp;|&", " and ") |>
    stringi::stri_trans_general("Any-Latin; Latin-ASCII") |>
    str_to_lower() |>
    str_remove_all("[^a-z0-9]") |>
    na_if("")
}
