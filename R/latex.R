# Conversion between LaTeX in .bib files and clean UTF-8 in the table.

# Characters with a special meaning in LaTeX. While a text is being read, they
# are replaced by characters from the private use area of Unicode, so that an
# escaped brace is not taken for a real one.
latex_specials <- c(
  "\\" = "\\textbackslash{}", "{" = "\\textbraceleft{}", "}" = "\\textbraceright{}",
  "&" = "\\&", "%" = "\\%", "$" = "\\$", "#" = "\\#", "_" = "\\_",
  "~" = "\\textasciitilde{}", "^" = "\\textasciicircum{}", "\u00a0" = "~"
)
protected_specials <- c("\\" = "\ue000", "{" = "\ue001", "}" = "\ue002", "~" = "\ue003")

latex_symbols <- c(
  ss = "\u00df", o = "\u00f8", O = "\u00d8", l = "\u0142", L = "\u0141",
  ae = "\u00e6", AE = "\u00c6", oe = "\u0153", OE = "\u0152", aa = "\u00e5",
  AA = "\u00c5", dh = "\u00f0", DH = "\u00d0", th = "\u00fe", TH = "\u00de",
  dj = "\u0111", DJ = "\u0110", i = "\u0131", j = "\u0237",
  textendash = "\u2013", textemdash = "\u2014", ldots = "\u2026", dots = "\u2026",
  textquoteleft = "\u2018", textquoteright = "\u2019",
  textquotedblleft = "\u201c", textquotedblright = "\u201d",
  textregistered = "\u00ae", texttrademark = "\u2122", copyright = "\u00a9",
  textdegree = "\u00b0", pounds = "\u00a3", S = "\u00a7", P = "\u00b6"
)

# Accents in LaTeX and as combining characters.
latex_accents <- c(
  "`" = "\u0300", "'" = "\u0301", "^" = "\u0302", "~" = "\u0303", "=" = "\u0304",
  "u" = "\u0306", "." = "\u0307", "\"" = "\u0308", "r" = "\u030a", "H" = "\u030b",
  "v" = "\u030c", "d" = "\u0323", "c" = "\u0327", "k" = "\u0328", "b" = "\u0331"
)

# Formatting that Zotero knows in titles.
latex_formats <- c(
  emph = "i", textit = "i", textbf = "b", textsuperscript = "sup", textsubscript = "sub"
)

# Reading ----------------------------------------------------------------------

# `protect` turns braces that protect capitals into the tag used by Zotero.
from_latex <- function(x, protect = FALSE) {
  x <- read_line_breaks(x)
  # Most texts are plain, so only the others go through the slow conversion.
  is_latex <- str_detect(x, "[\\\\{}~]|--|``|''")
  is_latex <- is_latex & !is.na(is_latex)
  x[is_latex] <- convert_latex(x[is_latex], protect = rep_len(protect, length(x))[is_latex])
  x
}

# In LaTeX a single line break is a space, an empty line starts a paragraph and
# \\ is a break of a line.
read_line_breaks <- function(x) {
  x |>
    str_replace_all("[ \t]*\n[ \t]*\n\\s*", "\\\\\\\\\\\\\\\\") |>
    str_replace_all("(\\\\\\\\)\\s*\n\\s*", "\\1") |>
    str_replace_all("\\s*\n\\s*", " ") |>
    str_replace_all("\\\\\\\\", "\n")
}

convert_latex <- function(x, protect) {
  x |>
    protect_specials() |>
    read_accents() |>
    read_symbols() |>
    read_formats() |>
    read_braces(protect) |>
    str_replace_all(c(
      "---" = "\u2014", "--" = "\u2013", "``" = "\u201c", "''" = "\u201d", "~" = "\u00a0"
    )) |>
    str_replace_all(fixed("\ue004"), "") |>
    str_replace_all("\\\\([&%$#_])", "\\1") |>
    restore_specials()
}

protect_specials <- function(x) {
  x |>
    str_replace_all("\\\\textbackslash(\\{\\}|\\b\\s*)", "\ue000") |>
    str_replace_all("\\\\(textbraceleft(\\{\\}|\\b\\s*)|\\{)", "\ue001") |>
    str_replace_all("\\\\(textbraceright(\\{\\}|\\b\\s*)|\\})", "\ue002") |>
    str_replace_all("\\\\textasciitilde(\\{\\}|\\b\\s*)", "\ue003") |>
    str_replace_all("\\\\textasciicircum(\\{\\}|\\b\\s*)", "^") |>
    # An empty group keeps characters apart, as in -{}-.
    str_replace_all("(?<![A-Za-z])\\{\\}", "\ue004")
}

restore_specials <- function(x) {
  str_replace_all(x, "[\ue000-\ue003]", \(char) names(protected_specials)[match(char, protected_specials)])
}

# \'e, \'{e}, {\'e}, \v{c}, \v c, \'{\i}
read_accents <- function(x) {
  letter <- "(?:\\{\\s*\\\\?[A-Za-z]\\s*\\}|\\\\[ij](?![A-Za-z])|[A-Za-z])"
  accent <- str_c(
    "\\\\(?:[`'^\"~=.]\\s*", letter, "|[uvHcdbkr](?:\\s+|(?=\\{))", letter, ")"
  )
  convert <- function(match) {
    parts <- str_match(match, "\\\\([`'^\"~=.uvHcdbkr])[\\s{\\\\]*([A-Za-z])")
    stringi::stri_trans_nfc(str_c(parts[, 3], latex_accents[parts[, 2]]))
  }
  x |>
    str_replace_all(str_c("\\{", accent, "\\}"), convert) |>
    str_replace_all(accent, convert)
}

read_symbols <- function(x) {
  symbol <- str_c("\\\\(?:", str_flatten(names(latex_symbols), "|"), ")(?![A-Za-z])")
  convert <- \(match) unname(latex_symbols[str_extract(match, "[A-Za-z]+")])
  x |>
    str_replace_all(str_c("\\{", symbol, "\\s*\\}"), convert) |>
    str_replace_all(str_c(symbol, "(?:\\{\\}|\\s+|)"), convert)
}

read_formats <- function(x) {
  pattern <- str_c("\\\\(", str_flatten(names(latex_formats), "|"), ")\\{([^{}]*)\\}")
  convert <- function(match) {
    parts <- str_match(match, regex(pattern, dotall = TRUE))
    tag <- latex_formats[parts[, 2]]
    str_c("<", tag, ">", parts[, 3], "</", tag, ">")
  }
  # Repeated, because formats can be nested.
  reduce(1:3, \(text, i) str_replace_all(text, pattern, convert), .init = x)
}

# Remove braces that only group the text. Those that follow an unknown command
# stay, so that the command is kept whole.
read_braces <- function(x, protect) {
  group <- "(?<!\\\\[A-Za-z]{1,30})\\{([^{}]*)\\}"
  whole <- "^\\{([^{}]*)\\}$"
  x <- str_replace(x, whole, "\\1")
  x <- if_else(
    protect, str_replace_all(x, group, "<span class=\"nocase\">\\1</span>"), x
  )
  reduce(1:4, \(text, i) str_replace_all(text, group, "\\1"), .init = x)
}

# Writing ----------------------------------------------------------------------

# BibLaTeX reads UTF-8. BibTeX needs LaTeX commands also for accented letters.
to_latex <- function(x, ascii = FALSE, protect = FALSE) {
  x <- x |>
    str_replace_all("[\\\\{}&%$#_~^\u00a0]", \(char) unname(latex_specials[char])) |>
    str_replace_all("([-`'])(?=\\1)", "\\1{}") |>
    str_replace_all("\n", "\\\\\\\\\n") |>
    write_formats()
  protected <- str_replace_all(x, "<span class=\"nocase\">([^<>{}]*)</span>", "{\\1}")
  x <- if_else(rep_len(protect, length(x)), protected, x)
  if (ascii) str_replace_all(x, "[^\\x01-\\x7f]", write_letter) else x
}

write_formats <- function(x) {
  commands <- latex_formats[!duplicated(latex_formats)]
  patterns <- set_names(
    str_c("\\\\", names(commands), "{\\1}"),
    str_c("<", commands, ">([^<>]*)</", commands, ">")
  )
  # Repeated, because formats can be nested.
  reduce(1:3, \(text, i) str_replace_all(text, patterns), .init = x)
}

# Characters without a LaTeX command, such as Chinese, stay in UTF-8.
write_letter <- function(char) {
  symbol <- names(latex_symbols)[match(char, latex_symbols)]
  parts <- str_match(stringi::stri_trans_nfd(char), "^([A-Za-z])(\\p{M})$")
  accent <- names(latex_accents)[match(parts[, 3], latex_accents)]
  gap <- if_else(str_detect(accent, "[A-Za-z]"), " ", "")

  case_when(
    !is.na(accent) ~ str_c("{\\", accent, gap, parts[, 2], "}"),
    !is.na(symbol) ~ str_c("{\\", symbol, "}"),
    .default = char
  )
}
