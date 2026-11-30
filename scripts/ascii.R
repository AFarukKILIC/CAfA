# Developer helper: keep package code portable by escaping non-ASCII characters
# in R/ as \uXXXX. Run from the project root after editing Turkish strings.
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  text <- readLines(file, encoding = "UTF-8", warn = FALSE)
  escaped <- vapply(text, function(line) {
    codes <- utf8ToInt(enc2utf8(line))
    if (!length(codes) || all(codes < 128L)) return(line)
    paste(ifelse(codes < 128L, intToUtf8(codes, multiple = TRUE), sprintf("\\u%04x", codes)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  if (!identical(escaped, text)) {
    writeLines(escaped, file, useBytes = TRUE)
    cat("escaped", file, "\n")
  }
}
