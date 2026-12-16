#!/usr/bin/env Rscript
# mapper.R - Hadoop Streaming mapper: emits word<TAB>book:line
args <- commandArgs(trailingOnly = TRUE)
stop_words <- readLines(if (length(args)) args[1] else "stopwords.txt")
con <- file("stdin", open = "r")
while (length(lines <- readLines(con, n = 5000, warn = FALSE)) > 0) {
  parts <- strsplit(lines, "\t", fixed = FALSE)
  id    <- vapply(parts, function(p) paste0(p[1], ":", p[2]), character(1))
  text  <- vapply(parts, function(p) if (length(p) >= 3) p[3] else "", character(1))
  words <- strsplit(gsub("[^a-z]+", " ", tolower(text)), " +")
  n     <- lengths(words)
  w     <- unlist(words); ids <- rep(id, n)
  keep  <- nchar(w) >= 3 & !(w %in% stop_words)
  if (any(keep)) writeLines(paste0(w[keep], "\t", ids[keep]))
}
close(con)

