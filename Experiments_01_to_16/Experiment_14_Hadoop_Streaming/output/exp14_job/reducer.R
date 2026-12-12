#!/usr/bin/env Rscript
# reducer.R - Hadoop Streaming reducer: word<TAB>df<TAB>total<TAB>tf_by_book<TAB>postings
con <- file("stdin", open = "r")
current <- NULL; postings <- character(0)
emit <- function() {
  if (is.null(current)) return(invisible())
  book <- sub(":.*$", "", postings)
  tf <- table(book)
  cat(current, "\t", length(tf), "\t", length(postings), "\t",
      paste(names(tf), as.vector(tf), sep = "=", collapse = ","), "\t",
      paste(postings, collapse = " "), "\n", sep = "")
}
while (length(lines <- readLines(con, n = 20000, warn = FALSE)) > 0) {
  key <- sub("\t.*$", "", lines); val <- sub("^[^\t]*\t", "", lines)
  r <- rle(key); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  for (i in seq_along(r$values)) {         # only consecutive equal keys are grouped
    v <- val[starts[i]:ends[i]]
    if (!is.null(current) && r$values[i] == current) {
      postings <- c(postings, v)
    } else {
      emit(); current <- r$values[i]; postings <- v
    }
  }
}
emit()
close(con)

