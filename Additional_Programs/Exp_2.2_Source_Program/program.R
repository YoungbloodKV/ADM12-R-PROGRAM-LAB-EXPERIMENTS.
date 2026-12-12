local({
 a <- commandArgs(trailingOnly=FALSE)
 f <- grep("^--file=",a,value=TRUE)
 if(length(f)) setwd(dirname(normalizePath(sub("^--file=","",f[1]))))
})
# Exp 2.2: Execute another R program with source().
# Uses Exp 2.1 by default; supply another program path as a command-line argument.
args <- commandArgs(trailingOnly = TRUE)
target <- if (length(args)) args[1] else "source_example.R"
cat("Sourcing:", target, "
")
source(target, echo = TRUE)
