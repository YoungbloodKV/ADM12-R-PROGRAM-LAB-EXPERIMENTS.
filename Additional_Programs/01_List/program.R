local({
 a <- commandArgs(trailingOnly=FALSE)
 f <- grep("^--file=",a,value=TRUE)
 if(length(f)) setwd(dirname(normalizePath(sub("^--file=","",f[1]))))
})
# 1. List in R
# A list stores elements of different data types.

x <- list("Ram", 21, TRUE)
print(x)
