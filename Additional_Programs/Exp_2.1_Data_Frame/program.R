local({
 a <- commandArgs(trailingOnly=FALSE)
 f <- grep("^--file=",a,value=TRUE)
 if(length(f)) setwd(dirname(normalizePath(sub("^--file=","",f[1]))))
})
# Exp 2.1: Create and print a data frame.
students <- data.frame(
  name = c("Arun", "Priya", "Rahul"),
  Marks = c(85, 90, 75)
)
print(students)
