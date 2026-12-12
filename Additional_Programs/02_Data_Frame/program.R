local({
 a <- commandArgs(trailingOnly=FALSE)
 f <- grep("^--file=",a,value=TRUE)
 if(length(f)) setwd(dirname(normalizePath(sub("^--file=","",f[1]))))
})
# 2. Data frame in R
# A data frame stores data in rows and columns.
# Columns may have different data types but must have equal lengths.

students <- data.frame(
  Name = c("Ram", "Arun", "Priya"),
  Age = c(21, 20, 22),
  Marks = c(90, 85, 95)
)
print(students)
