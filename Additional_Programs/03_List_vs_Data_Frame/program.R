local({
 a <- commandArgs(trailingOnly=FALSE)
 f <- grep("^--file=",a,value=TRUE)
 if(length(f)) setwd(dirname(normalizePath(sub("^--file=","",f[1]))))
})
# 3. Difference between a list and a data frame
# List elements can have different lengths.
# Data frame columns must have equal lengths.

student_list <- list(Name = "Ram", Marks = c(85, 90, 95))
print(student_list)

student_df <- data.frame(Name = c("Ram", "Arun"), Marks = c(90, 85))
print(student_df)
