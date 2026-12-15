subjects <- c("Maths", "Science", "English", "Computer")

marks <- matrix(c(80, 75, 85, 90,
                  70, 85, 78, 88),
                nrow = 2, byrow = TRUE)

barplot(marks,
        beside = TRUE,
        names.arg = subjects,
        col = c("skyblue", "orange"),
        main = "Student Marks Comparison",
        xlab = "Subjects",
        ylab = "Marks",
        ylim = c(0, 110))

legend("topright",
       legend = c("Student A", "Student B"),
       fill = c("skyblue", "orange"))