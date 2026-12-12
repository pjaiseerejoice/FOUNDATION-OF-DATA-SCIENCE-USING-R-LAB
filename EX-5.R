students <- data.frame(
  name = c("Asha","Charan","Farah","Eswar","Divya","Bala"),
  dept = c("CSE","CSE","CSE","IT","ECE","IT"),
  marks = c(81,68,47,90,35,55),
  knows_R = c(TRUE,TRUE,FALSE,TRUE,FALSE,FALSE)
)
cat("Documents inserted:", nrow(students), "\n")
cat("\nCSE students (name and marks):\n")
print(students[students$dept=="CSE", c("name","marks")])
cat("\nStudents with marks >= 60, highest first:\n")
print(students[order(-students$marks),][students$marks>=60, c("name","dept","marks")])
cat("\nStudents who know R:", sum(students$knows_R), "\n")
students$marks[students$name=="Divya"] <- 40
cat("\nAfter update, Divya's marks:\n")
print(students[students$name=="Divya", c("name","marks")])
cat("\nDepartment-wise average marks:\n")
print(aggregate(marks ~ dept, data=students, FUN=mean))
students <- students[students$name!="Divya",]
cat("\nDocuments after delete:", nrow(students), "\n")
cat("Average marks of remaining students:", round(mean(students$marks),1), "\n")