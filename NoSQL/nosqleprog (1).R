#install.packages("mongolite")

library(mongolite)

#Creating a connection:
con <- mongo(
  collection = "students", 
  db = "college", 
  url = "mongodb://127.0.0.1:27017/"
)

#1. Create: Inserting Documents
dat <- data.frame(
name = "Arun",
department = "CSE",
year = 2,
marks = 85
)
con$insert(dat)

#INSERT MULTIPLE RECORDS
new_dat <- data.frame(
name = c("Priya", "Rahul", "Meena"),
department = c("IT", "ECE", "CSE"),
year = c(2, 3, 2),
marks = c(90, 75, 88)
)
con$insert(new_dat)

#2. Read: Retrieving Documents
result <- con$find()
print(result)

#PRINTING SELECTED FIELDS
result <- con$find(
query = '{}',
fields = '{"name": 1, "marks": 1, "_id": 0}'
)
print(result)

#Filtering Documents
result <- con$find(
query = '{"marks": {"$gt": 80}}'
)
print(result)

#Retrieve CSE students with marks above 80
result <- con$find(
query = '{"department": "CSE", "marks": {"$gt": 80}}'
)
unique(result)
#Update: Modifying Documents
con$update(
query = '{"name": "Arun"}',
update = '{"$set": {"marks": 90}}'
)

result <- con$find()
unique(result)

#Deleting record
con$remove(
query = '{"name": "Arun"}'
)

result <- con$find()
unique(result)

### Functions

# counting
total_students <- con$count()
print(total_students)
cat("The counts is: ",total_students,"\n")

#distinct values in field
departments <- con$distinct("department")
print(departments)

### Aggregation
# getting department wise aggregation

pipeline <- paste0(
  '[',
  '{"$group": {',
  '"_id": "$department",',
  '"average_marks": {"$avg": "$marks"},',
  '"student_count": {"$sum": 1}',
  '}}',
  ']'
)

result <- con$aggregate(pipeline)
print(result)



