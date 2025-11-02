#1. You are given six text files, 
#   Q1_CCS592.txt, Q1_CDS501.txt, Q1_CDS506.txt, Q1_CDS512.txt, Q1_CDS521.txt, and Q1_CDS523.txt. 
#   These six text files contain student’s names who register for six different courses offered by the CS USM. 
#   Answer the following questions using R commands:
#    a. Identify the courses which have the highest and the lowest number of students.
#    b. How many distinct students can be identified from these six courses?
#    c. Write a R function that receives a student’s name as parameter, and list all the courses
#       registered by that student.
#    d. List all the students who register for CDS512, and CDS521.
#    e. List all the students who register for CDS512, but not CDS521.
#    f. List all the students who register for CDS521, but not CDS512.
#    g. List of the students who do not register for CDS512 nor CDS521.
#    h. Identify the student(s) who register for three courses.

ccs592 <- read.table("Q1/Q1_CCS592.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds501 <- read.table("Q1/Q1_CDS501.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds506 <- read.table("Q1/Q1_CDS506.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds512 <- read.table("Q1/Q1_CDS512.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds521 <- read.table("Q1/Q1_CDS521.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds523 <- read.table("Q1/Q1_CDS523.txt", header = FALSE, stringsAsFactors = FALSE)[,1]

courses <- list(
  CCS592 = ccs592,
  CDS501 = cds501,
  CDS506 = cds506,
  CDS512 = cds512,
  CDS521 = cds521,
  CDS523 = cds523
)

summary(courses)