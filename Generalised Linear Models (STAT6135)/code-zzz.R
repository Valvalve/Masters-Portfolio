## R template from STAT6135 Assignment 2024-25 ##

## Task 1 ##

# Clear R workspace
rm(list=ls())

# Set the working directory to read the data for Task 1
setwd("...")

# Read and attach the data for Task 1
task1.data <- read.table("expenditure.txt", header=T)
attach(task1.data)

# Below is where you should write your R code for Task 1
# Begin each segment of code with a comment identifying the question being answered

## Task 2 ##

# Clear R workspace
rm(list=ls())

# Load library containing funtion to import SPSS data file
library(foreign) 

# Set the working directory to read the data for Task 2
setwd("...")

# Read and attach the data for Task 2
task2.data <- read.spss("FinalAssignmentData.sav", to.data.frame = TRUE)
attach(task2.data)

# Below is where you should write your R code for Task 2
# Begin each segment of code with a comment identifying the question being answered