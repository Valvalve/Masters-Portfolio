###############################################
#
#   STAT60135 GENERALISED LINEAR MODELS
#                 CW 1
#
###############################################

#######################
#READING THE DATASET

data.reg <- read.table("C:/Documents/STAT6135/session1.dat", header=T)
data.reg <- read.table("C:\\Documents\\STAT6135\\session1.dat", header=T)

getwd() # Tells you which is the default path
setwd("C:/Documents/STAT6135/") # Set the default path to that directory
data.reg <- read.table("session1.dat", header=T)

head(data.reg)
tail(data.reg)

data.reg$curric
attach(data.reg) # Set data.reg as the default dataset
curric
detach(data.reg) # Eliminates the default
curric

#######################
#BASIC OPERATIONS

dim(data.reg)
data.reg[1:10,] 
data.reg[,5]
data.reg[1:10,2]
data.reg[data.reg$sex==1,]
data.new <- data.reg[,c(1,3)]
mathatt.mean <- (data.reg$mathatt2 + data.reg$mathatt1)/2

#######################
#EXPLORATORY ANALYSIS

attach(data.reg)
summary(data.reg)
table(school) # Frequency tables
table(sex)
par(mfrow=c(2,2))# Define 1 by 3 multi-figure display - filled by rows
hist(curric) # Histogram for variable curric
hist(mathatt2)
hist(mathatt1)
plot.new() #fills the last position

#bi-variate plots
par(mfcol=c(2,2)) # Define 2 by 2 multifigure display - filled by columns
plot(curric, mathatt2)
plot(mathatt1, mathatt2)
boxplot(mathatt2 ~school) # Produces box-plots of mathatt2 by school
boxplot(mathatt2~ sex)
pairs(data.reg) # Scatterplot matrix between all variables in the dataset


#######################
#GETTING HELP

?plot
help(plot)
example(plot)

#######################
#SAVING YOUR WORK

vector <- c(1,2,5,6) # Creates a vector
mat <- matrix(seq(1,6,1), nrow=2, ncol=3, byrow=T) # Creates a 2 x 3 matrix 
    #  filled with the numbers 1,2,...,6
ls() # List all objects in your workspace
    # Notice that vector and mat are in there
rm(vector, mat) # Delete those objects
ls()


#######################
#INSTALLING AN R LIBRARY

library(lattice) 

f.sex <- as.factor(data.reg$sex)
levels(f.sex) <- c("boy", "girl")
xyplot(mathatt2~curric|f.sex, data=data.reg)
