#github libraries
library(usethis)
library(gitcreds)

# r analysis libraries
library(pls)
library(MASS)
library(leaps)
library(car)

#reading in the data
ff <- read.table(file.choose(),header=TRUE)
attach(ff)
View(ff)

#visualizing the response variable
boxplot(area)

############################################### CLEANING THE DATA

ff <- ff[,-4] #getting rid of day variable, since we don't expect day of the week to be important
ffclean <- ff[,-3]

#defining season dummy variables (fall is the baseline)
ffclean$summer <- NA
ffclean$spring <- NA
ffclean$winter <- NA

for (ii in 1:nrow(ffclean)) {
  ffclean[ii,"winter"] <- ifelse(ff[ii,"month"]=="jan" | ff[ii,"month"]=="feb" | ff[ii,"month"]=="mar",1,0)
  ffclean[ii,"spring"] <- ifelse(ff[ii,"month"]=="apr" | ff[ii,"month"]=="may" | ff[ii,"month"]=="jun",1,0)
  ffclean[ii,"summer"] <- ifelse(ff[ii,"month"]=="jul" | ff[ii,"month"]=="aug" | ff[ii,"month"]=="sep",1,0)
}







