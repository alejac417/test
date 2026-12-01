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

#checking for missing data
apply(ffclean,2,summary) #no missing data yay

#checking for multicollinearity
xmat <- ffclean[,-11] #getting rid of response variable to make x matrix
yvec <- as.vector(ffclean[,11]) #making response vector

lm.check <- lm(temp~.,data=xmat) #running regression on temp to check for multicollinearity
summary(lm.check) #it looks ok!

lm.add <- lm(area~., data=ffclean) #checking vifs for multicollinearity
summary(lm.add) #the multiple r^2 is so low lol
vif(lm.add) #it looks ok!




