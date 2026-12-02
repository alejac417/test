#github libraries
library(usethis)
library(gitcreds)

# r analysis libraries
library(pls)
library(MASS)
library(leaps)
library(car)

#reading in the data
ff <- read.table("forestfires.txt",header=TRUE) #change this if your file is called something else
attach(ff)
View(ff)

#visualizing the response variable
boxplot(area)

############################################### CLEANING THE DATA

ff <- ff[,-4] #getting rid of day variable, since we don't expect day of the week to be a valuable predictor
ff <- ff[area!=0,] #getting rid of instances where the burn area is 0

#defining new season variable
for (ii in 1:nrow(ff)) {
  ff[ii,"season"] <- ifelse(ff[ii,"month"]=="jan" | ff[ii,"month"]=="feb" | ff[ii,"month"]=="mar","winter",ifelse(ff[ii,"month"]=="apr" | ff[ii,"month"]=="may" | ff[ii,"month"]=="jun","spring",ifelse(ff[ii,"month"]=="jul" | ff[ii,"month"]=="aug" | ff[ii,"month"]=="sep","summer","fall")))
}
ff$season <- as.factor(ff$season)
ff <- ff[,-3]

#checking for missing data
apply(ff,2,summary) #no missing data yay

#checking for multicollinearity
xmat <- ff[,-11] #getting rid of response variable to make x matrix
yvec <- as.vector(ff[,11]) #making response vector

lm.check <- lm(temp~.,data=xmat) #running regression on temp to check for multicollinearity
summary(lm.check) #it looks ok!

lm.add <- lm(area~., data=ff) #checking vifs for multicollinearity
summary(lm.add) #the multiple r^2 is so low lol
vif(lm.add) #it looks ok!

#checking additive vs interaction terms
#lm.int <- lm(area~X*Y*FFMC*DMC*DC*ISI*temp*RH*wind*rain*season,data=ff) #WARNING: BIG SET,MAY TAKE A WHILE
#^this includes interactions between multiple variables and overfits but has R2 and adjR2 of nearly 1
lm.int <- lm(area~.^2,data=ff) #when including only interaction terms between 2 variables, none are significant! R^2 is really low (0.07)
summary(lm.int)
anova(lm.int) #let's not bother with an interaction model...

#log transformation
boxcox(lm.add) #lambda=0
ff$area <- log(ff$area)
lm.logged <- lm(area~., data=ff)
summary(lm.logged)

##################################################### CHOOSING A MODEL

#considerations: AIC, BIC, Mallow Cp, adjR^2

#Mallow Cp model
xmat <- as.matrix(xmat)
#resultcp <- leaps(xmat,yvec,method="Cp") <- doesn't work, fix later

#step(lm.add,direction="both",k=2) #aic
#step(lm.add,direction="both",k=log(nrow(ff))) #bic


##### REMEMBER TO LOG THE AREA VARIABLE LATER
#yj <- powerTransform(lm.add,family="yjPower") #yeo-johnson bc box-cox won't work bc has to be strictly positive
#summary(yj) # suggests -0.5 but this also creates undefined values, similar to logging it


