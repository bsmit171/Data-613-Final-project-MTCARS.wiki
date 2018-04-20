title: "DATA613_Final_Project_Data Visualization and Linear Rgression of mtcars data"
author: "Bohannon Smith"
date: "April 19, 2018"
output: word_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

This mtcars data was originally extracted from the 1974 Motor Trend US Magazine, and comprises fuel consumption and 10 aspects of automobile design and performance for 32 automobiles (1973-74).
    
The mtcars data has also been accessed from the following link:("https://drive.google.com/file/d/1ZW0rORoB3uuuDgB434MskUEh2uZR2D9X/view?usp=sharing")

The Link to the Shiny App is the Following: 
Final Project: Exploring The Motor Trend Car Road Tests
URL:  https://bohannon2020.shinyapps.io/data/

The Link to my Github Repository is the Following:
https://github.com/bsmit171/Data-613-Final-project-MTCARS.git
    
```{r}
rm(list = ls())
#install.packages("githubinstall")
#install.packages("googlesheets")
library(tidyverse)
library(googlesheets)


# Here I determine if the current working directory has a data folder.  If not,I'll make one.
if(!file.exists("./data")) {dir.create("./data")}

#Get urls for Mtcars from Google Drive

read.csv("https://drive.google.com/file/d/1ZW0rORoB3uuuDgB434MskUEh2uZR2D9X/view?usp=sharing")

#To cross reference data and in case of link failure.
#library(datasets)
#data("mtcars")
#Run the str command to display the mtcars dataset structure.
str(mtcars)
#Run the head command to display the first six rows in the dataset. 
head(mtcars)
```
#Data Processing and Visualization
```{r}
#Run the summary command to display the descriptive statistics for all variables or for a single variable.

summary(mtcars)

#Displayed the variable names taking the data frame name as an input parameter.

names(mtcars)

#Displayed the row labels in addition to the variable names by entering the attributes command.

attributes(mtcars)

#Delete blank spaces using the following:

newdata <- na.omit(mtcars)

#Show the functionality of choosing to drop a variable and create a copy of the "mcars" data frame with a variable removed. 
newmtcarsData<-newdata[, -1]
```
#Visualization
#Create a copy of the "mtcars" data.
```{r}
newmtcarsData<-subset(mtcars, complete.cases(mtcars))

#Histogram and Step Plots facilitate an understanding of the data, including the central tendency and skewness. 
#The X-axis coordinates are the values. The values of the Y-axis are the number of observations of the data in the repository that have each value.  

plot(table(mtcars$mpg), type="h", col="dark green")
plot(table(mtcars$cyl), type="s", col="dark red")

#Pie Chart showing the frequency for values of the of the data that has been reviewed.

pie(table (mtcars$cyl))
```
#Linear Regression
#Divide Data into Training and Test Set
```{r}
set.seed(1234)
ind <- sample(2, nrow(mtcars), replace = TRUE, prob = c(0.7, 0.3))
train.mtcars <- mtcars[ind == 1, ]
test.mtcars <- mtcars[ind == 2, ]

#Run lm Function on Training Data


myFormula<-mpg~.
model<-lm(myFormula, data=train.mtcars)
print(model)
```
#Run the attributes command to display the attributes, or available properties, of the model 
#Display the coefficients and an intercept of the model.
#Display the predicted values for each instance.
#Run the summary command to view additional information about the model 
```{r}
attributes(model)
model$coefficients
model$coeff
coef(model)
model$fitted.values
summary(model)

#Evaluate the Model on Test Data

pred <- predict(model,  newdata=test.mtcars)
plot(test.mtcars$mpg, pred, xlab = "Observed", ylab = "Prediction")
abline(a = 0, b = 1)
```
#Plot command to build the four residual graphs, also known as the diagnostic plots. 
#Residuals vs Fitted chart on Figure 12 in the plots panel.  
#Normal Q-Q chart
#Scale-Location chart on Figure 16 in the plots panel
```{r}
plot (model) #Hit <Return> to see next plot 

#Minimal Adequate Model

Model2<-step(model, direction="backward")

#Shows the output from summary command for the minimal model. 

summary(Model2)
```



