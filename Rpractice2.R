Korir<-read.csv("C://Users/Hello/OneDrive/Documents/Biostatistics and Data/db2026.csv", header= TRUE)

#Exploring age data
mean(Korir$age)
median(Korir$age)
sd(Korir$age)
var(Korir$age)
cv<-sd(Korir$age)/mean(Korir$age)
print(cv)
min(Korir$age)
max(Korir$age)
hist(Korir$age)
#A box plot (aka box and whisker plot) uses boxes and lines to depict the distributions of one or more groups of numeric data. Box limits indicate the range of the central 50% of the data, with a central line marking the median value.
boxplot(Korir$age)
IQR(Korir$age)
boxplot(Korir$age, horizontal = TRUE)

#The table() function in R is a versatile tool that allows you to create frequency tables, also known as contingency tables, from categorical data. Its primary purpose is to summarize and organize the counts or frequencies of different unique values present within a vector, factor, or column of a data frame.
#Sex
table(Korir$Sex)
barplot(table(Korir$Sex))
#Socioeconomic Status
table(Korir$SES)
barplot(table(Korir$SES))
#Education
table(Korir$Education)
barplot(table(Korir$Education))

#A scatter plot (aka scatter chart, scatter graph) uses dots to represent values for two different numeric variables. The position of each dot on the horizontal and vertical axis indicates values for an individual data point. Scatter plots are used to observe relationships between variables.
plot(Korir$age, Korir$bmi)
cor(Korir$age, Korir$bmi)
#weak positive correlation between age and bmi
plot(Korir$age, Korir$weight)
cor(Korir$age, Korir$weight)
# very weak positive correlation between age and weight
plot(Korir$age, Korir$wc)
cor(Korir$age, Korir$wc)
#veeery weak negative correlation between age and wc

a<-c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100)
b<-c(111, 205, 301, 420, 500, 622, 700, 809, 942, 1000)
plot(a,b)
cor(a,b)
#strong positive correlation

#abline draws the line of best fit from the linear model- regression lines
plot(Korir$bmi, Korir$wc)
abline(lm(Korir$bmi~ Korir$wc),col='red')

plot(Korir$bmi, Korir$wc,
     main='Regression for BMI and waist circumference',
     xlab='Body Mass Index',ylab='Waist Circumeference')
abline(lm(Korir$bmi~ Korir$wc),col='blue')


#coerce variable “sex” into a factor variable
Korir$Sex <- as.factor(Korir$Sex)
class(Korir$Sex)

#since I accidentally changed/coerced age into a factor, I change it back
Korir$age <- as.numeric(Korir$age)
class(Korir$age)

#Compute absolute frequencies of the kind of Residence and visualize the graphical visualization of the absolute frequencies of Residence
table(Korir$Residence)
barplot(table(Korir$Residence))
barplot(table(Korir$Residence), main= "Distribution of Residence of participants", xlab='location', ylab='frequency')

# Box plots are commonly used for visualizing the distribution of continuous variables. A box plot in R provides a summary of the data distribution, displaying the minimum, maximum, quartiles, and outliers. These plots help analyze data distribution, compare groups, and identify outliers or deviations from expected patterns.
# Adding some color to the #boxplot. Use the col argument to #specify a color for the plot.
boxplot(Korir$age, col = 'blue')

#specifying a separate color for #the border of the box in the boxplot. #To modify the border color, use the #border argument.
boxplot(Korir$age, border = 'red')

#box plots can be used to compare distributions of several variables.
boxplot(Korir$age~Korir$Sex)
#dots above or below the whiskers- outliers

boxplot(Korir$age~Korir$Sex, col ="blue")
boxplot(Korir$age~Korir$Sex,
        col = c('red', 'blue'))
boxplot(Korir$age~Korir$Residence,
        col = c('green', 'blue', "yellow", "red"), main= "Distribution of participants' age by location", xlab="location", ylab="age")

diabetescounts <- table(Korir$diabetic)
barplot(diabetescounts, main="Diabetes counts distribution", 
        ylab="Diabetes status", xlab="count",horiz=TRUE)

diabetesResidence <- table(Korir$diabetic, Korir$Residence)
barplot(diabetesResidence, 
        main="Distribution of diabetes status by residence", 
        ylab="Residence", xlab="diabetes status",
        col=c("red","darkblue"),
        legend = rownames(diabetesResidence))

#Stacked bar plot
diabetesEducation <- table(Korir$diabetic, Korir$Education)
barplot(diabetesEducation, 
        main="Distribution of diabetes status by education levels", 
        ylab="education", xlab="diabetes status",
        col=c("red","darkblue"),
        legend = rownames(diabetesEducation))

#Grouped Bar Plot
diabetesResidence <- table(Korir$diabetic, Korir$Residence)
barplot(diabetesResidence,  main="Distribution of diabetes status by residence",
        xlab="Residence location", col=c("red","darkblue"),
        legend = rownames(diabetesResidence), beside=TRUE)

diabetesSES <- table(Korir$diabetic, Korir$SES)
barplot(diabetesSES,  main="Distribution of diabetes status by SES",
        xlab="SES", col=c("red","darkblue"),
        legend = rownames(diabetesSES), beside=TRUE)

library('tidyverse')
#ggplot2, for data visualisation.
#dplyr, for data manipulation. 
#tidyr, for data tidying. 
#readr, for data import. 
#purrr, for functional programming. 
#tibble, for tibbles, a modern re-imagining of data frames.
#stringr, for strings. forcats, for factors.
#lubridate, for date/times.

library('ggplot2')
ggplot(data = Korir)
#plot is blank; the canvas. then: 
ggplot(Korir, mapping = aes(x = Korir$age, y =Korir$MUAC))
ggplot(Korir, mapping = aes(x = Korir$age, y =Korir$MUAC))+
  geom_point()
ggplot(Korir, mapping = aes(x = Korir$age, y =Korir$MUAC))+
  geom_point()+
  geom_smooth(formula=Korir$MUAC~Korir$age, method="lm")
ggplot(Korir, aes(x = age, y = MUAC, colour = class)) +
  geom_point() +
  scale_colour_viridis_d()
ggplot(Korir, aes(x = Korir$MUAC))+geom_histogram()
ggplot(data,aes(x=Korir$SES,y= Korir$age)) +
  geom_bar(stat="identity")
geom_bar(stat="identity", fill="steelblue")

ggplot(
  Korir,
  mapping = aes(x = Korir$age, y = Korir$MUAC, color =Korir$diabetic)
) +
  geom_point()+ geom_smooth(method = "lm")

#When a categorical variable is mapped to an aesthetic, ggplot2 will automatically assign a unique value of the aesthetic (here a unique color) to each unique level of the variable (each of the two outcomes), a process known as scaling. ggplot2 will also add a legend that explains which values correspond to which levels

ggplot(
  Korir,
  mapping = aes(x = Korir$age, y = Korir$MUAC, color =Korir$Residence)
) +
  geom_point()+geom_smooth(method = "lm")

ggplot(
  Korir, aes(x = Korir$SES)) +
  geom_bar()

ggplot(Korir, aes(x = fct_infreq(Korir$SES))) +
  geom_bar()

ggplot(Korir, aes(x = Korir$wc)) +
  geom_density()

ggplot(Korir, aes(x = Korir$diabetic, y = Korir$age)) +
  geom_boxplot()

ggplot(Korir, aes(x = Korir$age, color = Korir$diabetic)) +
  geom_density(linewidth = 0.75)

ggplot(Korir, aes(x =Korir$diabetic, fill = Korir$Residence)) +
  geom_bar()

#glm(formula = dependent ~ indipendent variables, family = "binomial", data = mydata) 
Korir$diabet<- ifelse(Korir$diabetes==Korir$diabetic,
                     c("1"), c("0"))
Korir$diabet<-as.numeric(Korir$diabet)
class(Korir$diabet)
mylogit <- glm(Korir$diabet ~ Korir$age,  family = "binomial")
mylogit

mylogit <- glm(Korir$diabet ~ Korir$age+Korir$Hypertension,  family = "binomial")
my logit

#One of the most powerful aspects of the R plotting package ggplot2 is the ease with which you can create multi-panel plots. With a single function you can split a single plot into many related plots using facet_wrap()
#The facet approach partitions a plot into a matrix of panels. Each panel shows a different subset of the data. This R tutorial describes how to split a graph using ggplot2 package. There are two main functions for faceting :
# facet_grid()
#facet_wrap()
data(ToothGrowth)
#Coerce dose from numeric to factor variables
ToothGrowth$dose <- as.factor(ToothGrowth$dose)
df1 <- ToothGrowth
head(df1)
library(ggplot2)
bp <- ggplot(df1, aes(x=dose, y=len, group=dose)) +
  geom_boxplot(aes(fill=dose))
bp
#Facet with one variable. The graph is partitioned in multiple panels by levels of the group “supp”:
#Split in vertical direction
bp + facet_grid(supp ~ .)
#Split in horizontal direction
bp + facet_grid(. ~ supp)

#Facet with two variables. The graph is partitioned by the levels of the groups “dose” and “supp” :
#Facet by two variables: dose and supp.Rows are dose and columns are supp
bp + facet_grid(dose ~ supp, margins=TRUE)
#Facet by two variables: reverse the order of the 2 variables. Rows are supp and columns are dose
bp + facet_grid(supp ~ dose)

#Facet scales. By default, all the panels have the same scales (scales="fixed"). They can be made independent, by setting scales to free, free_x, or free_y.
bp + facet_grid(dose ~ supp, scales='free')

#Facet labels. The argument labeller can be used to control the labels of the panels :
bp + facet_grid(dose ~ supp, labeller=label_both)

#facet_wrap. Facets can be placed side by side using the function facet_wrap() as follow :
bp + facet_wrap(~ dose)
bp + facet_wrap(~ dose, ncol=2)