getwd()
# Importing data from the Crudeoil file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)
# Load necessary libraries
library(ggplot2)
# Importing data from the Crudeoil file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)
# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue")
# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue"
getwd()
# Importing data from the Question 2 file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)
# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue")
#Boxplot for Income
boxplot(Data$Income, main = "Income Distribution", xlab = "Income", ylab = "AUD", col = "purple", border = "black")
# Scatter plot of Income vs Education with a trendline
plot(Data$Education, Data$Income, main = "Income vs Education Level", xlab = "Education (Years)", ylab = "Income", pch = 19)
abline(lm(Data$Income ~ Data$Education), col = "red", lwd = 1)
# Creating a pie chart for Lottery
pie(Data$Lottery, labels = piepercent, main = "Lottery Spending Distribution", col = rainbow(length(Data$Lottery)))
# Load the data
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
# Density plot for the Children variable
plot(density(Data$Children),
main = "Density Plot of Number of Children",
xlab = "Number of Children",
ylab = "Density",
col = "purple",
lwd = 2)
# Adding grid lines for clarity
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
getwd()
# Importing data from the Question 2 file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)
# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue")
#Boxplot for Income
boxplot(Data$Income, main = "Income Distribution", xlab = "Income", ylab = "AUD", col = "purple", border = "black")
# Scatter plot of Income vs Education with a trendline
plot(Data$Education, Data$Income, main = "Income vs Education Level", xlab = "Education (Years)", ylab = "Income", pch = 19)
abline(lm(Data$Income ~ Data$Education), col = "red", lwd = 1)
# Correlation coefficient between Lottery and Income
cor.test(Data$Lottery, Data$Income, method = "pearson")
# Histogram of Lottery with density plot
hist(Data$Lottery, main = "Lottery Participation", xlab = "Lottery Spending", xlim = c(min(Data$Lottery), max(Data$Lottery)), col = "green", freq = FALSE)
# Load the data
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
# Creating a bar chart for Education levels
barplot(Data$Education,
main = "Education Levels of Individuals",
xlab = "Individuals",
ylab = "Education (Years)",
col = "orange",
border = "black",
names.arg = 1:nrow(Data),
las = 2)
# Adding grid lines (optional)
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
# Load the data
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
# Define education categories
Data$EducationLevel <- ifelse(Data$Education > 10, "Educated", "Uneducated")
# Count the number of individuals in each category
education_counts <- table(Data$EducationLevel)
# Create a bar chart for educated vs uneducated
barplot(education_counts,
main = "Count of Educated vs Uneducated Individuals",
xlab = "Education Level",
ylab = "Number of Individuals",
col = c("lightblue", "salmon"),
border = "black")
# Adding grid lines (optional)
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
getwd()
# Importing data from the Question 2 file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)
# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue")
#Boxplot for Income
boxplot(Data$Income, main = "Income Distribution", xlab = "Income", ylab = "AUD", col = "purple", border = "black")
# Scatter plot of Income vs Education with a trendline
plot(Data$Education, Data$Income, main = "Income vs Education Level", xlab = "Education (Years)", ylab = "Income", pch = 19)
abline(lm(Data$Income ~ Data$Education), col = "red", lwd = 1)
# Correlation coefficient between Lottery and Income
cor.test(Data$Lottery, Data$Income, method = "pearson")
# Load the data
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
# Define education categories
Data$EducationLevel <- ifelse(Data$Education > 10, "Educated", "Uneducated")
# Count the number of individuals in each category
education_counts <- table(Data$EducationLevel)
# Create a bar chart for educated vs uneducated
barplot(education_counts,
main = "Count of Educated vs Uneducated Individuals",
xlab = "Education Level",
ylab = "Number of Individuals",
col = c("lightblue", "salmon"),
border = "black")
# Adding grid lines (optional)
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
# Histogram of Lottery with density plot
hist(Data$Lottery, main = "Lottery Participation", xlab = "Lottery Spending", xlim = c(min(Data$Lottery), max(Data$Lottery)), col = "green", freq = FALSE)
