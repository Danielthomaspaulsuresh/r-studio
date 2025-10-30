getwd() 

# Importing data from the Question 2 file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)

# Histogram of Income
hist(Data$Income, main = "Income Distribution", xlab = "Income", xlim = c(min(Data$Income), max(Data$Income)), col = "blue")

# Histogram of Lottery with density plot
hist(Data$Lottery, main = "Lottery Participation", xlab = "Lottery Spending", xlim = c(min(Data$Lottery), max(Data$Lottery)), col = "green", freq = FALSE)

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



