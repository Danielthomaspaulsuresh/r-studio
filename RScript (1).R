setwd ("/Users/manekajayasinghe/Desktop/Data")
getwd()

# Importing data from the  file
Data <- read.csv(file = 'Question 2.csv', header = TRUE, sep = ',')
View(Data)
dim(Data)

#creating a new variable
Data$average <-(Data$NSW+ Data$Victoria+ Data$Queensland+ Data$SA+ Data$WA+ Data$Tasmania+ Data$NT)/7

#Renaming a variable
names(Data)[names(Data) == "average"] <- "Average"

#Droping a variable
drop <- c("Average")
Data = Data[,!(names(Data) %in% drop)]

# generating summary statistics
summary(Data$WorldOilprice)
summary(Data)
var(Data$WorldOilprice)
sd(Data$WorldOilprice)

# correlation coefficint 
cor.test(Data$WorldOilprice, Data$Australia, method = "pearson")

# Importing data from the Bills file
Data <- read.csv(file = 'Bills.csv', header = TRUE, sep = ',')

# Histogram
hist(Data$Bills)

hist(Data$Bills,
     main="Monthly Electricity Bills",
     xlab="Electricity bill in AUD",
     xlim=c(0,500),
     col="maroon")

hist(Data$Bills,
     main="Monthly Electricity Bills",
     xlab="Electricity bill in AUD",
     xlim=c(0,500),
     col="yellow",
     freq=FALSE)

# Boxplots
boxplot(Data$Bills)

boxplot(Data$Bills,
        main = "Monthly Electricity Bills",
        xlab = "Electricity bill",
        ylab = "AUD",
        col = "maroon",
        border = "black",
        horizontal = FALSE)

# Importing data from the Magazine file
Data <- read.csv(file = 'Magazine.csv', header = TRUE, sep = ',')

# Drawing a bar chart
barplot(height=Data$Number.of.readers, names=Data$Magazine, 
        xlab="Magazine", 
        ylab="Frequency", 
        main="Magazine Readership", 
        ylim=c(0,100))

# Drawing a pie chart
piepercent<- round(100 * Data$Number.of.readers / sum(Data$Number.of.readers), 1)
pie(Data$Number.of.readers, labels = piepercent, main="Magazine Readership")

# Importing data from the Crudeoil file
Data <- read.csv(file = 'Crudeoil.csv', header = TRUE, sep = ',')

# Drawing a scatter diagram
plot(Data$WorldOilprice, Data$Australia, main="Petrol prices in Australia vs world crude oil prices",
     xlab="Crude oil price in A$/barrel ", ylab="Australia Petrol price in cents/litre ", pch=19)

# Drawing a scatter diagram with a trendline
plot(Data$WorldOilprice, Data$Australia, main="Petrol prices in Australia vs world crude oil prices",
     xlab="Crude oil price in A$/barrel ", ylab="Australia Petrol price in cents/litre ", pch=19)
abline(lm(Data$Australia~Data$WorldOilprice), col = "red", lwd = 1)
text(90, 100, expression(Correlation:0.912))

# Importing data from the Margins file
Data <- read.csv(file = 'Margins.csv', header = TRUE, sep = ',')

#Estimating simple linear regression model
SLREG <- lm(Data$Margin ~ Data$Rooms, data = Data) 
summary(SLREG)

#Estimating multiple linear regression model
MLREG <- lm(Data$Margin ~ Data$Rooms+Data$NearestKm +Data$OfficeSpace+Data$Enrollment+Data$Income+Data$Distance, data = Data)
summary(MLREG)
