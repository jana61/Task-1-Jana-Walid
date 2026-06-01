#install the libraries needed for data analysis and visualization
#repos = "https://cloud.r-project.org" is added to avoid any error in installing the packages
install.packages("rpart", repos = "https://cloud.r-project.org")
#upload csv file and identify NA values to delete it
data<-read.csv("C:\\Users\\HP\\OneDrive\\Desktop\\Decodelabs internship\\student_admission_record_dirty.csv", na.strings = c("", " ", "NA", "N/A", "NULL"))
#print column names
print("Data columns name:")
print(names(data))
#print first 6 rows in the table
print("First 6 rows of the data table:")
print(head(data))
#print last 6 rows in the table
print("Last 6 rows of the data table:")
print(tail(data))
#check the data types of each column
data$Age = as.integer(data$Age)
#DATA CLEANING
#Managing duplicated rows
duplicated(data)
print("number of duplicated rows:")
print(sum(duplicated(data)))
clean_data <- unique(data)
print("number of duplicated rows after Data cleaning:")
print(sum(duplicated(clean_data)))
#Managing missing values
is.na(clean_data)
print("number of cells with no value")
print(sum(is.na(clean_data)))
clean_data1 <- na.omit(clean_data)
print("number of cells with no value after Data cleaning:")
print(sum(is.na(clean_data1)))
#visualize the columns with numerical data types to delete rows out of range
boxplot(clean_data1$Age, clean_data1$Admission.Test.Score, clean_data1$High.School.Percentage)
# Get outliers from each column separately
outliers_age    <- boxplot.stats(clean_data1$Age)$out
outliers_score  <- boxplot.stats(clean_data1$Admission.Test.Score)$out
outliers_hs     <- boxplot.stats(clean_data1$High.School.Percentage)$out
# Find row indices that have outliers in ANY of the three columns or values refused(below 0)
outlier_rows <- which(
clean_data1$Age %in% outliers_age |
clean_data1$Admission.Test.Score %in% outliers_score |
clean_data1$High.School.Percentage %in% outliers_hs |
clean_data1$Age < 0 |
clean_data1$Admission.Test.Score < 0 |
clean_data1$High.School.Percentage < 0
)
print(outlier_rows)
# Remove those rows
clean_data2 <- clean_data1[-outlier_rows, ]
#DESCRIBING THE DATA
#print the dimensions and length of the table
print("More details about the data:")
print(paste("The dimensions of the data table are:", paste(dim(clean_data2))))
print(paste("The number of columns in the data table is:", length(clean_data2)))
#Printing the stucture and summary of the table
#That helps in knowing the data type of each column and the range of numbers
str(clean_data2)
print("Summary of the data:")
print(summary(clean_data2))
print("First 6 rows in the table after Data Cleaning:")
print(head(clean_data2))
print("Last 6 rows in the table after Data Cleaning:")
print(tail(clean_data2))
#DATA ANALYSIS
#filter the data based on Gender
male_data   <- clean_data2[clean_data2$Gender == "Male", ]
female_data <- clean_data2[clean_data2$Gender == "Female", ]
#filter the data based on Admission Status
accepted_data <- clean_data2[clean_data2$Admission.Status == "Accepted", ]
rejected_data <- clean_data2[clean_data2$Admission.Status == "Rejected", ]
#filter the data based on both Gender and Admission Status
accepted_male   <- clean_data2[clean_data2$Gender == "Male"   & clean_data2$Admission.Status == "Accepted", ]
accepted_female <- clean_data2[clean_data2$Gender == "Female" & clean_data2$Admission.Status == "Accepted", ]
rejected_male   <- clean_data2[clean_data2$Gender == "Male"   & clean_data2$Admission.Status == "Rejected", ]
rejected_female <- clean_data2[clean_data2$Gender == "Female" & clean_data2$Admission.Status == "Rejected", ]
#Cluster the data based on the age of the students and their high school percentage and admission test score to find out if there are any patterns in the data
Kmean_clustering <- kmeans(clean_data2[, c("Age", "Admission.Test.Score", "High.School.Percentage")], centers = 3)
print(Kmean_clustering)
#DATA VISUALIZATION
#Compare between the gender of the student and its admission status
par(mfrow=c(4,2))
counts <- c(
nrow(accepted_male),
nrow(accepted_female),
nrow(rejected_male),
nrow(rejected_female)
)
percentage = paste0(round(100 * counts / sum(counts)), "%")
pie(counts,
labels = percentage,
main="Gender vs Admission Status",
col=c("lightblue","pink","white","grey"))
legend("bottomright",
legend = c("accepted male","accepted female","rejected male","rejected female"),
fill=c("lightblue", "pink" , "white" , "grey"))
#Using boxplot to make sure that any outliers are deleted
boxplot(clean_data2$Age, clean_data2$Admission.Test.Score, clean_data2$High.School.Percentage,
names = c("Age", "Test Score", "HS Percentage"),
col = c("lightblue", "lightgreen", "salmon"),
main = "Numeric Columns After Cleaning")
#present the range of Ages of the students
hist(clean_data2$Age,
col= "blue",
border="black",
main="Age Frequency",
xlab = "Age" ,
ylab = "frequency")
#visualize the relation between the age of the students and the high school percentage and the admission test score
barplot(clean_data2$Age,
names.arg = clean_data2$High.School.Percentage,
xlab = "High School Percentage",
ylab = "Student Age",
col = "lightblue")
barplot(clean_data2$Age,
names.arg = clean_data2$Admission.Test.Score,
xlab = "Admission Test Score",
ylab = "Student Age",
col = "#0f5d77")
#Age vs Admission Test Score cluster plot
plot(x    = jitter(clean_data2$Age, amount = 0.2), # Added jitter to fix vertical striping
y    = clean_data2$Admission.Test.Score,
col  = adjustcolor(Kmean_clustering$cluster, alpha.f = 0.6), # Added transparency
pch  = 19,
main = "Age vs Admission Test Score",
xlab = "Age",
ylab = "Admission Test Score",
ylim = c(min(clean_data2$Admission.Test.Score) - 5,
max(clean_data2$Admission.Test.Score) + 5))
# Keep cluster centers UNJITTERED so they stay mathematically accurate
points(Kmean_clustering$centers[, "Age"],
Kmean_clustering$centers[, "Admission.Test.Score"],
col = 1:3, pch = 8, cex = 2, lwd = 2)
# Moved legend to bottom-right
legend("bottomright",
legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
col    = 1:3,
pch    = 19)
# Age vs HS% cluster plot
plot(x    = jitter(clean_data2$Age, amount = 0.2), # Added jitter to fix vertical striping
y    = clean_data2$High.School.Percentage,
col  = adjustcolor(Kmean_clustering$cluster, alpha.f = 0.6), # Added transparency
pch  = 19,
main = "Age vs High School Percentage",
xlab = "Age",
ylab = "High School Percentage",
ylim = c(min(clean_data2$High.School.Percentage) - 5,
max(clean_data2$High.School.Percentage) + 5))
points(Kmean_clustering$centers[, "Age"],
Kmean_clustering$centers[, "High.School.Percentage"],
col = 1:3, pch = 8, cex = 2, lwd = 2)
legend("bottomright",
legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
col    = 1:3,
pch    = 19)
#Admission Test Score vs High School Percentage
plot(x    = clean_data2$Admission.Test.Score,
y    = clean_data2$High.School.Percentage,
col  = Kmean_clustering$cluster,
pch  = 19,
main = "Test Score vs HS Percentage",
xlab = "Admission Test Score",
ylab = "High School Percentage")
points(Kmean_clustering$centers[, "Admission.Test.Score"],
Kmean_clustering$centers[, "High.School.Percentage"],
col = 1:3, pch = 8, cex = 2)
legend("bottomright",
legend = c("Cluster 1", "Cluster 2", "Cluster 3"),
col    = 1:3,
pch    = 19)
#DECISION TREE
#call the libraries needed to build the decision tree model and visualize it
library(rpart)
library(rpart.plot)
# Build the decision tree model
training_data <- clean_data2[, c("Age", "Admission.Test.Score", "High.School.Percentage", "Admission.Status")]
tree_model <- rpart(Admission.Status ~ Age + Admission.Test.Score + High.School.Percentage ,
data = training_data,
method = "class",
minsplit = 20)
# Visualize the decision tree
par(mfrow=c(1,1))
rpart.plot(tree_model, main = "Decision Tree for Admission Status", extra = 104)
Data_to_predict <- data.frame(
Age = c(18, 22, 25),
Admission.Test.Score = c(85, 70, 90),
High.School.Percentage = c(90, 80, 95))
predicted_status <- predict(tree_model, newdata = Data_to_predict, type = "class")
print("Predicted Admission Status for new data:")
print(predicted_status)
# Note: High School Percentage was found to be the strongest predictor of admission status
