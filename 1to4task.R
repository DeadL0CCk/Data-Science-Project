library(dplyr)
mydata <- read.csv("S:/AIUB/12th Semester/Data Science/Project/marketing_campaign.csv", header = TRUE, sep = "\t", na.strings = c("", "NA"))
dim(mydata)
str(mydata)
vars <- c("Year_Birth", "Income", "Recency", "MntWines", "MntMeatProducts", "Response")
head(mydata[vars])
summary(mydata[vars])
table(mydata$Response)
round(prop.table(table(mydata$Response)) * 100, 2)
s <- mydata$Recency
sd(s)
library(dplyr)
mydata %>% summarise_if(is.numeric, sd, na.rm = TRUE)
colSums(is.na(mydata))
which(is.na(mydata$Income))
remove <- na.omit(mydata)
dim(remove)
mydata_mean <- mydata
mydata_mean$Income[is.na(mydata_mean$Income)] <- mean(mydata_mean$Income, na.rm = TRUE)
sum(is.na(mydata_mean$Income))
mydata_median <- mydata
mydata_median$Income[is.na(mydata_median$Income)] <- median(mydata_median$Income, na.rm = TRUE)
sum(is.na(mydata_median$Income))
get_mode <- function(v) {
  uniqv <- unique(v[!is.na(v)])
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

mydata_mode <- mydata
mydata_mode$Income[is.na(mydata_mode$Income)] <- get_mode(mydata_mode$Income)
sum(is.na(mydata_mode$Income))

c(Mean = mean(mydata$Income, na.rm = TRUE),
  Median = median(mydata$Income, na.rm = TRUE),
  Mode = get_mode(mydata$Income))
inc_raw <- na.omit(mydata$Income)
inc_mean <- mydata_mean$Income
inc_med <- mydata_median$Income

imputation_comparison <- data.frame(
  Method = c("Before_Imputation", "Mean_Imputation", "Median_Imputation"),
  Mean = round(c(mean(inc_raw), mean(inc_mean), mean(inc_med)), 2),
  Median = round(c(median(inc_raw), median(inc_mean), median(inc_med)), 2),
  SD = round(c(sd(inc_raw), sd(inc_mean), sd(inc_med)), 2),
  Variance = round(c(var(inc_raw), var(inc_mean), var(inc_med)), 2),
  IQR = round(c(IQR(inc_raw), IQR(inc_mean), IQR(inc_med)), 2)
)
print(imputation_comparison)
mydata <- mydata_median
sum(is.na(mydata$Income))
sum(duplicated(mydata))
sum(duplicated(mydata[, -1]))
mydata <- mydata[!duplicated(mydata[, -1]), ]
dim(mydata)