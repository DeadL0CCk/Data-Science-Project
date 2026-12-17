library(dplyr)
mydata <- read.csv("marketing_campaign.csv", header = TRUE, sep = "\t", na.strings = c("", "NA"))
dim(mydata)
str(mydata)
vars <- c("Year_Birth", "Income", "Recency", "MntWines", "MntMeatProducts", "Response")
head(mydata[vars])
mydata[5:10, vars]
summary(mydata[vars])
table(mydata$Response)
round(prop.table(table(mydata$Response)) * 100, 2)
s <- mydata$Recency
sd(s)
mydata %>% summarise_if(is.numeric, sd, na.rm = TRUE)

head(is.na(mydata[, 1:6]))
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
  mode_val <- uniqv[which.max(tabulate(match(v, uniqv)))]
  return(mode_val)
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

nrow(distinct(mydata))
nrow(distinct(mydata[, -1]))
sum(duplicated(mydata))
sum(duplicated(mydata[, -1]))
mydata <- mydata[!duplicated(mydata[, -1]), ]
dim(mydata)

normalize <- function(x) {
  norm_val <- (x - min(x)) / (max(x) - min(x))
  return(norm_val)
}
mydata$Income_MinMax <- normalize(mydata$Income)
mydata$Recency_MinMax <- normalize(mydata$Recency)
summary(mydata$Income_MinMax)
summary(mydata$Recency_MinMax)

q1_inc <- quantile(mydata$Income, 0.25)
q3_inc <- quantile(mydata$Income, 0.75)
iqr_inc <- IQR(mydata$Income)
low_inc <- q1_inc - 1.5 * iqr_inc
up_inc <- q3_inc + 1.5 * iqr_inc
sort(mydata$Income[mydata$Income < low_inc | mydata$Income > up_inc])
mydata$Income <- ifelse(mydata$Income > up_inc, up_inc, ifelse(mydata$Income < low_inc, low_inc, mydata$Income))
summary(mydata$Income)

high_yes <- filter(mydata, MntWines > 500, Response == 1)
dim(high_yes)
high_yes_cols <- select(high_yes, ID, Education, Income, MntWines, Response)
head(high_yes_cols)
head(arrange(high_yes_cols, MntWines))
phd_rich <- subset(mydata, Education == "PhD" & Income > 70000)
nrow(phd_rich)
set.seed(123)
sample_n(high_yes_cols, 3)

table(mydata$Marital_Status)
sort(mydata$Year_Birth)[1:5]
sd(mydata$Z_CostContact)
sd(mydata$Z_Revenue)
mydata <- subset(mydata, Marital_Status != "Absurd" & Marital_Status != "YOLO")
mydata$Marital_Status <- ifelse(mydata$Marital_Status == "Alone", "Single", mydata$Marital_Status)
mydata$Year_Birth <- ifelse(mydata$Year_Birth < 1920, median(mydata$Year_Birth), mydata$Year_Birth)
mydata <- select(mydata, -Z_CostContact, -Z_Revenue)
table(mydata$Marital_Status)
min(mydata$Year_Birth)
dim(mydata)

mydata <- mutate(
  mydata,
  Total_Spending = MntWines +
    MntFruits +
    MntMeatProducts +
    MntFishProducts +
    MntSweetProducts +
    MntGoldProds,
  Age = 2026 - Year_Birth,
  Parental_Status = ifelse(Kidhome + Teenhome > 0, "Parent", "Non-Parent")
)
head(select(mydata, ID, Year_Birth, Age, Parental_Status, Total_Spending, Response))
head(transmute(mydata, ID = ID, Total_Children = Kidhome + Teenhome))
summary(mydata[, c("Age", "Total_Spending")])

table(mydata$Response)
majority <- subset(mydata, Response == 0)
minority <- subset(mydata, Response == 1)
set.seed(123)
under_majority <- sample_n(majority, nrow(minority))
under_data <- rbind(under_majority, minority)
over_minority <- sample_n(minority, nrow(majority), replace = TRUE)
over_data <- rbind(majority, over_minority)
table(under_data$Response)
table(over_data$Response)

set.seed(123)
train_rows <- sample(1:nrow(mydata), floor((2 / 3) * nrow(mydata)))
train_data <- mydata[train_rows, ]
test_data <- mydata[-train_rows, ]
dim(train_data)
dim(test_data)
head(select(train_data, ID, Year_Birth, Education, Marital_Status, Income, Total_Spending, Response))
head(select(test_data, ID, Year_Birth, Education, Marital_Status, Income, Total_Spending, Response))

mydata$Income_Level <- ifelse(mydata$Income <= 35000, "Low_Income", ifelse(mydata$Income <= 65000, "Middle_Income", "High_Income"))
mydata$Income_Level <- factor(mydata$Income_Level, levels = c("Low_Income", "Middle_Income", "High_Income"))
table(mydata$Income_Level)
mydata$Education_Code <- factor(mydata$Education, levels = c("Basic", "2n Cycle", "Graduation", "Master", "PhD"), labels = c(1, 2, 3, 4, 5))
head(select(mydata, ID, Education, Education_Code, Income, Income_Level))
table(mydata$Education_Code)

no <- subset(mydata, Response == 0)
yes <- subset(mydata, Response == 1)
vars_t13 <- c("Age", "Income", "Recency", "Total_Spending", "NumWebPurchases")
summary(no[vars_t13])
summary(yes[vars_t13])
no[vars_t13] %>% summarise_if(is.numeric, sd)
yes[vars_t13] %>% summarise_if(is.numeric, sd)

parent <- subset(mydata, Parental_Status == "Parent")
nonparent <- subset(mydata, Parental_Status == "Non-Parent")
summarize(parent, sum(Total_Spending), mean(Total_Spending))
summarize(nonparent, sum(Total_Spending), mean(Total_Spending))
mean(parent$Total_Spending)
mean(nonparent$Total_Spending)
sd(parent$Total_Spending)
sd(nonparent$Total_Spending)

basic <- subset(mydata, Education == "Basic")
cycle2n <- subset(mydata, Education == "2n Cycle")
grad <- subset(mydata, Education == "Graduation")
master <- subset(mydata, Education == "Master")
phd <- subset(mydata, Education == "PhD")
IQR(basic$Income)
sd(basic$Income)
var(basic$Income)
range(basic$Income)
max(basic$Income) - min(basic$Income)
IQR(cycle2n$Income)
sd(cycle2n$Income)
var(cycle2n$Income)
range(cycle2n$Income)
max(cycle2n$Income) - min(cycle2n$Income)
IQR(grad$Income)
sd(grad$Income)
var(grad$Income)
range(grad$Income)
max(grad$Income) - min(grad$Income)
IQR(master$Income)
sd(master$Income)
var(master$Income)
range(master$Income)
max(master$Income) - min(master$Income)
IQR(phd$Income)
sd(phd$Income)
var(phd$Income)
range(phd$Income)
max(phd$Income) - min(phd$Income)
write.csv(mydata, "Group 9_Dataset_F.csv", row.names = FALSE)
