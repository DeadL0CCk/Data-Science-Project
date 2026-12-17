mydata <- read.csv("penguins_size.csv",
                   header = TRUE,
                   sep = ",",
                   na.strings = c("", "NA", "."))

cat("DATASET DIMENSIONS & STRUCTURE")
str(mydata)

num_vars <- c("culmen_length_mm", "culmen_depth_mm", "flipper_length_mm", "body_mass_g")
cat_vars <- c("species", "island", "sex")

cat("\nNumerical Variables:", num_vars, "\n")
cat("Categorical Variables:", cat_vars, "\n")

cat("SUMMARY OF NUMERICAL VARIABLES")
print(summary(mydata[num_vars]))

cat("MEAN, MEDIAN, SD, AND RANGE")
for (col in num_vars) {
  x <- mydata[[col]]
  cat("\nVariable:", col, "\n")
  cat("Mean:", mean(x, na.rm = TRUE), "\n")
  cat("Median:", median(x, na.rm = TRUE), "\n")
  cat("Standard Deviation:", sd(x, na.rm = TRUE), "\n")
  cat("Range (Min & Max):", range(x, na.rm = TRUE), "\n")
  cat("Range (Max - Min):", max(x, na.rm = TRUE) - min(x, na.rm = TRUE), "\n")
}

cat("CLASS FREQUENCIES")
for (col in cat_vars) {
  mydata[[col]] <- factor(mydata[[col]])
  cat("\nClass Frequencies for", col, ":\n")
  print(summary(mydata[[col]]))
}

cat("MISSING VALUES BEFORE CLEANING")
print(colSums(is.na(mydata)))

mydata_clean <- distinct(mydata)
mydata_clean <- na.omit(mydata_clean)

cat("MISSING VALUES AFTER CLEANING")
print(colSums(is.na(mydata_clean)))

cat("CLEANED DATASET STRUCTURE & DATA")
str(mydata_clean)
print(mydata_clean)