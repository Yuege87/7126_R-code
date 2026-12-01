load("/Users/lyg/Desktop/Phd Study/7126 Advanced Regression and Generalized Linear Models/project/HSLS_2009-16_PETS_Pear_v1_0_R_Datasets/hsls09_16_student_pets_pear_v1_0.rdata")
ls()
raw_data <- hsls09_16_student_pets_pear_v1_0

names(raw_data) <- toupper(names(raw_data))

dim(raw_data)

core_vars <- c(
  "X4EVRATNDCLG",
  "X1LOCALE",
  "X1SES",
  "X1SEX",
  "X1RACE",
  "X3TGPATOT",
  "X1TXMTSCOR",
  "X4HSCOMPSTAT"
)

weight_vars <- c(
  "W4W1STU",
  sprintf("W4W1STU%03d", 1:200)
)

selected_vars <- c(core_vars, weight_vars)

# Check variable availability
setdiff(selected_vars, names(raw_data))

# Extract research variables
research_data <- raw_data[, selected_vars, drop = FALSE]

dim(research_data)

d_clean <- research_data

# Recode special missing-value codes
for (v in setdiff(core_vars, "X1SES")) {
  d_clean[[v]][
    d_clean[[v]] %in% (-9:-1)
  ] <- NA
}

# Recode SES missing values
d_clean$X1SES[
  d_clean$X1SES %in% (-9:-5)
] <- NA

# Check missing values
colSums(is.na(d_clean[, core_vars]))

# Check missing percentages
round(
  colMeans(is.na(d_clean[, core_vars])) * 100,
  2
)
# Construct rural school indicator
d_clean$rural <- as.integer(
  d_clean$X1LOCALE == 4
)

# Select regular high school graduates
graduates <- subset(
  d_clean,
  X4HSCOMPSTAT == 1
)

nrow(graduates)

# Select complete cases
analysis_data <- graduates[
  complete.cases(graduates[, core_vars]),
]

dim(analysis_data)

table(analysis_data$rural)
# Enrollment counts
tab <- table(
  analysis_data$rural,
  analysis_data$X4EVRATNDCLG
)

tab

# Enrollment percentages
round(
  prop.table(tab, margin = 1) * 100,
  2
)

# Check main survey weight
summary(analysis_data$W4W1STU)

sum(
  is.finite(analysis_data$W4W1STU) &
    analysis_data$W4W1STU > 0
)

project_path <- "/Users/lyg/Desktop/Phd Study/7126 Advanced Regression and Generalized Linear Models/project"

# Create a folder for processed data
data_path <- file.path(project_path, "Cleaned_Data")

dir.create(data_path, showWarnings = FALSE)

# Save extracted research data
saveRDS(
  research_data,
  file.path(data_path, "HSLS_research_data.rds")
)

# Save full cleaned data
saveRDS(
  d_clean,
  file.path(data_path, "HSLS_full_cleaned_data.rds")
)

# Save complete-case analysis data
saveRDS(
  analysis_data,
  file.path(data_path, "HSLS_analysis_data.rds")
)

# Save CSV version
write.csv(
  analysis_data,
  file.path(data_path, "HSLS_analysis_data.csv"),
  row.names = FALSE
)

# Check saved files
list.files(data_path)
analysis_data <- read.csv(file.choose())

dim(analysis_data)

table(analysis_data$rural)

colSums(is.na(analysis_data[, 1:8]))
