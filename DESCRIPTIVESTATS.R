# =====================================================================
# 1. INSTALL & LOAD REQUIRED PACKAGES
# =====================================================================
# Remove the '#' below and run once if you don't have these installed
# install.packages(c("dplyr", "psych", "readxl", "ggplot2"))

library(dplyr)
library(psych)
library(readxl)
library(ggplot2)

# =====================================================================
# 2. LOAD AND PREPARE THE DATA
# =====================================================================
cat("Please select your 'Data_for_Descriptive_Statistics.xlsx' file...\n")
file_path <- file.choose()
sheet_names <- excel_sheets(file_path)

clean_data <- function(df) {
  df <- df[, 1:18] 
  colnames(df) <- c("Respondent", "Age", "Sex", "Civil_Status", "Barangay",
                    "FE_Q1", "FE_Q2", "FE_Q3", "FE_Q4", "FE_Q5", "FE_Q6", "BLANK",
                    "PA_Q1", "PA_Q2", "PA_Q3", "PA_Q4", "PA_Q5", "PA_Q6")
  df$BLANK <- NULL
  df$Sex <- trimws(toupper(as.character(df$Sex)))
  df$Civil_Status <- trimws(tools::toTitleCase(tolower(as.character(df$Civil_Status))))
  return(df)
}

# Merge and calculate means
suppressMessages({
  df_list <- lapply(sheet_names, function(sheet) {
    raw_df <- read_excel(file_path, sheet = sheet, skip = 1)
    clean_data(as.data.frame(raw_df))
  })
})
df_all <- bind_rows(df_list)

df_all$FE_Mean <- rowMeans(df_all[, c("FE_Q1", "FE_Q2", "FE_Q3", "FE_Q4", "FE_Q5", "FE_Q6")], na.rm = TRUE)
df_all$PA_Mean <- rowMeans(df_all[, c("PA_Q1", "PA_Q2", "PA_Q3", "PA_Q4", "PA_Q5", "PA_Q6")], na.rm = TRUE)
df_clean <- df_all %>% filter(Sex %in% c("M", "F")) # Clean dataset for plotting


# =====================================================================
# 3. EXPORT STATISTICAL REPORT TO A TEXT FILE
# =====================================================================
# This command tells R to save all the text output into a document!
sink("Chapter4_Statistical_Report.txt")

cat("=====================================================================\n")
cat("          CHAPTER 4: STATISTICAL ANALYSIS REPORT \n")
cat("=====================================================================\n")

cat("\n--- 1. DEMOGRAPHIC PROFILE ---\n")
cat("\nTotal Respondents by Barangay:\n")
print(table(df_all$Barangay))

cat("\nTotal Respondents by Sex:\n")
print(table(df_all$Sex))

cat("\nTotal Respondents by Civil Status:\n")
print(table(df_all$Civil_Status))

cat("\nAge Statistics (Min, Max, Mean, Median):\n")
print(summary(df_all$Age))

cat("\n\n--- 2. SURVEY RESPONSES (Overall Means) ---\n")
cat("Overall Flood Experience (FE) Score [Mean & Standard Deviation]:\n")
print(c(Mean = mean(df_all$FE_Mean, na.rm=TRUE), SD = sd(df_all$FE_Mean, na.rm=TRUE)))

cat("\nOverall Perceived Acceptability (PA) Score [Mean & Standard Deviation]:\n")
print(c(Mean = mean(df_all$PA_Mean, na.rm=TRUE), SD = sd(df_all$PA_Mean, na.rm=TRUE)))

cat("\n\n--- 3. T-TEST: DIFFERENCE BY SEX ---\n")
t_test_result <- t.test(PA_Mean ~ Sex, data = df_clean)
print(t_test_result)

cat("\n\n--- 4. ANOVA: DIFFERENCE BY BARANGAY ---\n")
anova_model <- aov(PA_Mean ~ Barangay, data = df_all)
print(summary(anova_model))

cat("\n\n--- 5. CORRELATION 1: AGE VS ACCEPTABILITY ---\n")
cor_age <- cor.test(df_all$Age, df_all$PA_Mean)
print(cor_age)

cat("\n\n--- 6. CORRELATION 2: FLOOD EXPERIENCE VS ACCEPTABILITY ---\n")
cor_flood <- cor.test(df_all$FE_Mean, df_all$PA_Mean)
print(cor_flood)

# Stop writing to the text file
sink() 


# =====================================================================
# 4. EXPORT ALL GRAPHS TO A PDF DOCUMENT
# =====================================================================
# This command opens a PDF file to put your graphs into!
pdf("Chapter4_Graphs.pdf", width = 8, height = 6)

# Graph 1
p1 <- ggplot(df_clean, aes(x = Barangay, fill = Barangay)) +
  geom_bar(color = "black", alpha = 0.8) +
  geom_text(stat='count', aes(label=after_stat(count)), vjust=-0.5) +
  theme_minimal() +
  labs(title = "Figure 1: Distribution of Respondents by Barangay",
       x = "Barangay", y = "Number of Respondents") +
  theme(legend.position = "none")
print(p1)

# Graph 2
p2 <- ggplot(df_clean, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "steelblue", color = "black", alpha = 0.8) +
  theme_minimal() +
  labs(title = "Figure 2: Age Distribution of Respondents",
       x = "Age", y = "Frequency")
print(p2)

# Graph 3
suppressWarnings({
  p3 <- ggplot(df_clean, aes(x = Barangay, y = PA_Mean, fill = Barangay)) +
    geom_boxplot(alpha = 0.7) +
    theme_minimal() +
    labs(title = "Figure 3: Perceived Acceptability of GIS Model by Barangay",
         x = "Barangay", y = "Mean Acceptability Score (1-5)") +
    theme(legend.position = "none")
  print(p3)
})

# Graph 4
suppressWarnings({
  p4 <- ggplot(df_clean, aes(x = Sex, y = PA_Mean, fill = Sex)) +
    geom_boxplot(alpha = 0.7) +
    scale_fill_manual(values = c("M" = "lightblue", "F" = "lightpink")) +
    theme_minimal() +
    labs(title = "Figure 4: Perceived Acceptability by Sex",
         x = "Sex", y = "Mean Acceptability Score (1-5)") +
    theme(legend.position = "none")
  print(p4)
})

# Graph 5
suppressWarnings({
  p5 <- ggplot(df_clean, aes(x = FE_Mean, y = PA_Mean)) +
    geom_point(alpha = 0.6, color = "darkblue", size = 2) +
    geom_smooth(method = "lm", color = "red", se = TRUE) + 
    theme_minimal() +
    labs(title = "Figure 5: Flood Experience vs. Perceived Acceptability",
         x = "Mean Flood Experience Score", y = "Mean Acceptability Score")
  print(p5)
})

# Stop writing to the PDF
invisible(dev.off())

# =====================================================================
# ADD-ON: PER-QUESTION DESCRIPTIVE STATISTICS
# =====================================================================

cat("\n--- FLOOD EXPERIENCE: PER-QUESTION STATS ---\n")
# Create a summary table for Flood Experience Questions
fe_cols <- c("FE_Q1", "FE_Q2", "FE_Q3", "FE_Q4", "FE_Q5", "FE_Q6")
fe_summary <- data.frame(
  Question = fe_cols,
  Mean = round(sapply(df_all[fe_cols], mean, na.rm = TRUE), 2),
  SD = round(sapply(df_all[fe_cols], sd, na.rm = TRUE), 2)
)
# Remove ugly row names for a clean table
rownames(fe_summary) <- NULL 
print(fe_summary)


cat("\n--- PERCEIVED ACCEPTABILITY: PER-QUESTION STATS ---\n")
# Create a summary table for Perceived Acceptability Questions
pa_cols <- c("PA_Q1", "PA_Q2", "PA_Q3", "PA_Q4", "PA_Q5", "PA_Q6")
pa_summary <- data.frame(
  Question = pa_cols,
  Mean = round(sapply(df_all[pa_cols], mean, na.rm = TRUE), 2),
  SD = round(sapply(df_all[pa_cols], sd, na.rm = TRUE), 2)
)
rownames(pa_summary) <- NULL
print(pa_summary)

# Optional: Export these tables directly to a CSV so you can open them in Excel
write.csv(fe_summary, "Flood_Experience_Per_Question.csv", row.names = FALSE)
write.csv(pa_summary, "Acceptability_Per_Question.csv", row.names = FALSE)
cat("\nSuccess! Both per-question tables have been saved as CSV files in your working directory.\n")

# =====================================================================
# 5. SUCCESS MESSAGE
# =====================================================================
cat("\n=====================================================================\n")
cat("SUCCESS! All your files have been generated.\n")
cat(sprintf("1. Your Statistics Report is saved at: %s/Chapter4_Statistical_Report.txt\n", getwd()))
cat(sprintf("2. Your Graphs PDF is saved at: %s/Chapter4_Graphs.pdf\n", getwd()))
cat("=====================================================================\n")