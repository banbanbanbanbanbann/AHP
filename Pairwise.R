# ======================================================
# 1. LOAD & CLEAN DATA
# ======================================================
cat("Please select your REAL_DATA file...\n")
file_path <- file.choose()
df <- read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE)

# Filter out blanks/ghosts to get our exact 300 real humans
comp_cols <- grep("vs", colnames(df), ignore.case = TRUE, value = TRUE)
df_comps <- df[, comp_cols, drop = FALSE]
suppressWarnings({ num_comps <- as.data.frame(lapply(df_comps, as.numeric)) })
na_counts <- rowSums(is.na(num_comps))
real_human_filter <- na_counts < (length(comp_cols) / 2)

df <- df[real_human_filter, ]
df_comps <- df_comps[real_human_filter, , drop = FALSE]


# ======================================================
# 2. DEMOGRAPHIC SUMMARY (For Chapter IV)
# ======================================================
cat("\n======================================================\n")
cat(" TABLE 1: RESPONDENT DISTRIBUTION \n")
cat("======================================================\n")
if("Barangay" %in% colnames(df)) {
  demo <- as.data.frame(table(df$Barangay))
  colnames(demo) <- c("Barangay", "Frequency")
  # Sort alphabetically or by size
  demo <- demo[order(-demo$Frequency), ] 
  print(demo, row.names = FALSE)
  cat("--------------------------\n")
  cat(sprintf("Total Valid Respondents: %d\n", sum(demo$Frequency)))
} else {
  cat(sprintf("Total Valid Respondents: %d\n", nrow(df)))
}


# ======================================================
# 3. CALCULATE 'WISDOM OF THE CROWDS' MATRIX
# ======================================================
criteria <- c('D', 'T', 'S', 'A', 'EC', 'AA', 'ES', 'CE')
n <- length(criteria)

calc_gmean <- function(x) {
  x <- suppressWarnings(as.numeric(unlist(x)))
  x <- x[!is.na(x) & x > 0]
  if(length(x) == 0) return(1.0)
  exp(mean(log(x)))
}

agg_vals <- sapply(df_comps, calc_gmean)
names(agg_vals) <- tolower(gsub(" ", "", names(agg_vals)))

mat <- matrix(1, nrow = n, ncol = n, dimnames = list(criteria, criteria))
for(i in 1:(n-1)) {
  for(j in (i+1):n) {
    key1 <- paste0(tolower(criteria[i]), "vs", tolower(criteria[j]))
    key2 <- paste0(tolower(criteria[j]), "vs", tolower(criteria[i]))
    
    if(key1 %in% names(agg_vals)) val <- agg_vals[[key1]]
    else if (key2 %in% names(agg_vals)) val <- 1.0 / agg_vals[[key2]]
    else val <- 1.0
    
    mat[i, j] <- val
    mat[j, i] <- 1.0 / val
  }
}

# Calculate Math
col_sums <- colSums(mat)
norm_mat <- sweep(mat, 2, col_sums, "/")
weights <- rowMeans(norm_mat)

w_sum <- mat %*% weights
l_max <- mean(w_sum / weights)
ci <- (l_max - n) / (n - 1)
ri <- 1.41 # Standard RI for an 8x8 Matrix
cr <- ci / ri


# ======================================================
# 4. FINAL WEIGHTS & METRICS OUTPUT
# ======================================================
cat("\n======================================================\n")
cat(" TABLE 2: FINAL PRIORITY WEIGHTS \n")
cat("======================================================\n")
df_w <- data.frame(
  Criteria = c("Distance (D)", "Travel Time (T)", "Safety from Floodwaters (S)", 
               "Avoiding Flooded Roads (A)", "Evacuation Centers Capacity (EC)", 
               "Availability of Alternate Routes (AA)", "Emergency Services along routes (ES)", 
               "Clear Evacuation Signage (CE)"),
  Code = criteria,
  Weight_Decimal = round(weights, 4),
  Percentage = sprintf("%.2f%%", weights * 100)
)
# Sort highest to lowest
df_w <- df_w[order(-df_w$Weight_Decimal), ]
print(df_w[, c("Criteria", "Code", "Percentage")], row.names = FALSE)


cat("\n======================================================\n")
cat(" TABLE 3: AHP MATHEMATICAL METRICS \n")
cat("======================================================\n")
cat(sprintf("Sample Size (n)                   : %d Respondents\n", nrow(df)))
cat(sprintf("Criteria Count                    : %d\n", n))
cat(sprintf("Principal Eigenvalue (Lambda Max) : %.4f\n", l_max))
cat(sprintf("Consistency Index (CI)            : %.4f\n", ci))
cat(sprintf("Random Index (RI)                 : %.2f\n", ri))
cat(sprintf("Group Consistency Ratio (CR)      : %.4f\n", cr))
cat("------------------------------------------------------\n")
cat("Status: AIJ Aggregation Successful. Weights are ready for GIS modeling.\n")
cat("======================================================\n")
