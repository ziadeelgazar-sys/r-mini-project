###############################################################################
# Applied R Mini Project
# Course : Introduction to Applied Computing using R
# Faculty of Commerce - Benha University | BIS Program | 2026/2027
# Instructor: Dr. Noha Nabawy
# Student   : Ziad Ibrahim Abou El Fotouh
# Student ID: 23142415
#
# This script runs the whole analytical workflow required by the assignment:
#   1. Environment setup and data import
#   2. Horizontal merge on student_id and data cleaning
#   3. Exploratory data analysis and visualisation
#   4. Chi-square test of independence with an APA interpretation
#
# The two CSV files must sit in the working directory next to this script.
###############################################################################

# STEP 0 -----------------------------------------------------------------
# Packages: readr for read_csv(), psych for describe().
# They are installed once with:  install.packages(c("readr", "psych"))
library(readr)     # fast, predictable CSV import
library(psych)     # describe(): mean, sd, median, skew, kurtosis ...

options(width = 110)   # wider console so the tables do not wrap

# STEP 1 -----------------------------------------------------------------
# Import the two datasets with read_csv() and verify their structure.
tech   <- read_csv("Student_Tech_Spending_Numeric.csv")        # quantitative
career <- read_csv("Student_Career_Preferences_Categorical.csv") # qualitative

# --- structure checks ---------------------------------------------------
cat("\n=== STEP 1: structure of the imported data ===\n")
cat("\nVariable names - tech (numeric file):\n");   names(tech)
cat("\nVariable names - career (categorical file):\n"); names(career)
cat("\nDimensions:\n"); print(dim(tech)); print(dim(career))
cat("\nStructure of tech:\n");   str(tech)
cat("\nStructure of career:\n"); str(career)
cat("\nFirst rows (print()):\n"); print(tech); print(career)
cat("\nFirst 5 rows with head():\n"); print(head(tech, 5)); print(head(career, 5))

# View() opens the data in a spreadsheet window inside RStudio. It is
# wrapped in if(interactive()) only so the script can also run from the
# command line with Rscript (View() needs a graphical session).
if (interactive()) {
  View(tech)
  View(career)
}

# --- missing values -----------------------------------------------------
# The assignment states the numeric file contains intentional NA values.
cat("\nMissing values per variable:\n")
print(data.frame(variable = names(tech),   missing = as.integer(colSums(is.na(tech))),   row.names = NULL))
print(data.frame(variable = names(career), missing = as.integer(colSums(is.na(career))), row.names = NULL))

# STEP 2 -----------------------------------------------------------------
# Horizontal merge on the common key student_id (one row per student,
# the two sets of variables side by side). all = FALSE keeps only the
# students present in both files.
merged <- merge(tech, career, by = "student_id", all = FALSE)

cat("\n=== STEP 2: merged data set ===\n")
cat("Rows / columns after merge:\n"); print(dim(merged))
cat("Rows in tech:", nrow(tech), " rows in career:", nrow(career), "\n")
cat("Duplicated student_id after merge:", sum(duplicated(merged$student_id)), "\n")
cat("Variable names:\n"); names(merged)
cat("\nStructure:\n"); str(merged)
cat("\nFirst rows of the merged file:\n"); print(head(merged, 5))

# STEP 3 -----------------------------------------------------------------
# Exploratory data analysis. na.rm = TRUE is enforced on every
# descriptive operation because three numeric variables contain NA.
num_vars <- c("weekly_study_hours", "monthly_tech_spending_usd", "gpa",
              "online_courses_completed", "monthly_coffee_spending_usd")

cat("\n=== STEP 3: exploratory data analysis ===\n")

# --- central tendency and dispersion ------------------------------------
eda <- data.frame(
  variable = num_vars,
  n        = sapply(merged[num_vars], function(x) sum(!is.na(x))),
  mean     = sapply(merged[num_vars], mean,   na.rm = TRUE),
  median   = sapply(merged[num_vars], median, na.rm = TRUE),
  var      = sapply(merged[num_vars], var,    na.rm = TRUE),
  sd       = sapply(merged[num_vars], sd,     na.rm = TRUE),
  iqr      = sapply(merged[num_vars], IQR,    na.rm = TRUE),
  min      = sapply(merged[num_vars], min,    na.rm = TRUE),
  max      = sapply(merged[num_vars], max,    na.rm = TRUE)
)
eda$range <- eda$max - eda$min

cat("\nDescriptive statistics (na.rm = TRUE):\n")
print(format(eda[, -1], digits = 3), row.names = eda$variable)

cat("\nrange() for each variable (min and max):\n")
print(sapply(merged[num_vars], range, na.rm = TRUE))

# --- five-number summaries ----------------------------------------------
cat("\nsummary() - five-number summary of every numeric variable:\n")
print(summary(merged[num_vars]))

# --- psych::describe() ---------------------------------------------------
cat("\ndescribe() from the psych package:\n")
desc <- describe(merged[num_vars])
print(desc)

# --- categorical frequencies --------------------------------------------
cat("\nFrequency tables of the categorical variables:\n")
print(table(merged$preferred_track))
print(table(merged$internship_completed))
print(table(merged$primary_os))
print(table(merged$r_proficiency_level))
print(table(merged$employment_status))

# --- figures -------------------------------------------------------------
# Every figure is written to figures/ as a PNG so it can be embedded in
# the report.
fig <- function(name) png(file.path("figures", name), width = 1200, height = 800, res = 150)

# Figure 1: histogram of weekly study hours
fig("fig1_hist_study_hours.png")
hist(merged$weekly_study_hours,
     breaks = 12,
     col    = "steelblue",
     border = "white",
     main   = "Distribution of weekly study hours (n = 99)",
     xlab   = "Weekly study hours",
     ylab   = "Number of students")
abline(v = mean(merged$weekly_study_hours, na.rm = TRUE), col = "firebrick", lwd = 2, lty = 2)
abline(v = median(merged$weekly_study_hours, na.rm = TRUE), col = "darkgreen", lwd = 2, lty = 3)
legend("topright", legend = c("mean", "median"), col = c("firebrick", "darkgreen"),
       lty = c(2, 3), lwd = 2, bty = "n")
dev.off()

# Figure 2: boxplot of monthly tech spending
fig("fig2_box_tech_spending.png")
boxplot(merged$monthly_tech_spending_usd,
        col     = "lightblue",
        main    = "Monthly tech spending (USD)",
        ylab    = "USD per month",
        notch   = FALSE,
        outline = TRUE)
dev.off()

# Figure 3: bar chart of the preferred career track
fig("fig3_bar_track.png")
barplot(table(merged$preferred_track),
        col    = "steelblue",
        border = "white",
        main   = "Preferred career track",
        xlab   = "Preferred track",
        ylab   = "Number of students",
        las    = 1,
        cex.names = 0.85)
dev.off()

# Figure 4: internship completion by preferred track (used in step 4)
fig("fig4_bar_track_internship.png")
chi_tab_plot <- table(merged$preferred_track, merged$internship_completed)
barplot(chi_tab_plot,
        beside  = TRUE,
        col     = c("steelblue", "darkorange", "mediumseagreen", "mediumpurple"),
        border  = "white",
        main    = "Internship completion by preferred career track",
        xlab    = "Internship completed",
        ylab    = "Number of students",
        ylim    = c(0, 24),
        legend.text = rownames(chi_tab_plot),
        args.legend = list(x = "topright", bty = "n", cex = 0.75))
dev.off()

cat("\nFour figures were saved in the figures/ folder.\n")

# STEP 4 -----------------------------------------------------------------
# Chi-square test of independence between preferred_track and
# internship_completed. One student has a missing internship value, so
# the contingency table is built on the 99 complete cases.
cat("\n=== STEP 4: chi-square test of independence ===\n")

chi_data <- merged[complete.cases(merged[, c("preferred_track", "internship_completed")]), ]
cat("Complete cases used for the test:", nrow(chi_data), "of", nrow(merged), "\n")

# --- contingency table ---------------------------------------------------
tab <- xtabs(~ preferred_track + internship_completed, data = chi_data)
cat("\nContingency table (xtabs):\n"); print(tab)
cat("\nWith margins:\n"); print(addmargins(tab))

# --- proportions ---------------------------------------------------------
cat("\nRow proportions  prop.table(tab, 1):\n"); print(round(prop.table(tab, 1), 3))
cat("\nColumn proportions prop.table(tab, 2):\n"); print(round(prop.table(tab, 2), 3))
cat("\nOverall proportions prop.table(tab):\n");   print(round(prop.table(tab), 3))

# --- the test ------------------------------------------------------------
chi <- chisq.test(tab)
cat("\nchisq.test() result:\n"); print(chi)
cat("\nObserved:\n");  print(chi$observed)
cat("\nExpected:\n");  print(round(chi$expected, 3))
cat("\nPearson residuals:\n"); print(round(chi$residuals, 3))
cat("\nStandardised residuals:\n"); print(round(chi$stdres, 3))

cat("\nTest statistic:", round(as.numeric(chi$statistic), 4),
    " df:", chi$parameter,
    " p-value:", signif(chi$p.value, 4), "\n")

# --- effect size ---------------------------------------------------------
# Cramer's V = sqrt(chi-square / (n * (min(r, c) - 1)))
n_cases  <- sum(tab)
k        <- min(nrow(tab), ncol(tab))
cramers_v <- sqrt(as.numeric(chi$statistic) / (n_cases * (k - 1)))
phi       <- sqrt(as.numeric(chi$statistic) / n_cases)   # Phi = V when the table is 2 x 2

cat("\nEffect size - Cramer's V:", round(cramers_v, 3), "\n")
cat("Phi (sqrt(chi-square / n)):", round(phi, 3), "\n")

# --- APA style interpretation -------------------------------------------
p_txt   <- ifelse(chi$p.value < 0.001, "p < .001", paste0("p = ", sub("^0", "", sprintf("%.3f", chi$p.value))))
sig_txt <- ifelse(chi$p.value < 0.05, "significant", "not significant")
v_txt   <- ifelse(cramers_v < 0.10, "a negligible",
           ifelse(cramers_v < 0.30, "a small",
           ifelse(cramers_v < 0.50, "a moderate", "a strong")))

apa <- paste0(
  "A chi-square test of independence was conducted to examine the relationship between ",
  "preferred career track and internship completion. The association between the two ",
  "variables was ", sig_txt, ", chi-square(", chi$parameter, ", N = ", n_cases, ") = ",
  sprintf("%.2f", as.numeric(chi$statistic)), ", ", p_txt,
  ", Cramer's V = ", sprintf("%.2f", cramers_v), "."
)
cat("\nAPA interpretation:\n"); cat(apa, "\n")

# Which cells drive the result: |residual| > 2 marks a cell that departs
# noticeably from what independence would predict.
cat("\nLargest absolute Pearson residual:", round(max(abs(chi$residuals)), 3), "\n")
cat("\nCells with |Pearson residual| > 2:\n")
res <- as.data.frame(as.table(chi$residuals))
print(res[abs(res$Freq) > 2, ])

# --- save the tables so they can be pasted into the report --------------
dir.create("tables", showWarnings = FALSE)
write.csv(eda,                        "tables/descriptive_statistics.csv", row.names = FALSE)
write.csv(data.frame(variable = rownames(desc), as.data.frame(desc), row.names = NULL),
        "tables/psych_describe.csv", row.names = FALSE)
write.csv(as.data.frame.matrix(tab),  "tables/contingency_table.csv")
write.csv(round(prop.table(tab, 1), 3), "tables/row_proportions.csv")
write.csv(round(prop.table(tab, 2), 3), "tables/column_proportions.csv")
write.csv(round(chi$expected, 3),     "tables/expected_counts.csv")
write.csv(round(chi$residuals, 3),    "tables/pearson_residuals.csv")
writeLines(apa, "tables/apa_interpretation.txt")

cat("\nAll tables were saved in the tables/ folder.\n")
cat("\n=== End of script ===\n")
