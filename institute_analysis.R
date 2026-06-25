############################################################
# UNIVERSAL DATASET ANALYSIS + SAVE PLOT AS IMAGE
############################################################

# -------------------------------
# 1. Install Packages (Run once)
# -------------------------------
#install.packages("ggplot2")
#install.packages("dplyr")

# -------------------------------
# 2. Load Libraries
# -------------------------------
library(ggplot2)
library(dplyr)

# -------------------------------
# 3. Reset Plot Window
# -------------------------------
graphics.off()
dev.new(width = 8, height = 6)

# -------------------------------
# 4. Load Dataset
# CHANGE ONLY THIS PATH
# -------------------------------
data <- read.csv("V:\\My projects Reports and documentation\\institute-analysis-report-using-r\\College_data.csv",
                 stringsAsFactors = FALSE)

print("Dataset Preview:")
print(head(data))
# ------------------------------->
# 5. Clean Column Names & Fix Data Types
# ------------------------------->
colnames(data) <- make.names(colnames(data))

# A. Remove commas from fee columns and convert to numeric
data$UG_fee <- as.numeric(gsub(",", "", data$UG_fee))
data$PG_fee <- as.numeric(gsub(",", "", data$PG_fee))

# B. Force rating columns to be numeric (turns text/spaces into NA)
rating_cols <- c("Rating", "Academic", "Accommodation", "Faculty", 
                 "Infrastructure", "Placement", "Social_Life")

for(col in rating_cols) {
  if(col %in% colnames(data)) {
    data[[col]] <- as.numeric(data[[col]])
  }
}

# ------------------------------->
# 6. Remove Missing Values (Crucial after forcing numeric)
# ------------------------------->
data <- na.omit(data)

# ------------------------------->
# 7. Select Numeric Columns Automatically
# ------------------------------->
numeric_data <- data %>%
  select(where(is.numeric))

print("Numeric Columns Used:")
print(names(numeric_data)) # This should now list your columns!
# -------------------------------
# 8. Normalize Data (0–100 scale)
# -------------------------------
normalized_data <- as.data.frame(scale(numeric_data))

normalized_data <- as.data.frame(
  lapply(normalized_data, function(x)
    (x - min(x)) / (max(x) - min(x)) * 100)
)

# -------------------------------
# 9. Auto Weights
# -------------------------------
n <- ncol(normalized_data)
weights <- rep(1/n, n)

# -------------------------------
# 10. Final Score
# -------------------------------
data$Final_Score <- as.matrix(normalized_data) %*% weights

# -------------------------------
# 11. Assign Grades
# -------------------------------
data$Grade <- cut(
  data$Final_Score,
  breaks = c(-Inf, 40, 60, 75, 90, Inf),
  labels = c("D", "C", "B", "A", "A+")
)

# -------------------------------
# 12. Sort by Score
# -------------------------------
data <- data %>% arrange(desc(Final_Score))

print("Final Analysis:")
print(data)

# =========================================================
# ⭐ MAIN BAR CHART
# =========================================================

plot_main <- ggplot(data,
                    aes(x = reorder(row.names(data), Final_Score),
                        y = Final_Score,
                        fill = Grade)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Complete Dataset Performance Analysis",
    x = "Dataset Rows",
    y = "Final Score"
  ) +
  theme_minimal()

# Show plot
print(plot_main)

# =========================================================
# ⭐ SAVE PLOT AS IMAGE (IMPORTANT PART)
# =========================================================

ggsave(
  filename = "Dataset_Analysis.png",   # Image name
  plot = plot_main,
  width = 10,
  height = 6,
  dpi = 300
)

cat("✅ Plot saved successfully!\n")
cat("📁 Saved in folder:", getwd(), "\n")

############################################################
# PROGRAM COMPLETED
############################################################