# ----------------------------------------------------
# SMART CRIME PATTERN DETECTION AND PREDICTION USING R
# Author: Krishkumar (MCA Data Science)
# ----------------------------------------------------

# 1️⃣ INSTALL & LOAD REQUIRED PACKAGES
packages <- c("dplyr", "ggplot2", "leaflet", "lubridate", 
              "readr", "stringr", "RColorBrewer", "viridis")
install.packages(setdiff(packages, rownames(installed.packages())), dependencies = TRUE)

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(leaflet)
  library(lubridate)
  library(readr)
  library(stringr)
  library(RColorBrewer)
  library(viridis)
})

# ----------------------------------------------------
# 2️⃣ LOAD & CLEAN DATA
# ----------------------------------------------------
crime <- read_csv("C:/CU/R/crime_dataset_india.csv", show_col_types = FALSE)
cat("Raw rows:", nrow(crime), "\n")

# Clean column names
names(crime) <- str_replace_all(names(crime), "\\s+", "_")

# Trim & replace empty strings with NA
crime <- crime %>% mutate(across(where(is.character), str_trim)) %>%
  mutate(across(where(is.character), ~na_if(., "")))

crime$Case_Closed <- str_to_title(crime$Case_Closed)

# Date parsing functions
parse_occurrence <- function(x){
  x <- str_trim(x)
  dt <- suppressWarnings(mdy_hm(x))
  dt[is.na(dt)] <- suppressWarnings(mdy(x[is.na(dt)]))
  as.POSIXct(dt, tz = "Asia/Kolkata")
}
crime$Date_of_Occurrence <- parse_occurrence(crime$Date_of_Occurrence)

parse_reported <- function(x){
  x <- str_trim(x)
  dt <- suppressWarnings(dmy_hm(x))
  dt[is.na(dt)] <- suppressWarnings(dmy(x[is.na(dt)]))
  as.POSIXct(dt, tz = "Asia/Kolkata")
}
crime$Date_Reported <- parse_reported(crime$Date_Reported)

# Date_Case_Closed only if Case_Closed = "Yes"
if ("Date_Case_Closed" %in% names(crime)) {
  crime$Date_Case_Closed <- as.POSIXct(NA)
  yes_rows <- which(crime$Case_Closed == "Yes" & !is.na(crime$Date_Case_Closed))
  if(length(yes_rows) > 0) {
    crime$Date_Case_Closed[yes_rows] <- suppressWarnings(dmy_hm(crime$Date_Case_Closed[yes_rows]))
  }
} else {
  crime$Date_Case_Closed <- as.POSIXct(NA)
}

# Numeric hour for analysis + AM/PM for display
crime$Hour <- hour(crime$Date_of_Occurrence)
crime$Hour_AMPM <- format(crime$Date_of_Occurrence, "%I %p") 

# Standardize text columns
crime$Crime_Description <- str_to_title(crime$Crime_Description)
crime$City <- str_to_title(crime$City)
crime$Gender <- str_to_title(crime$Victim_Gender)

# Remove rows missing essential data
crime <- crime %>% filter(!is.na(Date_of_Occurrence), !is.na(Crime_Description), !is.na(City))
cat("Cleaned rows:", nrow(crime), "\n")

# Create folder for plots
dir.create("Crime_Report_Figures", showWarnings = FALSE)

# ----------------------------------------------------
# 3️⃣ EXPLORATORY DATA ANALYSIS (EDA)
# ----------------------------------------------------

# Top 10 Crimes
top_crimes <- crime %>% count(Crime_Description, sort = TRUE) %>% head(10)
p1 <- ggplot(top_crimes, aes(x = reorder(Crime_Description, n), y = n, fill = Crime_Description)) +
  geom_col(show.legend = FALSE) + coord_flip() +
  geom_text(aes(label = n), hjust = -0.3, size = 3.5) +
  labs(title = "🔝 Top 10 Crime Types in India", x = "Crime Type", y = "Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5)) +
  scale_fill_viridis_d()
ggsave("Crime_Report_Figures/Top_10_Crime_Types.png", p1, width = 10, height = 6, dpi = 300)

# Top 10 Cities
crime_city <- crime %>% count(City, sort = TRUE) %>% head(10)
p2 <- ggplot(crime_city, aes(x = reorder(City, n), y = n, fill = City)) +
  geom_col(show.legend = FALSE) + coord_flip() +
  geom_text(aes(label = n), hjust = -0.3, size = 3.5) +
  labs(title = "🏙️ Top 10 Cities with Highest Crimes", x = "City", y = "Crime Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5)) +
  scale_fill_viridis_d()
ggsave("Crime_Report_Figures/Top_10_Cities_Crime.png", p2, width = 10, height = 6, dpi = 300)

# Gender Analysis
crime_gender <- crime %>% count(Gender) %>% filter(!is.na(Gender))
p3 <- ggplot(crime_gender, aes(x = Gender, y = n, fill = Gender)) +
  geom_col(show.legend = FALSE) + geom_text(aes(label = n), vjust = -0.5, size = 4) +
  labs(title = "👥 Crime Victims by Gender", x = "Gender", y = "Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5)) +
  scale_fill_brewer(palette = "Set2")
ggsave("Crime_Report_Figures/Victim_Gender_Analysis.png", p3, width = 8, height = 6, dpi = 300)

# Case Closure
closure_rate <- mean(crime$Case_Closed == "Yes", na.rm = TRUE)
p4 <- ggplot(crime %>% count(Case_Closed), aes(x = Case_Closed, y = n, fill = Case_Closed)) +
  geom_col(show.legend = FALSE) + geom_text(aes(label = n), vjust = -0.5, size = 4) +
  labs(title = "📂 Case Closure Status", x = "Case Closed (Yes/No)", y = "Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5)) +
  scale_fill_brewer(palette = "Set1")
ggsave("Crime_Report_Figures/Case_Closure_Status.png", p4, width = 8, height = 6, dpi = 300)

# ----------------------------------------------------
# 4️⃣ UNIQUE ANALYSES
# ----------------------------------------------------

# 1️⃣ Crime Type vs Gender (Stacked Bar Chart)
crime_gender_type <- crime %>% 
  filter(!is.na(Gender)) %>% 
  group_by(Crime_Description, Gender) %>% 
  summarise(Total = n(), .groups = "drop")

p_gender_type <- ggplot(crime_gender_type, aes(x = reorder(Crime_Description, Total), y = Total, fill = Gender)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "👥 Crime Type vs Gender", x = "Crime Type", y = "Count") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

ggsave("Crime_Report_Figures/Crime_Type_vs_Gender.png", p_gender_type, width = 10, height = 6, dpi = 300)

# 2️⃣ Crime Seasonality by City (Month-wise Heatmap)
crime_month_city <- crime %>% 
  mutate(Month = month(Date_of_Occurrence, label = TRUE)) %>%
  group_by(Month, City) %>% 
  summarise(Total = n(), .groups = "drop")

p_month_city <- ggplot(crime_month_city, aes(x = Month, y = reorder(City, -Total), fill = Total)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c() +
  labs(title = "📊 Crime Seasonality by City", x = "Month", y = "City") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

ggsave("Crime_Report_Figures/Crime_Seasonality_by_City.png", p_month_city, width = 12, height = 8, dpi = 300)

# ----------------------------------------------------
# 5️⃣ INSIGHTS SUMMARY
# ----------------------------------------------------
cat(strrep("=",50), "\n")
cat("✅ CRIME ANALYTICS INSIGHTS SUMMARY\n")
cat(strrep("=",50), "\n")
cat("Total Records Analyzed:", nrow(crime), "\n")
cat("Date Range:", 
    format(min(crime$Date_of_Occurrence, na.rm = TRUE), "%Y-%m-%d"),
    "to", 
    format(max(crime$Date_of_Occurrence, na.rm = TRUE), "%Y-%m-%d"), "\n")
cat("Top Crime Type:", top_crimes$Crime_Description[1], "(", top_crimes$n[1], "cases)\n")
cat("City with Highest Crimes:", crime_city$City[1], "(", crime_city$n[1], "cases)\n")
cat("Gender Most Affected:", crime_gender$Gender[which.max(crime_gender$n)], "\n")
cat("Case Closure Rate:", round(closure_rate*100,2), "%\n")
cat(strrep("=",50), "\n")
cat("📊 Visualizations saved in: 'Crime_Report_Figures'\n")
cat("✅ Analysis completed successfully!\n")
cat(strrep("=",50), "\n")
