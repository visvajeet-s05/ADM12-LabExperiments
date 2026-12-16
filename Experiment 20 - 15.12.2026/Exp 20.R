
# EXPERIMENT 20
# CASE STUDY: EXPLORATORY DATA ANALYSIS AND VISUALIZATION

# Step 1: Select required columns from airquality dataset
data <- airquality[, c("Temp", "Ozone", "Solar.R")]

# Step 2: Count missing values
cat("Missing values by variable\n")
print(colSums(is.na(data)))

# Step 3: Handle missing values using complete cases
eda <- data[complete.cases(data), ]

cat("\nRows used:", nrow(eda), "of", nrow(data), "\n\n")

# Step 4: Calculate descriptive statistics
cat("Descriptive statistics\n")
print(summary(eda))

# Step 5: Calculate mean values
cat("\nMeans (rounded to 2 decimals)\n")
print(round(sapply(eda, mean), 2))

# Step 6: Calculate Pearson correlations
cat("\nPearson correlations\n")
print(round(cor(eda), 3))

# Step 7: Function to create three graphs
draw_eda <- function() {
  
  old_par <- par(mfrow = c(1, 3),
                 mar = c(4.3, 4.35, 2.7, 0.7),
                 mgp = c(2.5, 0.75, 0),
                 las = 1,
                 cex.main = 1)
  
  on.exit(par(old_par))
  
  # Graph 1: Ozone vs Temperature
  plot(eda$Temp, eda$Ozone,
       main = "Ozone vs Temperature",
       xlab = "Temperature (F)",
       ylab = "Ozone (ppb)",
       pch = 19,
       col = "#15607A")
  
  # Graph 2: Ozone vs Solar Radiation
  plot(eda$Solar.R, eda$Ozone,
       main = "Ozone vs Solar Radiation",
       xlab = "Solar radiation (langley)",
       ylab = "Ozone (ppb)",
       pch = 19,
       col = "#15607A")
  
  # Graph 3: Ozone Distribution
  hist(eda$Ozone,
       main = "Ozone Distribution",
       xlab = "Ozone (ppb)",
       col = "#80B6C8",
       border = "white")
}

# Step 8: Save all three graphs as a PNG image
image_file <- "exp20_airquality_eda.png"

png(image_file,
    width = 10,
    height = 3.7,
    units = "in",
    res = 300,
    pointsize = 15)

draw_eda()

invisible(dev.off())

# Step 9: Display graphs in RStudio Plots pane
draw_eda()

# Step 10: Display PNG file information
cat("\nPNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")
