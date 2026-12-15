# DATE: 15/12/2026
# Load Airquality dataset
aq <- airquality

# Convert month into labels
months <- factor(
  aq$Month,
  levels = 5:9,
  labels = month.abb[5:9]
)

# Identify complete observations
has_pair <- complete.cases(aq[, c("Ozone", "Temp")])

# Function to draw 3 graphs
draw_panels <- function() {
  
  old_par <- par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )
  
  on.exit(par(old_par))
  
  # 1. Temperature Histogram
  hist(
    aq$Temp,
    main = "Temperature Distribution",
    xlab = "Temperature (F)",
    col = "#80B6C8",
    border = "white"
  )
  
  # 2. Scatter Plot
  plot(
    aq$Ozone[has_pair],
    aq$Temp[has_pair],
    main = "Temperature vs Ozone",
    xlab = "Ozone (ppb)",
    ylab = "Temperature (F)",
    pch = 19,
    col = "#15607A"
  )
  
  # 3. Box Plot
  boxplot(
    aq$Temp ~ months,
    main = "Temperature by Month",
    xlab = "Month",
    ylab = "Temperature (F)",
    col = "#A8CEC0",
    cex.axis = 0.9
  )
}

# Display graphs in RStudio Plots tab
draw_panels()

# Save graphs as PNG
image_file <- "exp19_airquality_panels.png"

png(
  image_file,
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_panels()
dev.off()

# Display statistical results
cat("\nTemperature readings:",
    sum(!is.na(aq$Temp)), "\n")

cat("Complete ozone-temperature pairs:",
    sum(has_pair), "\n")

cat("\nMedian temperature by month (F)\n")

print(tapply(aq$Temp, months, median))

cat("\nPNG saved:", file.exists(image_file), "\n")

cat("File:", image_file, "\n")