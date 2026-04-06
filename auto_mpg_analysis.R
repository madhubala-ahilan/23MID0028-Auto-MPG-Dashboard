# Name: Madhubala A Reg.No: 23MID0028
# CSI 3005 Advanced Data Visualization Techniques

library(ggplot2)
library(dplyr)
library(tidyr)
library(corrplot)

# load data
raw = read.csv("auto-mpg.csv", stringsAsFactors = FALSE)

# dataset structure
print("Name: Madhubala A Reg.No: 23MID0028")
print("Dataset Structure")
str(raw)

# preprocessing
cars = raw
cars$horsepower = suppressWarnings(as.numeric(cars$horsepower))
cars$horsepower[is.na(cars$horsepower)] = median(cars$horsepower, na.rm = TRUE)
cars$year = 1900 + cars$model.year
cars$region = factor(cars$origin, levels = c(1,2,3), labels = c("USA","Europe","Japan"))
cars$cyl_group = factor(cars$cylinders)

# summary after preprocessing
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Summary After Preprocessing")
summary(cars[, c("mpg","horsepower","weight","displacement","acceleration")])

# missing values check
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Missing Values")
colSums(is.na(cars))

# dimensions and measures
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Dimensions: region, cyl_group, car.name")
print("Measures: mpg, horsepower, weight, displacement, acceleration")

# avg mpg by year
mpg_trend = cars %>%
  group_by(year) %>%
  summarise(avg_mpg = mean(mpg), .groups = "drop")

# mpg trend by year
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Avg MPG by Year")
mpg_trend

p1 = ggplot(mpg_trend, aes(x = year, y = avg_mpg)) +
  geom_line(color = "#2196F3", linewidth = 1.2) +
  geom_point(color = "#1565C0", size = 3) +
  labs(title = "Avg MPG Trend Over Model Years",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "Model Year", y = "Average MPG") +
  theme_minimal()
print(p1)

# region stats
region_stats = cars %>%
  group_by(region) %>%
  summarise(avg_mpg = round(mean(mpg), 2),
            avg_hp  = round(mean(horsepower), 2),
            count   = n(), .groups = "drop")

# region wise comparison
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Region Wise Comparison")
region_stats

p2 = ggplot(region_stats, aes(x = region, y = avg_mpg, fill = region)) +
  geom_col(show.legend = FALSE) +
  labs(title = "Avg MPG by Region",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "Region", y = "Average MPG") +
  theme_minimal()
print(p2)

# cylinder stats
cyl_stats = cars %>%
  group_by(cyl_group) %>%
  summarise(avg_mpg = round(mean(mpg), 2),
            count   = n(), .groups = "drop")

# cylinder wise comparison
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Cylinder Wise Comparison")
cyl_stats

p3 = ggplot(cars, aes(x = cyl_group, y = mpg, fill = cyl_group)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "MPG Distribution by Cylinders",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "Cylinders", y = "MPG") +
  theme_minimal()
print(p3)

# mpg distribution
print("\nName: Madhubala A Reg.No: 23MID0028")
print("MPG Distribution Stats")
summary(cars$mpg)

p4 = ggplot(cars, aes(x = mpg)) +
  geom_histogram(bins = 25, fill = "#4CAF50", color = "white") +
  labs(title = "Distribution of MPG",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "MPG", y = "Count") +
  theme_minimal()
print(p4)

# correlation mpg vs horsepower
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Correlation MPG vs Horsepower")
print(paste("r =", round(cor(cars$mpg, cars$horsepower), 4)))

p5 = ggplot(cars, aes(x = horsepower, y = mpg, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "MPG vs Horsepower",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "Horsepower", y = "MPG", color = "Region") +
  theme_minimal()
print(p5)

# correlation mpg vs weight
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Correlation MPG vs Weight")
print(paste("r =", round(cor(cars$mpg, cars$weight), 4)))

p6 = ggplot(cars, aes(x = weight, y = mpg, color = region)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "MPG vs Weight",
       subtitle = "Name: Madhubala A Reg.No: 23MID0028",
       x = "Weight (lbs)", y = "MPG", color = "Region") +
  theme_minimal()
print(p6)

# correlation matrix
num_cols = cars[, c("mpg","cylinders","displacement","horsepower","weight","acceleration")]
cor_mat  = round(cor(num_cols), 2)

print("\nName: Madhubala A Reg.No: 23MID0028")
print("Correlation Matrix")
cor_mat

corrplot(cor_mat, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         title = "Correlation Matrix  Madhubala A  23MID0028",
         mar = c(0,0,2,0))

# outlier detection function
detect_outliers = function(x, col_name) {
  q1  = quantile(x, 0.25)
  q3  = quantile(x, 0.75)
  iqr = q3 - q1
  out = sum(x < (q1 - 1.5*iqr) | x > (q3 + 1.5*iqr))
  print(paste(col_name, ":", out, "outliers"))
}

# outlier detection
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Outlier Detection IQR Method")
detect_outliers(cars$mpg, "mpg")
detect_outliers(cars$horsepower, "horsepower")
detect_outliers(cars$weight, "weight")
detect_outliers(cars$acceleration, "acceleration")

# top and bottom cars by mpg
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Top 5 Most Fuel Efficient Cars")
print(cars[order(-cars$mpg), c("car.name","mpg","region")][1:5, ])

print("\nBottom 5 Least Fuel Efficient Cars")
print(cars[order(cars$mpg), c("car.name","mpg","region")][1:5, ])

# anomalies
print("\nName: Madhubala A Reg.No: 23MID0028")
print("Anomalies High Acceleration but Low MPG")
anomalies = cars[cars$acceleration > 20 & cars$mpg < 20,
                 c("car.name","mpg","acceleration","horsepower")]
print(anomalies)

print("\nAnalysis Complete  Madhubala A  23MID0028")